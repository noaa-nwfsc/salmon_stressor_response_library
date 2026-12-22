# tests/testthat/test-downloads.R
library(testthat)
library(shiny)
library(DBI)
library(RSQLite)
library(openxlsx)

find_module_file <- function(filename) {
  candidates <- c(
    file.path("modules", filename),
    file.path("..", "..", "modules", filename),
    filename
  )
  for (cand in candidates) {
    if (file.exists(cand)) return(cand)
  }
  return(NULL)
}

module_file <- find_module_file("downloads.R")
if (!is.null(module_file)) {
  source(module_file, local = FALSE)
}

test_that("setup_download_csv initializes and exports filtered and cross-filter selected records cleanly", {
  expect_true(exists("setup_download_csv"))

  mock_db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(mock_db), add = TRUE)

  DBI::dbExecute(mock_db, "
    CREATE TABLE stressor_responses (
      article_id INTEGER,
      title TEXT,
      species_common_name TEXT,
      stressor_name TEXT
    )
  ")
  DBI::dbExecute(mock_db, "
    INSERT INTO stressor_responses VALUES
    (1, 'Cramer & Ackerman 2009', 'Steelhead', 'Alkalinity'),
    (10, 'Study 10', 'Chinook salmon', 'Water Temp'),
    (20, 'Study 20', 'Coho salmon', 'Flow')
  ")

  DBI::dbExecute(mock_db, "
    CREATE TABLE csv_data (
      article_id INTEGER,
      curve_id TEXT,
      stressor_x REAL,
      response_y REAL
    )
  ")
  DBI::dbExecute(mock_db, "
    INSERT INTO csv_data VALUES (1, 'c0', 5.0, 0.5), (10, 'c1', 12.0, 0.9), (20, 'c1', 15.0, 0.7)
  ")

  all_data <- data.frame(
    article_id = c(1L, 10L, 20L),
    title = c("Cramer & Ackerman 2009", "Study 10", "Study 20"),
    species_common_name = c("Steelhead", "Chinook salmon", "Coho salmon"),
    stressor_name = c("Alkalinity", "Water Temp", "Flow"),
    stringsAsFactors = FALSE
  )
  all_data$list_col <- list(c("tag0"), c("tag1", "tag2"), c("tag3"))

  # Filtered view currently excludes article 10, while user has selected 10 & 20
  filtered_data <- reactiveVal(all_data[all_data$article_id == 20L, , drop = FALSE])
  paginated_data <- reactiveVal(all_data[all_data$article_id == 20L, , drop = FALSE])
  selected_articles <- reactiveVal(c("10", "20"))

  mock_input <- reactiveValues(
    open_download_modal = NULL,
    trigger_download = NULL,
    download_option = "selected"
  )
  mock_output <- new.env(parent = emptyenv())
  mock_session <- shiny::MockShinySession$new()
  mock_session$sendModal <- function(...) invisible(NULL)
  mock_session$sendCustomMessage <- function(...) invisible(NULL)

  shiny::withReactiveDomain(mock_session, {
    setup_download_csv(
      output = mock_output,
      filtered_data = filtered_data,
      paginated_data = paginated_data,
      db = mock_db,
      input = mock_input,
      session = mock_session,
      selected_articles = selected_articles,
      all_data = all_data
    )

    expect_true(exists("download_csv", envir = mock_output))

    # [REGRESSION] Selected export retains cross-filter selections (10 & 20) and excludes unselected Row 1
    temp_xlsx <- tempfile(fileext = ".xlsx")
    on.exit(unlink(temp_xlsx), add = TRUE)

    download_handler_obj <- mock_output$download_csv
    if (is.function(download_handler_obj)) {
      env <- environment(download_handler_obj)
      if (is.function(env$filename)) {
        expect_true(grepl("^selected_stressor_responses_.*\\.xlsx$", env$filename()))
      }
      if (is.function(env$content)) {
        env$content(temp_xlsx)
        expect_true(file.exists(temp_xlsx))
        sheets <- openxlsx::getSheetNames(temp_xlsx)
        expect_true(all(c("Metadata", "Data - Art 10", "Data - Art 20") %in% sheets))
        expect_false("Data - Art 1" %in% sheets)
      }
    }
  })
})
