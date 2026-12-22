# tests/testthat/test-render_papers.R
library(testthat)
library(shiny)
library(htmltools)

find_module_file <- function(filename) {
  candidates <- c(
    file.path("modules", filename),
    file.path("..", "..", "modules", filename)
  )
  for (cand in candidates) {
    if (file.exists(cand)) return(normalizePath(cand))
  }
  stop("Could not find module file in modules/: ", filename)
}

module_file <- find_module_file("render_papers.R")
source(module_file, local = FALSE)

decode_html_quotes <- function(x) {
  x <- gsub("&#39;|&#039;|&apos;", "'", x)
  gsub("&quot;", '"', x)
}

make_dummy_papers <- function() {
  data.frame(
    article_id = 1:2,
    title = c("Cramer & Ackerman 2009", "Streamflow Dynamics"),
    article_type = c("Peer-reviewed", "Report"),
    species_common_name = c("Steelhead", "Coho salmon"),
    latin_name = c("Oncorhynchus mykiss", "Oncorhynchus kisutch"),
    life_stages = c("Juvenile", "Adult"),
    activity = c("Rearing", "Spawning"),
    stressor_name = c("Alkalinity", "Streamflow"),
    specific_stressor_metric = c("mg/L", "cfs"),
    response = c("Habitat Density Scalar", "Abundance"),
    location_country = c("USA", "USA"),
    location_state_province = c("Washington", "Oregon"),
    location_watershed_lab = c("Columbia River Basin", "Willamette"),
    location_river_creek = c("Snake River", "McKenzie"),
    contributor_name = c("NOAA Fisheries", "USGS"),
    stringsAsFactors = FALSE
  )
}

test_that("render_papers_server initializes outputs and executes card rendering", {
  expect_true(exists("render_papers_server"))
  
  mock_output <- new.env(parent = emptyenv())
  paginated_data <- reactive(make_dummy_papers())
  selected_articles <- reactiveVal(character(0))
  mock_input <- reactiveValues()
  mock_session <- shiny::MockShinySession$new()
  
  render_papers_server(
    output = mock_output,
    paginated_data = paginated_data,
    input = mock_input,
    session = mock_session,
    selected_articles = selected_articles
  )
  
  expect_true(exists("paper_cards", envir = mock_output))
  
  cards_ui <- shiny::withReactiveDomain(mock_session, {
    shiny::isolate(mock_output$paper_cards(shinysession = mock_session))
  })
  expect_true(inherits(cards_ui, "shiny.tag.list") || inherits(cards_ui, "shiny.tag") || is.list(cards_ui))
})

test_that("[REGRESSION] card rendering preserves checked state across filter/page re-renders and binds distinct article IDs", {
  mock_output <- new.env(parent = emptyenv())
  paginated_data <- reactive(make_dummy_papers())
  selected_articles <- reactiveVal(c("2"))
  mock_input <- reactiveValues()
  mock_session <- shiny::MockShinySession$new()
  
  render_papers_server(
    output = mock_output,
    paginated_data = paginated_data,
    input = mock_input,
    session = mock_session,
    selected_articles = selected_articles
  )
  
  rendered <- shiny::withReactiveDomain(mock_session, {
    shiny::isolate(mock_output$paper_cards(shinysession = mock_session))
  })
  raw_html <- if (is.list(rendered) && !is.null(rendered$html)) {
    rendered$html
  } else {
    paste(as.character(rendered), collapse = "\n")
  }
  cards_html <- decode_html_quotes(raw_html)
  
  # Verify distinct delegated click targets for article 1 and article 2 (prevents Row 1 modal lock)
  expect_match(cards_html, "clicked_article_id['\"],\\s*['\"]1['\"]")
  expect_match(cards_html, "clicked_article_id['\"],\\s*['\"]2['\"]")
  
  # Verify article 2 renders checked while article 1 remains unchecked
  expect_true(grepl('id="select_article_2"[^>]*checked="checked"', cards_html))
  expect_false(grepl('id="select_article_1"[^>]*checked="checked"', cards_html))
})

test_that("render_papers_server handles empty datasets with fallback message", {
  mock_output <- new.env(parent = emptyenv())
  paginated_data <- reactive(data.frame())
  selected_articles <- reactiveVal(character(0))
  mock_input <- reactiveValues()
  mock_session <- shiny::MockShinySession$new()
  
  render_papers_server(
    output = mock_output,
    paginated_data = paginated_data,
    input = mock_input,
    session = mock_session,
    selected_articles = selected_articles
  )
  
  fallback_ui <- shiny::withReactiveDomain(mock_session, {
    shiny::isolate(mock_output$paper_cards(shinysession = mock_session))
  })
  
  fallback_html <- if (is.list(fallback_ui) && !is.null(fallback_ui$html)) {
    fallback_ui$html
  } else {
    as.character(fallback_ui)
  }
  expect_true(any(grepl("No research papers found", fallback_html)))
  expect_true(any(grepl("color: red", fallback_html)))
})
