# tests/testthat/test-filter_panel.R
library(testthat)
library(shiny)
library(shinyjs)

find_project_root <- function() {
  if (file.exists("global.R")) return(getwd())
  if (file.exists("../../global.R")) return(normalizePath("../.."))
  "."
}

# 1. Source modules/filter_panel.R so covr instruments it
proj_root <- find_project_root()
withr::with_dir(proj_root, {
  if (file.exists("modules/filter_panel.R")) {
    source("modules/filter_panel.R", local = FALSE)
  }
})

# Reusable mock dataset covering all 12 filterable attributes
make_test_data <- function() {
  data.frame(
    article_id = 1:3,
    title = c("Thermal Effects on Salmon", "Streamflow and Coho Abundance", "Sediment Impact Study"),
    article_type = c("Peer-reviewed", "Report", "Thesis"),
    broad_stressor_name = c("Water Quality", "Hydrology", "Physical Habitat"),
    stressor_name = c("Water Temperature", "Streamflow", "Turbidity"),
    specific_stressor_metric = c("7-DADMax", "cfs", "NTU"),
    response = c("Survival", "Abundance", "Growth Rate"),
    overview = c("Lab thermal trial", "Field weir counts", "Channel flume trial"),
    transferability_of_function = c("Coldwater streams", "Coastal streams", "Lab only"),
    source_of_stressor_data = c("Thermographs", "USGS gauge", "Turbidity probe"),
    species_common_name = c("Chinook salmon, Coho salmon", "Coho salmon", "Steelhead"),
    latin_name = c("Oncorhynchus tshawytscha, Oncorhynchus kisutch", "Oncorhynchus kisutch", "Oncorhynchus mykiss"),
    life_stages = c("Juvenile, Smolt", "Adult, Spawning", "Parr"),
    activity = c("Rearing", "Migration", "Feeding"),
    season = c("Summer", "Fall", "Spring"),
    location_country = c("USA, Canada", "USA", "USA"),
    location_state_province = c("Washington, Oregon", "Oregon", "Idaho"),
    location_watershed_lab = c("Columbia River Basin", "Willamette River", "Snake River Basin"),
    location_river_creek = c("Snake River", "McKenzie River", "Clearwater River"),
    function_derivation = c("Empirical fit", "Expert opinion", "Mechanistic"),
    stringsAsFactors = FALSE
  )
}

test_that("filter_panel_ui renders search, toggle, 12 selectize inputs, and reset link", {
  ui_out <- filter_panel_ui("filters")
  expect_true(inherits(ui_out, "shiny.tag.list") || is.list(ui_out))
  
  html_str <- as.character(ui_out)
  expected_ids <- c(
    "filters-search",
    "filters-toggle_filters",
    "filters-reset_filters",
    "filters-stressor",
    "filters-stressor_metric",
    "filters-species",
    "filters-broad_stressor_name",
    "filters-life_stage",
    "filters-activity",
    "filters-latin_name",
    "filters-article_type",
    "filters-location_country",
    "filters-location_state_province",
    "filters-location_watershed_lab",
    "filters-location_river_creek"
  )
  for (eid in expected_ids) {
    expect_true(grepl(eid, html_str, fixed = TRUE), info = paste("Missing UI ID:", eid))
  }
  expect_true(grepl('aria-label="Reset all selected search filters"', html_str, fixed = TRUE))
})

test_that("match_array_col and search_array_col helpers behave correctly", {
  expect_true(exists("match_array_col"))
  expect_true(exists("search_array_col"))
  
  col_sample <- c("Chinook salmon, Coho salmon", "Steelhead", NA, "")
  
  # match_array_col tests
  expect_equal(match_array_col(col_sample, c("Coho salmon")), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(match_array_col(col_sample, c("Steelhead")), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(match_array_col(col_sample, c("Sockeye")), c(FALSE, FALSE, FALSE, FALSE))
  
  # search_array_col tests
  expect_equal(search_array_col(col_sample, "chinook"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(search_array_col(col_sample, "salmon"), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(search_array_col(col_sample, "nonexistent"), c(FALSE, FALSE, FALSE, FALSE))
})

test_that("filter_panel_server passes through full data when no filters are set", {
  dummy_df <- make_test_data()
  
  shiny::testServer(filter_panel_server, args = list(data = dummy_df), {
    session$setInputs(
      species = NULL, life_stage = NULL, activity = NULL, latin_name = NULL,
      location_country = NULL, location_state_province = NULL,
      location_watershed_lab = NULL, location_river_creek = NULL,
      article_type = NULL, broad_stressor_name = NULL, stressor = NULL,
      stressor_metric = NULL, search = ""
    )
    filtered <- session$returned()
    expect_equal(nrow(filtered), 3)
  })
})

test_that("filter_panel_server filters across all array columns", {
  dummy_df <- make_test_data()
  
  shiny::testServer(filter_panel_server, args = list(data = dummy_df), {
    # 1. Species filter
    session$setInputs(species = c("Chinook salmon"))
    expect_equal(session$returned()$article_id, 1)
    session$setInputs(species = NULL)
    
    # 2. Life stage filter
    session$setInputs(life_stage = c("Spawning"))
    expect_equal(session$returned()$article_id, 2)
    session$setInputs(life_stage = NULL)
    
    # 3. Activity filter
    session$setInputs(activity = c("Feeding"))
    expect_equal(session$returned()$article_id, 3)
    session$setInputs(activity = NULL)
    
    # 4. Latin name filter
    session$setInputs(latin_name = c("Oncorhynchus mykiss"))
    expect_equal(session$returned()$article_id, 3)
    session$setInputs(latin_name = NULL)
    
    # 5. Location Country filter
    session$setInputs(location_country = c("Canada"))
    expect_equal(session$returned()$article_id, 1)
    session$setInputs(location_country = NULL)
    
    # 6. Location State/Province filter
    session$setInputs(location_state_province = c("Idaho"))
    expect_equal(session$returned()$article_id, 3)
    session$setInputs(location_state_province = NULL)
    
    # 7. Location Watershed/Lab filter
    session$setInputs(location_watershed_lab = c("Willamette River"))
    expect_equal(session$returned()$article_id, 2)
    session$setInputs(location_watershed_lab = NULL)
    
    # 8. Location River/Creek filter
    session$setInputs(location_river_creek = c("Snake River"))
    expect_equal(session$returned()$article_id, 1)
    session$setInputs(location_river_creek = NULL)
  })
})

test_that("filter_panel_server filters across all plain text columns", {
  dummy_df <- make_test_data()
  
  shiny::testServer(filter_panel_server, args = list(data = dummy_df), {
    # 1. Article type
    session$setInputs(article_type = c("Report"))
    expect_equal(session$returned()$article_id, 2)
    session$setInputs(article_type = NULL)
    
    # 2. Broad stressor name
    session$setInputs(broad_stressor_name = c("Physical Habitat"))
    expect_equal(session$returned()$article_id, 3)
    session$setInputs(broad_stressor_name = NULL)
    
    # 3. Stressor name
    session$setInputs(stressor = c("Water Temperature"))
    expect_equal(session$returned()$article_id, 1)
    session$setInputs(stressor = NULL)
    
    # 4. Stressor metric
    session$setInputs(stressor_metric = c("cfs"))
    expect_equal(session$returned()$article_id, 2)
    session$setInputs(stressor_metric = NULL)
  })
})

test_that("filter_panel_server combines multiple filters and keyword search", {
  dummy_df <- make_test_data()
  
  shiny::testServer(filter_panel_server, args = list(data = dummy_df), {
    # Combined array + plain filter
    session$setInputs(species = c("Coho salmon"), article_type = c("Report"))
    expect_equal(session$returned()$article_id, 2)
    session$setInputs(species = NULL, article_type = NULL)
    
    # Match title (plain col)
    session$setInputs(search = "Thermal")
    expect_equal(session$returned()$article_id, 1)
    
    # Match overview (plain col)
    session$setInputs(search = "weir")
    expect_equal(session$returned()$article_id, 2)
    
    # Match species common name (array col)
    session$setInputs(search = "Steelhead")
    expect_equal(session$returned()$article_id, 3)
    
    # Search with no match
    session$setInputs(search = "NonexistentTermXYZ")
    expect_equal(nrow(session$returned()), 0)
  })
})

test_that("filter_panel_server toggle_filters and reset_filters observers execute cleanly", {
  dummy_df <- make_test_data()
  
  shiny::testServer(filter_panel_server, args = list(data = dummy_df), {
    expect_error({
      session$setInputs(toggle_filters = 1)
      session$setInputs(toggle_filters = 2)
      session$setInputs(toggle_filters = 3)
    }, NA)
    
    expect_error({
      session$setInputs(stressor = c("Water Temperature"), search = "Salmon")
      session$setInputs(reset_filters = 1)
      session$setInputs(reset_filters = 2)
    }, NA)
  })
})

test_that("filter_panel_server handles empty data frame without crashing", {
  empty_df <- make_test_data()[0, ]
  
  expect_error({
    shiny::testServer(filter_panel_server, args = list(data = empty_df), {
      expect_true(is.data.frame(empty_df))
    })
  }, NA)
})
