# nolint start
# modules/filter_panel.R

# Helper: checks if any element of a comma-separated string matches selected values
match_array_col <- function(col, selected) {
  vapply(col, function(cell) {
    if (is.na(cell) || !nzchar(cell)) return(FALSE)
    cell_parts <- strsplit(as.character(cell), ", ")[[1]]
    any(cell_parts %in% selected)
  }, logical(1), USE.NAMES = FALSE)
}

# Helper: checks if a comma-separated string matches a search term
search_array_col <- function(col, search_term) {
  grepl(search_term, tolower(as.character(col)), ignore.case = TRUE)
}

filter_panel_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(8, textInput(ns("search"), "Search All Text", placeholder = "Type keywords...")),
      column(4, actionButton(ns("toggle_filters"), "Show Filters"))
    ),
    shinyjs::hidden(
      div(
        id = ns("filter_panel"),
        fluidRow(
          column(3, selectizeInput(ns("stressor"), "Stressor Name", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("stressor_metric"), "Stressor Metric", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("species"), "Species Common Name", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("broad_stressor_name"), "Broad Stressor Name", choices = NULL, multiple = TRUE, width = "100%"))
        ),
        fluidRow(
          column(3, selectizeInput(ns("life_stage"), "Life Stage", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("activity"), "Activity", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("latin_name"), "Latin Name", choices = NULL, multiple = TRUE, width = "100%"))
        ),
        fluidRow(
          column(3, selectizeInput(ns("article_type"), "Article Type", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("location_country"), "Country", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("location_state_province"), "State / Province", choices = NULL, multiple = TRUE, width = "100%")),
          column(3, selectizeInput(ns("location_watershed_lab"), "Watershed / Lab", choices = NULL, multiple = TRUE, width = "100%"))
        ),
        fluidRow(
          column(3, selectizeInput(ns("location_river_creek"), "River / Creek", choices = NULL, multiple = TRUE, width = "100%"))
        ),
        fluidRow(
          column(12, div(
            style = "text-align: right;",
            actionLink(
              ns("reset_filters"), "Reset Filters",
              style = "color: #005f9e; font-size: 14px; text-decoration: underline; margin-right: 10px;",
              "aria-label" = "Reset all selected search filters"
            )
          ))
        )
      )
    )
  )
}

filter_panel_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    array_cols <- c(
      "species_common_name", "latin_name", "life_stages", "activity",
      "location_country", "location_state_province",
      "location_watershed_lab", "location_river_creek"
    )
    
    filter_specs <- list(
      stressor = "stressor_name",
      stressor_metric = "specific_stressor_metric",
      species = "species_common_name",
      broad_stressor_name = "broad_stressor_name",
      life_stage = "life_stages",
      activity = "activity",
      latin_name = "latin_name",
      article_type = "article_type",
      location_country = "location_country",
      location_state_province = "location_state_province",
      location_watershed_lab = "location_watershed_lab",
      location_river_creek = "location_river_creek"
    )
    
    # Populate all 12 dropdowns once (no live cross-filtering)
    if (!is.null(data) && nrow(data) > 0) {
      for (input_id in names(filter_specs)) {
        col <- filter_specs[[input_id]]
        if (col %in% array_cols) {
          clean_cells <- data[[col]][!is.na(data[[col]])]
          vals <- unique(unlist(strsplit(as.character(clean_cells), ", ")))
        } else {
          vals <- unique(data[[col]])
        }
        vals <- sort(vals[!is.na(vals) & nzchar(vals)])
        updateSelectizeInput(session, input_id, choices = vals, server = TRUE)
      }
    }
    
    # Show / Hide panel
    observeEvent(input$toggle_filters, {
      new_label <- ifelse(input$toggle_filters %% 2 == 1, "Hide Filters", "Show Filters")
      updateActionButton(session, "toggle_filters", label = new_label)
      shinyjs::toggle("filter_panel")
    })
    
    # Reset all filters cleanly in one pass
    observeEvent(input$reset_filters, {
      updateTextInput(session, "search", value = "")
      for (input_id in names(filter_specs)) {
        updateSelectizeInput(session, input_id, selected = character(0))
      }
    }, ignoreInit = TRUE)
    
    # Reactive filtered dataset
    filtered_data <- reactive({
      req(!is.null(data), nrow(data) > 0)
      data_filtered <- data
      
      # text[] columns
      if (!is.null(input$species) && length(input$species) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$species_common_name, input$species), ]
      
      if (!is.null(input$life_stage) && length(input$life_stage) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$life_stages, input$life_stage), ]
      
      if (!is.null(input$activity) && length(input$activity) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$activity, input$activity), ]
      
      if (!is.null(input$latin_name) && length(input$latin_name) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$latin_name, input$latin_name), ]
      
      if (!is.null(input$location_country) && length(input$location_country) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$location_country, input$location_country), ]
      
      if (!is.null(input$location_state_province) && length(input$location_state_province) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$location_state_province, input$location_state_province), ]
      
      if (!is.null(input$location_watershed_lab) && length(input$location_watershed_lab) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$location_watershed_lab, input$location_watershed_lab), ]
      
      if (!is.null(input$location_river_creek) && length(input$location_river_creek) > 0)
        data_filtered <- data_filtered[match_array_col(data_filtered$location_river_creek, input$location_river_creek), ]
      
      # Plain text columns
      if (!is.null(input$article_type) && length(input$article_type) > 0)
        data_filtered <- data_filtered[data_filtered$article_type %in% input$article_type, ]
      
      if (!is.null(input$broad_stressor_name) && length(input$broad_stressor_name) > 0)
        data_filtered <- data_filtered[data_filtered$broad_stressor_name %in% input$broad_stressor_name, ]
      
      if (!is.null(input$stressor) && length(input$stressor) > 0)
        data_filtered <- data_filtered[data_filtered$stressor_name %in% input$stressor, ]
      
      if (!is.null(input$stressor_metric) && length(input$stressor_metric) > 0)
        data_filtered <- data_filtered[data_filtered$specific_stressor_metric %in% input$stressor_metric, ]
      
      # Search
      if (!is.null(input$search) && input$search != "") {
        search_term <- tolower(input$search)
        
        plain_cols <- c(
          "article_id", "article_type", "title", "stressor_name", "broad_stressor_name",
          "specific_stressor_metric", "response", "overview",
          "transferability_of_function", "source_of_stressor_data"
        )
        array_search_cols <- c(
          "species_common_name", "latin_name", "life_stages", "activity", "season",
          "location_country", "location_state_province", "location_watershed_lab",
          "location_river_creek", "function_derivation"
        )
        
        if (nrow(data_filtered) > 0) {
          plain_matches <- Reduce(`|`, lapply(plain_cols, function(col) {
            grepl(search_term, tolower(as.character(data_filtered[[col]])), ignore.case = TRUE)
          }))
          array_matches <- Reduce(`|`, lapply(array_search_cols, function(col) {
            search_array_col(data_filtered[[col]], search_term)
          }))
          data_filtered <- data_filtered[plain_matches | array_matches, ]
        }
      }
      
      data_filtered
    })
    
    return(filtered_data)
  })
}
# nolint end
