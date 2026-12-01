# modules/eda.R
# nolint start
library(shiny)
library(bslib)
library(DBI)
library(dplyr)
library(ggplot2)
library(RPostgres)
library(pool)
library(plotly)

# UI for EDA module
edaUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(
      h1("Topics Covered in the e-Library", style = "color: #0077b6; text-align: center;"),
      
      # ── Database Status Notice ───────────────────────────────────────────
      div(
        role = "region",
        `aria-label` = "Database Status",
        style = "background-color: #eef2f5; border-left: 5px solid #3182ce; padding: 15px; margin-bottom: 25px; border-radius: 4px;",
        p(
          style = "margin: 0; font-size: 1.1em; color: #2c3e50;",
          strong("Database Status: "),
          "Currently, this e-library features a comprehensive review of freshwater stressor-response functions for salmonids in California. We are actively expanding the database and will be adding relationships from other geographic locations along the West Coast soon!"
        )
      ),
      
      # ── 2x2 Responsive Card Grid (No hidden tab-panes or #tab anchors) ───
      layout_columns(
        col_widths = breakpoints(xs = 12, md = 6),
        
        card(
          card_header(h2("Top 10 Stressors", class = "h5 mb-0", style = "color: #005f5f;")),
          plotlyOutput(ns("plot_stressor"), height = "380px"),
          div(class = "visually-hidden", textOutput(ns("summary_stressor")))
        ),
        
        card(
          card_header(h2("Top 10 Species", class = "h5 mb-0", style = "color: #005f5f;")),
          plotlyOutput(ns("plot_species"), height = "380px"),
          div(class = "visually-hidden", textOutput(ns("summary_species")))
        ),
        
        card(
          card_header(h2("Top 10 Life Stages", class = "h5 mb-0", style = "color: #005f5f;")),
          plotlyOutput(ns("plot_lifestage"), height = "380px"),
          div(class = "visually-hidden", textOutput(ns("summary_lifestage")))
        ),
        
        card(
          card_header(h2("Top 10 Regions", class = "h5 mb-0", style = "color: #005f5f;")),
          plotlyOutput(ns("plot_locations"), height = "380px"),
          div(class = "visually-hidden", textOutput(ns("summary_locations")))
        )
      )
    )
  )
}

# Server for EDA module
edaServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    bar_fill <- "#F49D5C"
    text_color <- "#005f5f"
    
    # Helper to pull top N counts for plain text columns
    top_n_counts <- function(col, n = 10) {
      df <- dbGetQuery(pool, sprintf("
        SELECT %s AS value, COUNT(*) AS n
        FROM stressor_responses
        WHERE %s IS NOT NULL AND TRIM(%s) <> ''
        GROUP BY %s
        ORDER BY n DESC
        LIMIT %d", col, col, col, col, n))
      df$n <- as.numeric(df$n)
      df
    }
    
    # Helper to pull top N counts for Postgres text[] array columns
    top_n_array_counts <- function(col, n = 10) {
      df <- dbGetQuery(pool, sprintf("
        SELECT TRIM(unnested) AS value, COUNT(*) AS n
        FROM stressor_responses,
          LATERAL unnest(%s) AS unnested
        WHERE %s IS NOT NULL
          AND array_length(%s, 1) > 0
        GROUP BY value
        ORDER BY n DESC
        LIMIT %d", col, col, col, n))
      df$n <- as.numeric(df$n)
      df
    }
    
    # Shared bar chart builder
    build_bar_plotly <- function(df, tooltip_label) {
      p <- ggplot(df, aes(
        x = reorder(value, n),
        y = n,
        text = paste0(tooltip_label, ": ", value, "<br>Count: ", n)
      )) +
        geom_col(fill = bar_fill, color = text_color, linewidth = 0.3) +
        coord_flip() +
        labs(x = NULL, y = "Count") +
        theme_minimal() +
        theme(
          axis.text = element_text(size = 11, color = text_color),
          axis.title = element_text(size = 12, color = text_color),
          panel.grid.major.x = element_blank()
        )
      
      ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
    }
    
    # Shared screen-reader text summary builder
    format_sr_summary <- function(df, label) {
      if (nrow(df) == 0) return(paste("No data available for", label))
      items <- paste0(df$value, " (", df$n, ")", collapse = ", ")
      paste0("Bar chart of ", label, " by record count: ", items, ".")
    }
    
    # ── Live Queries ─────────────────────────────────────────────────────────
    stressor_df  <- reactive(top_n_counts("stressor_name", 10))
    species_df   <- reactive(top_n_array_counts("species_common_name", 10))
    lifestage_df <- reactive(top_n_array_counts("life_stages", 10))
    locations_df <- reactive(top_n_array_counts("location_state_province", 10))
    
    # ── 1. Stressor Names ────────────────────────────────────────────────────
    output$plot_stressor <- renderPlotly(build_bar_plotly(stressor_df(), "Stressor"))
    output$summary_stressor <- renderText(format_sr_summary(stressor_df(), "top 10 stressors"))
    
    # ── 2. Species ───────────────────────────────────────────────────────────
    output$plot_species <- renderPlotly(build_bar_plotly(species_df(), "Species"))
    output$summary_species <- renderText(format_sr_summary(species_df(), "top 10 species"))
    
    # ── 3. Life Stages ───────────────────────────────────────────────────────
    output$plot_lifestage <- renderPlotly(build_bar_plotly(lifestage_df(), "Life Stage"))
    output$summary_lifestage <- renderText(format_sr_summary(lifestage_df(), "top 10 life stages"))
    
    # ── 4. Locations ─────────────────────────────────────────────────────────
    output$plot_locations <- renderPlotly(build_bar_plotly(locations_df(), "Location"))
    output$summary_locations <- renderText(format_sr_summary(locations_df(), "top 10 regions"))
  })
}
# nolint end
