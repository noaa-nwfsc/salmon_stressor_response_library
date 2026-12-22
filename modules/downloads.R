# nolint start
library(shiny)
library(DBI)
library(openxlsx) # Required for multi-sheet Excel exports

# UPDATED: Shares `selected_articles` and `all_data` directly from server.R
setup_download_csv <- function(output, filtered_data, paginated_data, db, input, session, selected_articles, all_data) {

  # ── Open Download Modal ──
  observeEvent(input$open_download_modal, {
    showModal(modalDialog(
      title = tagList(icon("file-export"), " Download Data"),

      radioButtons("download_option",
        label = "Choose what to export:",
        choices = c(
          "Filtered records" = "filtered",
          "Selected records" = "selected",
          "Entire database" = "all"
        ),
        # Automatically select "Selected records" if the user has checked any boxes
        selected = if (length(selected_articles()) > 0) "selected" else "filtered"
      ),

      size = "m",
      easyClose = TRUE,
      footer = tagList(
        modalButton("Cancel"),
        # The onclick event forces the modal to close immediately after the download starts
        tags$span(
          onclick = "$('#shiny-modal').modal('hide');",
          downloadButton("download_csv", "Confirm Download", class = "btn btn-success text-white")
        )
      )
    ))
  }, ignoreInit = TRUE)

  # Flatten list columns (text[]) for Excel export safety
  flatten_for_export <- function(df) {
    list_cols <- names(df)[sapply(df, is.list)]
    if (length(list_cols) > 0) {
      df[list_cols] <- lapply(df[list_cols], function(col) {
        vapply(col, function(x) {
          if (length(x) == 0 || all(is.na(x))) NA_character_
          else paste(x[!is.na(x)], collapse = ", ")
        }, character(1))
      })
    }
    df
  }

  observeEvent(input$trigger_download, {
    session$sendCustomMessage("download_csv", list(id = "download_csv"))
  }, ignoreInit = TRUE)

  # Build the Multi-Sheet Excel Download
  output$download_csv <- downloadHandler(
    filename = function() {
      opt <- if (is.null(input$download_option)) "filtered" else input$download_option
      prefix <- switch(opt,
        all      = "all_stressor_responses",
        filtered = "filtered_stressor_responses",
        selected = "selected_stressor_responses",
        "download"
      )
      paste0(prefix, "_", Sys.Date(), ".xlsx")
    },
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    content = function(file) {
      opt <- if (is.null(input$download_option)) "filtered" else input$download_option

      # Step A: Get the Main Metadata
      df_main <- switch(opt,
        # Uses pre-parsed `all_data` (or falls back to schema-qualified DB read)
        all = if (!is.null(all_data) && nrow(all_data) > 0) {
          all_data
        } else {
          tryCatch(
            dbReadTable(db, Id(schema = db_config$schema, table = "stressor_responses")),
            error = function(e) tryCatch(dbReadTable(db, "stressor_responses"), error = function(e2) data.frame())
          )
        },

        # FULL filtered data instead of paginated
        filtered = filtered_data(),

        # Globally selected data across ALL pages and filters
        selected = {
          ids_to_keep <- as.character(selected_articles())
          all_data[as.character(all_data$article_id) %in% ids_to_keep, , drop = FALSE]
        },
        data.frame()
      )

      # Handle empty downloads gracefully
      if (is.null(df_main) || nrow(df_main) == 0) {
        showNotification("No data available for download.", type = "warning")
        wb <- createWorkbook()
        addWorksheet(wb, "No Data")
        saveWorkbook(wb, file, overwrite = TRUE)
        return()
      }

      df_main <- flatten_for_export(df_main)

      # Step B: Initialize Workbook and Add Sheet 1 (Metadata)
      wb <- createWorkbook()
      addWorksheet(wb, "Metadata")
      writeData(wb, "Metadata", df_main)

      # Step C: Fetch related CSV Data and Add Separate Sheets per Article
      article_ids <- unique(suppressWarnings(as.integer(df_main$article_id)))
      article_ids <- article_ids[!is.na(article_ids)]

      if (length(article_ids) > 0) {
        id_string <- paste(article_ids, collapse = ",")

        # Safe query to pull matching rows from the csv_data table all at once
        df_csv_data <- tryCatch({
          dbGetQuery(db, sprintf("SELECT * FROM csv_data WHERE article_id IN (%s)", id_string))
        }, error = function(e) {
          data.frame() # Returns empty if table doesn't exist
        })

        # Only proceed if actual CSV data exists for these articles
        if (nrow(df_csv_data) > 0) {
          for (id in unique(df_csv_data$article_id)) {
            # 1. Create a safe, short sheet name (Excel limits tabs to 31 characters)
            sheet_name <- substr(paste0("Data - Art ", id), 1, 31)

            # 2. Subset the data so it only contains rows for THIS specific article
            article_specific_data <- df_csv_data[df_csv_data$article_id == id, , drop = FALSE]

            # 3. Create the new tab and write the isolated data to it
            addWorksheet(wb, sheet_name)
            writeData(wb, sheet_name, article_specific_data)
          }
        }
      }

      # Step D: Save and serve the file
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}
# nolint end
