# nolint start
library(shiny)
library(bslib)
library(shinyjs)

# Source all necessary modules
source("modules/upload.R", local = TRUE)
source("modules/about_us.R", local = TRUE)
source("modules/acknowledgement.R", local = TRUE)
source("modules/eda.R", local = TRUE)
source("modules/user_guide.R", local = TRUE)
source("modules/submit_relationship.R", local = TRUE)
source("modules/filter_panel.R", local = TRUE)

# Static resource for team images
addResourcePath("teamimg", "modules/images")

# UI
ui <- page_navbar(
  id = "main_navbar",
  title = "Pacific Salmonid Stressor-Response eLibrary",
  selected = "about",
  theme = bs_theme(version = 5),
  
  header = tagList(
    useShinyjs(),
    tags$head(
      includeCSS("www/custom.css"),
      tags$style(HTML("
        /* WCAG AA 4.5:1 Contrast Fix for Active Navbar Links */
        .navbar .nav-link.active,
        .navbar .nav-link.active:focus,
        .navbar .nav-link.active:hover {
          color: #005f9e !important;
          font-weight: 600;
          background-color: #e7e7e7 !important;
        }
        #back_to_top_fab {
          position: fixed;
          bottom: 30px;
          right: 30px;
          z-index: 9999;
        }
        .dropdown-menu {
          padding: 20px;
        }
        .radio label {
          font-size: 16px;
          font-weight: 500;
        }
      ")),
      tags$script(HTML("
        Shiny.addCustomMessageHandler('download_csv', function(data) {
          document.getElementById(data.id).click();
        });

        $(document).ready(function() {
          // 1. Keep all navbar tabs in sequential Tab order (override BS5 roving tabindex='-1')
          function fixNavbarTabOrder() {
            $('.navbar-nav .nav-link[role=\"tab\"]').attr('tabindex', '0');
          }

          setTimeout(fixNavbarTabOrder, 200);
          $(document).on('shown.bs.tab shiny:connected shiny:value', function() {
            setTimeout(fixNavbarTabOrder, 50);
          });

          // 2. Allow Enter key (in addition to native Space) to toggle article card checkboxes
          $(document).on('keydown', '.paper-checkbox-container input[type=\"checkbox\"]', function(e) {
            if (e.key === 'Enter') {
              e.preventDefault();
              this.click();
            }
          });

          // 3. Make Article Popups (Modals) announce properly to Screen Readers
          var lastFocusedElement = null;
          $(document).on('show.bs.modal', '.modal', function() {
            lastFocusedElement = document.activeElement;
          });

          $(document).on('shown.bs.modal', '.modal', function() {
            var $modal = $(this);
            $modal.attr({
              'role': 'dialog',
              'aria-modal': 'true'
            });

            // Find the article title (h3) or modal-title and link it via aria-labelledby
            var $heading = $modal.find('h3, .modal-title').first();
            if ($heading.length) {
              if (!$heading.attr('id')) {
                $heading.attr('id', 'modal-article-heading');
              }
              $modal.attr('aria-labelledby', $heading.attr('id'));

              // Move screen reader focus directly to the article title so it reads aloud immediately
              $heading.attr('tabindex', '-1').focus();
            } else {
              $modal.find('.modal-content').attr('tabindex', '-1').focus();
            }
          });

          // Return keyboard focus back to the article card button when the popup closes
          $(document).on('hidden.bs.modal', '.modal', function() {
            if (lastFocusedElement) {
              $(lastFocusedElement).focus();
            }
          });
        });
      "))
    )
  ),
  
  # About Tab
  nav_panel(
    title = "About",
    value = "about",
    fluidPage(
      h1("Welcome to the Pacific Salmonid Stressor-Response e-Library"),
      tags$div(
        about_us("about_us")
      ),
      tags$hr(),
      tags$div(
        acknowledgement_ui("acknowledgement", n = 20)
      )
    )
  ),
  
  # User Guide Tab
  nav_panel("User Guide", userGuideUI("user_guide")),
  
  # Analyze Data Tab
  nav_panel("Topics Covered", edaUI("eda")),
  
  # Dashboard Tab
  nav_panel(
    title = "SRF Dashboard",
    value = "dashboard",
    fluidPage(
      conditionalPanel(
        condition = "!window.location.search.includes('article_id')",
        filter_panel_ui("filters"),
        shinyjs::hidden(
          fluidRow(
            column(6, numericInput("page", NULL, value = 1, min = 1)),
            column(6, numericInput("page_size_hidden", NULL, value = 10, min = 1))
          )
        ),
        
        # ── 1. Top Pagination Controls ──
        fluidRow(
          column(12, align = "center",
                 style = "margin-top: 10px; margin-bottom: 15px;",
                 
                 selectInput("page_size", "Articles per page:",
                             choices = c(5, 10, 25, 50),
                             selected = 10,
                             selectize = FALSE,
                             width = "150px"),
                 br(),
                 
                 actionButton("prev_page_top", "← Previous", class = "btn-primary btn-sm", "aria-label" = "Go to previous page"),
                 span(textOutput("page_info_top", inline = TRUE), style = "margin: 0 15px; font-weight: bold;"),
                 actionButton("next_page_top", "Next →", class = "btn-primary btn-sm", "aria-label" = "Go to next page")
          )
        ),
        
        actionButton(
          "open_download_modal",
          "Download Data",
          class = "btn-primary"
        ),
        
        # Component for displaying the papers
        fluidRow(
          column(8, offset = 2, uiOutput("selection_action_bar")),
          column(6, offset = 3, uiOutput("paper_cards"))
        ),
        br(), br(),
        
        # ── 2. Bottom Pagination Controls ──
        fluidRow(
          column(12, align = "center",
                 style = "margin-top: 20px; margin-bottom: 20px;",
                 
                 actionButton("prev_page_bottom", "← Previous", class = "btn-primary", "aria-label" = "Go to previous page (bottom)"),
                 span(textOutput("page_info_bottom", inline = TRUE), style = "margin: 0 15px; font-weight: bold;"),
                 actionButton("next_page_bottom", "Next →", class = "btn-primary", "aria-label" = "Go to next page (bottom)")
          )
        ),
        
        # Back to Top floating button using text arrow instead of font icon
        tags$div(
          id = "back_to_top_fab",
          actionButton(
            inputId = "back_to_top",
            label = "↑",
            "aria-label" = "Back to top of page",
            class = "btn btn-outline-secondary rounded-circle",
            style = "width: 50px; height: 50px; font-size: 26px; font-weight: bold; line-height: 1; padding: 0;"
          )
        ),
        tags$script(HTML("
          $(document).on('click', '#back_to_top', function() {
            $('html, body').animate({ scrollTop: 0 }, 'slow');
          });
        ")),
        tags$script(HTML("
          $(document).on('click', '#next_page_top, #prev_page_top, #next_page_bottom, #prev_page_bottom', function() {
            $('html, body').animate({ scrollTop: 0 }, 'smooth');
          });
        "))
      )
    )
  ),
  
  # Submit a Relationship Tab
  nav_panel(
    title = "Submit a Relationship",
    value = "submit_relationship",
    submit_relationship_ui("submit_relationship")
  )
)
# nolint end
