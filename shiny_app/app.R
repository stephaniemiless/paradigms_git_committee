# =============================================================================
# Air Quality & Asthma Explorer — main app file
# -----------------------------------------------------------------------------
# Run from the paradigms-git-committee folder with:
#     shiny::runApp("shiny_app")
# or open this file in RStudio and click "Run App".
#
# Every file in shiny_app/R/ is sourced automatically by Shiny before this file
# runs, so each tab lives in its own file. To work on your tab, edit ONLY your
# mod_*.R file. That keeps git merge conflicts to a minimum.
#
#   R/sidebar.R           static left-hand panel (title, authors, how-to)
#   R/data_loading.R      reads the project CSVs once, shared by all tabs
#   R/mod_overview.R      "Overview" tab
#   R/mod_air_quality.R   "Air Quality" tab
#   R/mod_asthma.R        "Asthma Outcomes" tab
#   R/mod_relationship.R  "Air Quality & Asthma" tab
#   R/mod_predictions.R   "Predictions" tab (machine learning)
#   R/mod_data.R          "Data" tab (browse / download the datasets)
#
# To add a NEW tab: copy any mod_*.R file, rename the two functions inside it,
# then add one nav_panel() line in the UI and one *_server() line in the
# server below.
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(DT)

# Load all datasets once when the app starts (see R/data_loading.R).
# Each tab receives this list as `data`, e.g. data$state_air.
app_data <- load_project_data(data_dir = "..")

# ---- UI ---------------------------------------------------------------------
ui <- page_sidebar(
  title = NULL,
  fillable = TRUE,                # page fills the window: sidebar stays put,
                                  # only the main (tab) area scrolls
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  # Small style tweaks: keep the tab bar visible while the page scrolls
  tags$head(tags$style(HTML("
    .main-tabs .tabbable > .nav {
      position: sticky;
      top: -24px;                 /* = main panel's top padding, so no gap */
      z-index: 10;
      background: var(--bs-body-bg);
      margin-top: -24px;
      padding-top: 24px;
      margin-bottom: 1rem;
    }
    .placeholder-box {
      min-height: 300px;
      border: 2px dashed var(--bs-border-color);
      border-radius: 0.5rem;
      display: flex;
      align-items: center;
      justify-content: center;
      color: var(--bs-secondary-color);
    }
  "))),

  sidebar = app_sidebar(),        # static left panel (R/sidebar.R)

  # Tabs across the top of the main area — one nav_panel per page
  div(
    class = "main-tabs",
    navset_underline(
  id = "main_tabs",
  nav_panel("Placeholder 1", overview_ui("overview")),
  nav_panel("Placeholder 2", air_quality_ui("air_quality")),
  nav_panel("Placeholder 3", asthma_ui("asthma")),
  nav_panel("Placeholder 4", relationship_ui("relationship")),
  nav_panel("Placeholder 5", predictions_ui("predictions")),
  nav_panel("Placeholder 6", data_ui("data"))
)
  )
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  overview_server("overview",         data = app_data)
  air_quality_server("air_quality",   data = app_data)
  asthma_server("asthma",             data = app_data)
  relationship_server("relationship", data = app_data)
  predictions_server("predictions",   data = app_data)
  data_server("data",                 data = app_data)
}

shinyApp(ui, server)
