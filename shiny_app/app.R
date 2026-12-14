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
library(plotly)

# Load all datasets once when the app starts (see R/data_loading.R).
# Each tab receives this list as `data`, e.g. data$state_air.
app_data <- load_project_data(data_dir = "..")

# ---- UI ---------------------------------------------------------------------
ui <- page_sidebar(
  title = NULL,
  fillable = TRUE,                # page fills the window: sidebar stays put,
                                  # only the main (tab) area scrolls
  theme = bs_theme(
    version   = 5,
    bg        = "#F7F4EC",   # warm cream background
    fg        = "#2E3B2F",   # deep green-brown text
    primary   = "#3E6B48",   # forest green
    secondary = "#8A9A5B",   # sage
    success   = "#6B8E23",   # moss
    info      = "#7A9E9F",   # muted teal
    warning   = "#C49A45",   # ochre
    danger    = "#A0522D",   # sienna
    base_font    = font_google("Nunito Sans", local = FALSE),
    heading_font = font_google("Lora", local = FALSE),
    "border-radius" = "0.6rem"
  ),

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
    h1, h2, h3 { color: #2F4F3A; }
    .nav-underline .nav-link { color: #5E7F55; font-weight: 600; }
    .nav-underline .nav-link:hover { color: #3E6B48; }
    .nav-underline .nav-link.active {
      color: #2F4F3A;
      font-weight: 700;
      border-bottom-color: #6B8E23;
    }
    .bslib-sidebar-layout > .sidebar h3 { color: #2F4F3A; font-weight: 600; }
    .bslib-sidebar-layout > .sidebar hr { border-color: #A8B58A; opacity: 1; }
    .card { border-color: #D5DCC4; }
    .card-header { background-color: #E9EDDF; font-weight: 600; }
    .placeholder-box {
      min-height: 300px;
      border: 2px dashed var(--bs-border-color);
      border-radius: 0.5rem;
      display: flex;
      align-items: center;
      justify-content: center;
      color: var(--bs-secondary-color);
    }
    /* Tighter vertical spacing in the sidebar */
    .bslib-sidebar-layout > .sidebar .sidebar-content { gap: 0.4rem; }
    .bslib-sidebar-layout > .sidebar hr { margin: 0.5rem 0; }
    .bslib-sidebar-layout > .sidebar h3,
    .bslib-sidebar-layout > .sidebar h5 { margin-bottom: 0.2rem; }
    .bslib-sidebar-layout > .sidebar p,
    .bslib-sidebar-layout > .sidebar ul,
    .bslib-sidebar-layout > .sidebar ol { margin-bottom: 0.3rem; }
    .bslib-sidebar-layout > .sidebar h5 { font-weight: 700; }
  "))),

  sidebar = app_sidebar(),        # static left panel (R/sidebar.R)

  # Tabs across the top of the main area — one nav_panel per page
  div(
    class = "main-tabs",
    navset_underline(
  id = "main_tabs",
  nav_panel("Overview", overview_ui("overview")),
  nav_panel("Asthma Prevalence", relationship_ui("relationship")),
  nav_panel("Air Quality Explorer", air_quality_ui("air_quality")),
  nav_panel("Emergency Department Metrics", asthma_ui("asthma")),
  nav_panel("Air Quality Predictions", predictions_ui("predictions")),
  nav_panel("About", data_ui("data"))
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
