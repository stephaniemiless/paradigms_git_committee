# =============================================================================
# Standalone preview of the "Community Profiles & Asthma" tab
# -----------------------------------------------------------------------------
# Runs the tab on its own, with the same theme as the group dashboard,
# without touching shiny_app/.
#
# How to run (RStudio):
#   1. Set the working directory to the repo root
#      (Session > Set Working Directory, or setwd("path/to/paradigms_git_committee")).
#   2. Source this file:  source("ml_profiles_tab/run_standalone.R")
#
# If ml_output/ml_results.rds does not exist yet, this runs
# sdoh_cluster_asthma_model.R first (about 1-3 minutes).
#
# Packages: shiny, bslib, dplyr, plotly (+ ranger, cluster for the model script)
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(plotly)

# Accept either the repo root or this folder as the working directory
if (file.exists("ml_profiles_tab/mod_ml_profiles.R")) {
  repo_root <- "."
} else if (file.exists("mod_ml_profiles.R") && file.exists("../sdoh_cluster_asthma_model.R")) {
  repo_root <- ".."
} else {
  stop("Set the working directory to the repo root (paradigms_git_committee).")
}

results_path <- file.path(repo_root, "ml_output", "ml_results.rds")
if (!file.exists(results_path)) {
  message("ml_results.rds not found: running sdoh_cluster_asthma_model.R first...")
  local({
    old <- setwd(repo_root); on.exit(setwd(old))
    source("sdoh_cluster_asthma_model.R", local = new.env())
  })
}

source(file.path(repo_root, "ml_profiles_tab", "mod_ml_profiles.R"))
ml_results <- load_ml_results(results_path)

# ---- Same theme as shiny_app/app.R ------------------------------------------
ui <- page_fillable(
  fillable = FALSE,
  padding = "1.5rem",
  theme = bs_theme(
    version   = 5,
    bg        = "#F7F4EC",
    fg        = "#2E3B2F",
    primary   = "#3E6B48",
    secondary = "#8A9A5B",
    success   = "#6B8E23",
    info      = "#7A9E9F",
    warning   = "#C49A45",
    danger    = "#A0522D",
    base_font    = font_google("Nunito Sans", local = FALSE),
    heading_font = font_google("Lora", local = FALSE),
    "border-radius" = "0.6rem"
  ),
  tags$head(tags$style(HTML("
    h1, h2, h3 { color: #2F4F3A; }
    .nav-underline .nav-link { color: #5E7F55; font-weight: 600; }
    .nav-underline .nav-link.active { color: #2F4F3A; font-weight: 700;
      border-bottom-color: #6B8E23; }
    .card { border-color: #D5DCC4; }
    .card-header { background-color: #E9EDDF; font-weight: 600; }
  "))),
  ml_profiles_ui("ml_profiles")
)

server <- function(input, output, session) {
  ml_profiles_server("ml_profiles", results = ml_results)
}

shinyApp(ui, server)