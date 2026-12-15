# =============================================================================
# Deploy the dashboard to Posit Connect Cloud
# -----------------------------------------------------------------------------
# Run from the repo root (paradigms_git_committee):
#     source("deploy.R")
#
# First time only:
#     install.packages("rsconnect")
#     rsconnect::connectCloudUser()   # opens a browser to log in / authorize
#
# To publish changes later, run source("deploy.R") again. It updates the
# same app at the same URL.
# =============================================================================

library(rsconnect)

# The CSVs the app reads (see shiny_app/R/data_loading.R)
csv_names <- c(
  "state_air_quality_2016_2022.csv",
  "county_air_quality_2016_2022.csv",
  "hospitalization_metrics.csv",
  "emergency_metrics.csv",
  "county_prevalence_statistics.csv",
  "county_and_state_prevalence_statistics.csv"
)
csv_files <- c(csv_names, file.path("data", csv_names))
csv_files <- csv_files[file.exists(csv_files)]

# Only upload what the app needs, not the .qmd files, PDFs or proposal
app_files <- c(
  "app.R",                                           # entry point (runs shiny_app/)
  list.files("shiny_app", recursive = TRUE, full.names = TRUE),
  "ml_profiles_tab/mod_ml_profiles.R",
  "ml_output/ml_results.rds",
  csv_files
)

missing <- app_files[!file.exists(app_files)]
if (length(missing) > 0) {
  stop("These files are missing:\n  ", paste(missing, collapse = "\n  "))
}

deployApp(
  appDir   = ".",
  appFiles = app_files,
  appName  = "air-quality-asthma-explorer",
  appTitle = "Air Quality & Asthma Explorer",
  forceUpdate = TRUE   # update the existing app without asking
)
