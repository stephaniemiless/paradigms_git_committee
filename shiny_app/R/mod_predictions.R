# =============================================================================
# "Predictions" tab
# -----------------------------------------------------------------------------
# Owner: Eva Breiland
# Purpose: Machine learning models and predicted asthma outcomes.
#
# This file is a thin wrapper. The real tab lives in
# ml_profiles_tab/mod_ml_profiles.R (repo root), which reads the precomputed
# results in ml_output/ml_results.rds. Edit that file, not this one.
# =============================================================================

# Load the module (the app runs from shiny_app/, so go up one folder)
source(file.path("..", "ml_profiles_tab", "mod_ml_profiles.R"))

predictions_ui <- function(id) {
  ml_profiles_ui(id)
}

predictions_server <- function(id, data) {
  # Don't crash the whole app if the model results haven't been generated
  if (!file.exists(file.path("..", "ml_output", "ml_results.rds"))) {
    warning("ml_output/ml_results.rds not found: run sdoh_cluster_asthma_model.R ",
            "from the repo root first.")
    return(invisible(NULL))
  }
  ml_profiles_server(id, data = data)
}