# =============================================================================
# Data loading — shared by every tab
# -----------------------------------------------------------------------------
# Reads the CSVs produced by extraction.qmd and asthma-data.qmd. The app folder
# sits inside paradigms-git-committee, so the CSVs are one level up ("..").
# If a file is missing, the app still starts; that dataset is just NULL.
#
# In a tab, use e.g.  data$state_air  or  data$hospitalization
# =============================================================================

load_project_data <- function(data_dir = "..") {

  files <- c(
    state_air               = "state_air_quality_2016_2022.csv",
    county_air              = "county_air_quality_2016_2022.csv",
    hospitalization         = "hospitalization_metrics.csv",
    emergency               = "emergency_metrics.csv",
    county_prevalence       = "county_prevalence_statistics.csv",
    county_state_prevalence = "county_and_state_prevalence_statistics.csv"
  )

  read_one <- function(file) {
    path <- file.path(data_dir, file)
    if (!file.exists(path)) {
      warning("Data file not found: ", path)
      return(NULL)
    }
    df <- read.csv(path, stringsAsFactors = FALSE)
    # Keep FIPS codes as zero-padded text ("01", "083"), not numbers
    if ("statefips" %in% names(df))  df$statefips  <- sprintf("%02d", as.integer(df$statefips))
    if ("countyfips" %in% names(df)) df$countyfips <- sprintf("%03d", as.integer(df$countyfips))
    # Drop the row-number column that write.csv adds when row.names = TRUE
    df <- df[, names(df) != "X", drop = FALSE]
    df
  }

  lapply(files, read_one)
}
