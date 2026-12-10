# Shiny app

## Run it
From the `paradigms-git-committee` folder in R:

```r
shiny::runApp("shiny_app")
```

Or open `shiny_app/app.R` in RStudio and click **Run App**.

You need these packages: `shiny`, `bslib` (>= 0.6), `dplyr`, `ggplot2` and `DT`.

The app reads the CSVs from the parent folder (`paradigms-git-committee/`), so keep them there.

## Who edits what
Each tab has its own file in `R/`. Shiny loads that folder automatically. **Only edit your own file** so we avoid merge conflicts.

| Tab | File | Owner |
|---|---|---|
| Sidebar (title, authors, about, how-to) | `R/sidebar.R` | |
| Placeholder 1 | `R/mod_overview.R` | |
| Placeholder 2 | `R/mod_air_quality.R` | |
| Placeholder 3 | `R/mod_asthma.R` | |
| Placeholder 4 | `R/mod_relationship.R` | |
| Placeholder 5 | `R/mod_predictions.R` | |
| Placeholder 6 | `R/mod_data.R` | |

Each file has a commented, working example: a state dropdown and a PM2.5 plot. Uncomment it to see how inputs and outputs connect. The main rule: wrap IDs in `ns()` in the UI (`ns("my_plot")`), but not in the server (`output$my_plot`).

The datasets are in `data` inside every tab: `data$state_air`, `data$county_air`, `data$hospitalization`, `data$emergency`, `data$county_prevalence` and `data$county_state_prevalence`. See `R/data_loading.R`.

To add a package, put `library()` at the top of `app.R`.
