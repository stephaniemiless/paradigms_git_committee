# Air Quality & Asthma Explorer

**Statistical Programming Paradigms and Workflows (BSPH 140.777)**

**Deployed Website Link**: https://01a27ab5-f419-7d97-4bb4-39d6ade87713.share.connect.posit.cloud/ 

An interactive R Shiny dashboard that looks at how air quality (PM2.5 and ozone) relates to asthma outcomes across U.S. states and counties from 2016 to 2023.

**Team:** Ania Martynuk, Fabiana Lopez Muniz, Allison Chen, Eva Breiland, Steph Miles

## Data sources

- **Air quality:** CDC daily county-level PM2.5 and ozone estimates, averaged to annual county and state values.
- **Asthma:** CDC Environmental Public Health Tracking Network (adult asthma prevalence, emergency department visits and hospitalizations).
- **Social determinants of health:** American Community Survey 5-year estimates, used in the machine learning tab.

## Repository structure

| Path | What it is |
|---|---|
| `extraction.qmd` | Pulls and cleans the air quality data and writes the county and state CSVs |
| `asthma-data.qmd` | Pulls and cleans the asthma data from the CDC Tracking API and writes the asthma CSVs |
| `air-quality-data-eda.qmd` | Exploratory plots of the air quality data |
| `sdoh_cluster_asthma_model.R` | Machine learning model (k-means profiles, random forest, SHAP); writes `ml_output/` |
| `ml_output/` | Saved model results (`ml_results.rds` plus summary CSVs) |
| `ml_profiles_tab/` | The machine learning dashboard tab; it can also run on its own with `run_standalone.R` |
| `shiny_app/` | The dashboard (`app.R`, with one file per tab in `shiny_app/R/`) |
| `proposal/` | Project proposal |

## Running the dashboard

1. Install the packages:
   ```r
   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "ggplot2",
                      "plotly", "DT", "maps"))
   ```
2. In R, set the working directory to the repository root and run:
   ```r
   shiny::runApp("shiny_app")
   ```
   Alternatively, open `shiny_app/app.R` in RStudio and click **Run App**.

You need an internet connection when the app runs, because the fonts and map outlines load online.

## Dashboard tabs

- **Overview:** project motivation, plus the top 5 states by asthma prevalence, ozone and PM2.5.
- **Air Quality:** annual PM2.5 and ozone trends by state, with a data table.
- **Asthma Outcomes:** county asthma emergency department visits plotted against pollutant levels.
- **Air Quality & Asthma:** an interactive county map of asthma prevalence.
- **Community Profiles & Asthma (ML):** county profiles based on social determinants, predicted asthma, and what drives the predictions.

## Re-running the pipeline (optional)

The cleaned CSVs and the model results are already in the repo, so the app runs without these steps. To rebuild everything from scratch:

1. Render `extraction.qmd` and `asthma-data.qmd`. This calls the CDC APIs and needs `httr`, `jsonlite`, `tigris` and `sf`.
2. From the repository root, run `source("sdoh_cluster_asthma_model.R")`. This takes about 1–3 minutes and needs `ranger` and `cluster`.

## Limitations

These are county-level associations, not causal effects. County-level asthma emergency department data is only available for some states. Connecticut is missing from the county-level analyses because its Census county boundaries changed in 2022.
