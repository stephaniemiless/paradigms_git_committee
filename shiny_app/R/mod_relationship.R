# =============================================================================
# "Air Quality & Asthma" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: How pollutant levels relate to asthma outcomes (merged data).
#
# How this file works:
#   * relationship_ui()     = what the page shows (layout, inputs, output placeholders)
#   * relationship_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

relationship_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Asthma Prevalence Rates"),
    p(
      class = "text-muted",
      "Select your desired state and year to view asthma prevalence in each county."
    ),
    p("Remark: The county level prevalence statistics are a combination of state level and model based estimates from the CDC API"),

    fluidRow(
      column(
        width = 4,
        selectInput(
          ns("state"),
          "Select State",
          choices = c("All States" = "all"),
          selected = "all"
        )
      ),

      column(
        width = 4,
        selectInput(
          ns("year"),
          "Select Year",
          choices = NULL
        )
      )
    ),

    plotly::plotlyOutput(ns("prevalence_map"), height = "650px"),
    p(tags$sup("*"), "Some counties are greyed out as there is no asthma data for them!")
  )
}

relationship_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # County outlines, keyed by 5-digit FIPS code. Plotly draws all counties
    # as ONE layer in the browser, which is much faster than ggplotly().
    county_geojson <- "https://raw.githubusercontent.com/plotly/datasets/master/geojson-counties-fips.json"

    # Lookup table: lowercase "state" + "county" name -> FIPS code
    # (comes with the maps package, so no download needed)
    fips_lookup <- maps::county.fips %>%
      dplyr::mutate(
        polyname = sub(":.*", "", polyname),       # "washington,san juan:lopez island" -> "washington,san juan"
        state    = sub(",.*", "", polyname),
        county   = sub(".*,", "", polyname),
        fips     = sprintf("%05d", fips)
      ) %>%
      dplyr::distinct(state, county, fips)

    prevalence_data <- data$county_prevalence %>%
      dplyr::filter(
        !is.na(county),
        !is.na(annual_emt_statecounty),
        !tolower(trimws(state)) %in% c("alaska", "hawaii")
      ) %>%
      dplyr::mutate(
        prevalence_rate = as.numeric(annual_emt_statecounty),
        county = gsub(".", "", tolower(trimws(county)), fixed = TRUE),  # "st. clair" -> "st clair"
        state  = tolower(trimws(state)),
        year   = as.numeric(year)
      ) %>%
      dplyr::inner_join(fips_lookup, by = c("state", "county"))

    available_states <- sort(unique(prevalence_data$state))
    available_years  <- sort(unique(prevalence_data$year))

    updateSelectInput(
      session,
      "state",
      choices = c(
        "All States" = "all",
        stats::setNames(
          available_states,
          tools::toTitleCase(available_states)
        )
      ),
      selected = "all"
    )

    updateSelectInput(
      session,
      "year",
      choices = available_years,
      selected = max(available_years)
    )

    selected_data <- reactive({

      req(input$year)

      filtered <- prevalence_data %>%
        dplyr::filter(year == as.numeric(input$year))

      if (input$state != "all") {
        filtered <- filtered %>%
          dplyr::filter(state == input$state)
      }

      filtered
    })

    output$prevalence_map <- plotly::renderPlotly({

      req(input$state, input$year)

      plot_data <- selected_data() %>%
        dplyr::mutate(
          hover = paste0(
            "<b>State:</b> ", tools::toTitleCase(state),
            "<br><b>County:</b> ", tools::toTitleCase(county),
            "<br><b>Year:</b> ", year,
            "<br><b>Asthma Prevalence:</b> ", prevalence_rate, "%"
          )
        )

      map_title <- if (input$state == "all") {
        "County-Level Asthma Prevalence Across the USA"
      } else {
        paste("County-Level Asthma Prevalence in", tools::toTitleCase(input$state))
      }

      plotly::plot_ly() %>%
        plotly::add_trace(
          type        = "choropleth",
          geojson     = county_geojson,
          locations   = plot_data$fips,
          z           = plot_data$prevalence_rate,
          text        = plot_data$hover,
          hoverinfo   = "text",
          colorscale  = list(c(0, "#E5F5E0"), c(1, "#006D2C")),
          marker      = list(line = list(color = "white", width = 0.3)),
          colorbar    = list(title = "Asthma<br>Prevalence (%)")
        ) %>%
        plotly::layout(
          title = list(
            text = paste0("<b>", map_title, "</b><br><sup>Year: ", input$year, "</sup>"),
            x = 0.02
          ),
          geo = list(
            scope      = "usa",
            projection = list(type = "albers usa"),
            # zoom in on the chosen state's counties; whole country otherwise
            fitbounds  = if (input$state == "all") FALSE else "locations",
            showlakes  = FALSE,
            bgcolor    = "rgba(0,0,0,0)",
            landcolor  = "#E5E5E5",   # counties with no data show as grey
            showland   = TRUE,
            subunitcolor = "white"
          ),
          paper_bgcolor = "rgba(0,0,0,0)",
          hoverlabel = list(font = list(size = 13)),
          margin = list(t = 70, l = 10, r = 10, b = 10)
        )
    })

  })
}