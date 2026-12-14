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

    plotly::plotlyOutput(ns("prevalence_map"), height = "650px")

  )

  
}

relationship_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    prevalence_data <- data$county_prevalence %>%
      dplyr::filter(
        !is.na(county),
        !is.na(annual_emt_statecounty),
        !tolower(trimws(state)) %in% c("alaska", "hawaii")
      ) %>%
      dplyr::mutate(
        prevalence_rate = as.numeric(annual_emt_statecounty),
        county = tolower(trimws(county)),
        state = tolower(trimws(state)),
        year = as.numeric(year)
      )

    county_map <- ggplot2::map_data("county")

    available_states <- sort(unique(prevalence_data$state))
    available_years <- sort(unique(prevalence_data$year))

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

      if (input$state == "all") {
        selected_map <- county_map
      } else {
        selected_map <- county_map %>%
          dplyr::filter(region == input$state)
      }

      plot_data <- selected_map %>%
        dplyr::left_join(
          selected_data(),
          by = c(
            "region" = "state",
            "subregion" = "county"
          )
        )

      map_title <- if (input$state == "all") {
        "County-Level Asthma Prevalence Across the USA"
      } else {
        paste(
          "County-Level Asthma Prevalence in",
          tools::toTitleCase(input$state)
        )
      }

      p <- ggplot(
        plot_data,
        aes(
          x = long,
          y = lat,
          group = group,
          fill = prevalence_rate,
          text = paste0(
            "<b>State:</b> ",
            tools::toTitleCase(region),
            "<br><b>County:</b> ",
            tools::toTitleCase(subregion),
            "<br><b>Year:</b> ",
            input$year,
            "<br><b>Asthma Prevalence:</b> ",
            ifelse(
              is.na(prevalence_rate),
              "No data",
              paste0(prevalence_rate, "%")
            )
          )
        )
      ) +

        geom_polygon(
          color = "white",
          linewidth = 0.2
        ) +

        scale_fill_gradient(
          low = "#E5F5E0",
          high = "#006D2C",
          na.value = "grey90",
          name = "Asthma Prevalence (%)"
        ) +

        labs(
          title = map_title,
          subtitle = paste("Year:", input$year),
          x = NULL,
          y = NULL
        ) +

        theme_void() +

        theme(
          plot.title = element_text(
            size = 18,
            face = "bold"
          ),
          plot.subtitle = element_text(size = 13),
          legend.title = element_text(size = 11),
          legend.text = element_text(size = 10),
          plot.margin = margin(10, 10, 10, 10)
        )

      if (input$state == "all") {
        p <- p +
          coord_map(
            "albers",
            lat0 = 39,
            lat1 = 45
          )
      } else {
        p <- p +
          coord_fixed(1.3)
      }

      plotly::ggplotly(p, tooltip = "text") %>% plotly::layout(hoverlabel = list(font = list(size = 13)))
    })

  })
}