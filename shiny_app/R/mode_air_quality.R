# =============================================================================
# "Air Quality" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: EDA of state- and county-level PM2.5 and ozone (2016-2022).
#
# How this file works:
#   * air_quality_ui()     = what the page shows (layout, inputs, output placeholders)
#   * air_quality_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

air_quality_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Annual PM 2.5 and O3 Levels By State"),
    p(class = "text-muted", "Select your desired state and air quality metric."),

    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = ns("state"),
          label = "State",
          choices = NULL,
          selected = NULL,
          width = "100%"
        )
      ),

      column(
        width = 4,
        selectInput(
          inputId = ns("pollutant"),
          label = "Pollutant",
          choices = c(
            "PM2.5" = "pm25",
            "O3" = "o3"
          ),
          selected = "pm25",
          width = "100%"
        )
      ),

      column(
        width = 4,
        selectInput(
          inputId = ns("measurement"),
          label = "Measurement",
          choices = c(
            "All Measurements" = "all",
            "Maximum" = "max",
            "Median" = "med",
            "Mean" = "mean",
            "Population-Weighted" = "pop"
          ),
          selected = "all",
          width = "100%"
        )
      )
    ),

    plotOutput(ns("plot"), height = "400px", width = "1000px")
  )
}

air_quality_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    observe({
      states <- sort(unique(data$state_air$state))

      updateSelectInput(
        session,
        inputId = "state", 
        choices = states,
        selected = "California"
      )
    })

   output$plot <- renderPlot({

      req(input$state, input$pollutant, input$measurement)

      filter_data <- data$state_air %>% filter(state == input$state)

      pollutant <- input$pollutant

      measurement_columns <- paste0(
        pollutant,
        c(
          "_max_annual",
          "_med_annual",
          "_mean_annual",
          "_pop_annual"
        )
      )

      if (input$measurement == "all") {

        filter_data <- filter_data %>%
          tidyr::pivot_longer(cols = dplyr::all_of(measurement_columns),
          names_to = "measurement",
          values_to = "level"
        )
      
      } else {

        selected_column <- paste0(
          pollutant,
          "_",
          input$measurement,
          "_annual"
        )
        
        filter_data <- filter_data %>%
        mutate(level = .data[[selected_column]]) %>%
        mutate(measurement = selected_column)
  }

  if(input$pollutant == "pm25") {
    pollutant <- "PM2.5"
  } else {
    pollutant <- "O3"
  }

  ggplot(filter_data, aes(x = year, y = level, color = measurement, group = measurement)) +
      geom_line(linewidth = 1) +
      geom_point(size = 3) +
      labs(
      title = paste("Annual", pollutant, "Levels in", input$state, "(2016–2022)"),
        x = "Year",
        y = paste(input$pollutant, "Level"),
      ) +
      scale_x_continuous(breaks = 2016:2022) +
      scale_color_discrete(
        name = paste(pollutant, "Measurement"),
        labels = c(
          "pm25_max_annual" = "Maximum",
          "pm25_med_annual" = "Median",
          "pm25_mean_annual" = "Mean",
          "pm25_pop_annual" = "Population-Weighted",
          "o3_max_annual" = "Maximum",
          "o3_med_annual" = "Median",
          "o3_mean_annual" = "Mean",
          "o3_pop_annual" = "Population-Weighted"
      )) +
      theme_minimal() +
      theme(
        plot.margin = margin(t = 20, r = 30, b = 20, l = 30, unit = "pt"),
        plot.title = element_text(size = 20, face = "bold"),
        axis.title.x = element_text(size = 16, face = "bold"),
        axis.title.y = element_text(size = 16, face = "bold"),
        axis.text.x = element_text(size = 13),
        axis.text.y = element_text(size = 13),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14)
      )

    })
  })
}
