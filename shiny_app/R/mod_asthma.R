# =============================================================================
# "Asthma Outcomes" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: EDA of asthma prevalence, ED visits and hospitalizations.
#
# How this file works:
#   * asthma_ui()     = what the page shows (layout, inputs, output placeholders)
#   * asthma_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

asthma_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Asmtha-Related Emergency Metrics By State"),
    p(class = "text-muted", "Select your desired state and pollutant to observe asthma-related emergency department visits by your selected air quality metric."),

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
            "Maximum" = "max",
            "Median" = "med",
            "Mean" = "mean",
            "Population-Weighted" = "pop"
          ),
          selected = "max",
          width = "100%"
        )
      )
    ),

    plotly::plotlyOutput(ns("plot"), height = "450px", width = "1000px")

  )
}

asthma_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    observe({
      states <- sort(unique(data$county_air$state))

      updateSelectInput(
        session,
        inputId = "state", 
        choices = states,
        selected = "California"
      )
    })

    emt_county <- full_join(data$emergency, data$county_air, by = c("state", "county", "year"))

    output$plot <- plotly::renderPlotly({

      req(input$state, input$pollutant, input$measurement)

      pollutant <- input$pollutant

      filter_data <- emt_county %>% filter(state == input$state, annual_emt_statecounty <= 15000)

      selected_column <- paste0(pollutant, "_", input$measurement, "_annual")

      filter_data <- filter_data %>% mutate(level = .data[[selected_column]]) %>%
      mutate(measurement = selected_column)

      if(input$pollutant == "pm25") {
        pollutant <- "PM2.5"
      } else {
        pollutant <- "O3"
      }

      measurement_label <- switch(
        input$measurement,
        "max" = "Maximum",
        "med" = "Median",
        "mean" = "Mean",
        "pop" = "Population-Weighted"
      )

      p <- ggplot(filter_data, aes(x = annual_emt_statecounty, y = level, color = year,
        text = paste0("<br>County: ", county, "</br>",
                      "Year: ", year,
                      "<br>Annual Asthma-Related ED Visits: ", annual_emt_statecounty, "</br>",
                      paste(measurement_label, pollutant, "Level: "), round(level, 4)))) +
      geom_point() +
      labs(
        title = paste("Emergency Department Visits for Asthma by", pollutant, "for", input$state),
        y = paste(measurement_label, pollutant, "Level"),
        x = "Annual Asthma-Related Emergency Department Visits",
        subtitle = "Observations with EMT visits greater than 15000 were excluded for readability",
        color = "Year") +
      theme_minimal()

      plotly::ggplotly(p, tooltip = "text") %>% plotly::layout(
        title = list(
          text = paste0("Emergency Department Visits for Asthma by ", pollutant, " for ", input$state,
          "<br><sup>Observations with EMT visits greater than 15000 were excluded for readability.</sup>"
      ), y = 0.95))

    })
  })
}
