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
    h2("Asthma-Related Emergency Metrics By State"),
    p(class = "text-muted", "Select your desired state and pollutant to observe asthma-related emergency department visits by your selected air quality metric."), 
    p("Note: For the pollutant options, O3 refers to Ozone and PM2.5 refers to particute matter 2.5"),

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

    plotly::plotlyOutput(ns("plot"), width = "100%", height = "60vh"),

    p(""),

    p(strong(tags$sup("*"), "The following states are not available for viewing due to a lack of county-level data or overlapping years"), ": Alabama, Arkansas, Connecticut, Delaware, District of Columbia, Georgia, Idaho, Illinois, Mississippi, Montana, Nevada, North Carolina, North Dakota, Ohio, Oklahoma, South Dakota, Texas, Virginia, Washington, West Virginia and Wyoming")

  )
}

asthma_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # Keep only county-years that have BOTH asthma ED visits and air quality data
    emt_county <- inner_join(data$emergency, data$county_air,
                             by = c("state", "county", "year")) %>%
      filter(!is.na(annual_emt_statecounty), annual_emt_statecounty <= 15000)

    # Dropdown only lists states with data for the chosen pollutant + measurement
    observe({
      req(input$pollutant, input$measurement)

      selected_column <- paste0(input$pollutant, "_", input$measurement, "_annual")

      states <- emt_county %>%
        filter(!is.na(.data[[selected_column]])) %>%
        distinct(state) %>%
        arrange(state) %>%
        pull(state)

      current <- isolate(input$state)
      selected <- if (isTRUE(current %in% states)) current
                  else if ("California" %in% states) "California"
                  else states[1]

      updateSelectInput(session, "state", choices = states, selected = selected)
    })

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
      scale_color_gradient(low = "#C9D8A8", high = "#2F4F3A", name = "Year") +
      labs(
        title = paste("Emergency Department Visits for Asthma by", pollutant, "for", input$state),
        y = paste(measurement_label, pollutant, "Level"),
        x = "Annual Asthma-Related Emergency Department Visits",
        subtitle = "Observations with EMT visits greater than 15000 were excluded for readability",
        color = "Year") +
      theme_classic() 
      
      plotly::ggplotly(p, tooltip = "text") %>% plotly::layout(
        title = list(
          text = paste0("Emergency Department Visits for Asthma by ", pollutant, " for ", input$state,
          "<br><sup>Observations with EMT visits greater than 15000 were excluded for readability.</sup>"
      ), y = 0.95)) %>% plotly::style(marker.opacity = 0.75)

    })
  })
}
