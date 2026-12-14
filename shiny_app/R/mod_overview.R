# =============================================================================
# "Overview" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: Project summary and headline numbers / key figures.
#
# How this file works:
#   * overview_ui()     = what the page shows (layout, inputs, output placeholders)
#   * overview_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

overview_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("State Level Asthma Prevalence and Pollutant Overview"),

    p(
      class = "text-muted",
      "This page contains information for dashboard motivations and states with the highest asthma prevalence and pollutant levels for various years"
    ),

    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = ns("year"),
          label = "Year",
          choices = NULL,
          selected = NULL,
          width = "100%"
        )
      )
    ),

  fluidRow(
  column(
    width = 12,
    plotOutput(ns("prevalence_plot"), height = "400px")
  )
),

fluidRow(
  column(
    width = 12,
    plotOutput(ns("ozone_plot"), height = "400px")
  )
),

fluidRow(
  column(
    width = 12,
    plotOutput(ns("pm25_plot"), height = "400px")
  )
)
  )
}

overview_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    county_state_prev <- data$county_state_prevalence
    county_state_prev <- county_state_prev %>%
      rename(
        county_level_label = annual_emt_statelabel,
        county_level_prev = annual_emt_statecounty)
    state_aq <- data$state_air
    years <- sort(unique(as.character(state_aq$year)))
    updateSelectInput(
      session,
      inputId = "year",
      choices = years,
      selected = "2021")

    output$prevalence_plot <- renderPlot({
      county_state_prev %>%
        filter(year == input$year) %>%
        distinct(state, .keep_all = TRUE) %>%
        slice_max(order_by = asth_prev_rate, n = 5) %>%
        ggplot(aes(x = reorder(state, asth_prev_rate), y = asth_prev_rate)) +
        geom_col(fill = "#8A9A5B") +
        geom_text(aes(label = asth_prev_rate, vjust = -0.5)) +
        scale_y_continuous(limits = c(0, 15)) + 
        theme_minimal() +
        labs(title = paste("States with the 5 Highest Asthma Prevalence Rates in", input$year),
          x = "State",
          y = "Asthma Prevalence Rate")
    })

    output$ozone_plot <- renderPlot({
      state_aq %>%
        filter(year == input$year) %>%
        slice_max(order_by = o3_mean_annual, n = 5) %>%
        ggplot(aes(x = reorder(state, o3_mean_annual), y = o3_mean_annual)) +
        geom_col(fill = "#8A9A5B") +
        geom_text(aes(label = round(o3_mean_annual, 2), vjust = -0.5)) +
        scale_y_continuous(limits = c(0, 55)) + 
        theme_minimal() +
        labs(
          title = paste("States with the 5 Highest Mean Ozone Levels in", input$year),
          x = "State",
          y = "Mean Ozone Level")
        })
      
      output$pm25_plot <- renderPlot({
        state_aq %>%
          filter(year == input$year) %>%
          slice_max(order_by = pm25_mean_annual, n = 5) %>%
          ggplot(aes(x = reorder(state, pm25_mean_annual), y = pm25_mean_annual)) +
          geom_col(fill = "#8A9A5B") +
          geom_text(aes(label = round(pm25_mean_annual, 2), vjust = -0.5)) +
          scale_y_continuous(limits = c(0, 15)) + 
          theme_minimal() +
          labs(
            title = paste("States with the 5 Highest Mean Particulate Matter 2.5 Levels in", input$year),
            subtitle = "PM 2.5 refers to particulate matter with a diameter of 2.5 microns or lower",
            x = "State",
            y = "Mean PM 2.5 Level")
    })

    })
}
