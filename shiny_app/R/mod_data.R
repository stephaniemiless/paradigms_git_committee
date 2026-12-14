# =============================================================================
# "Data" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: Browse and download the datasets used in the app.
#
# How this file works:
#   * data_ui()     = what the page shows (layout, inputs, output placeholders)
#   * data_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

data_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("About"),
    p(class = "text-muted", "[This page contains relevant information about the metrics reported to aid in interpretation and understanding the results of the dashboard]"),

    well_panel(
        style = "margin-bottom: 30px; text-align: justify;",
      h3("Metric Unites & Interpretation"),

      h5("Emergency Metrics"),
      p(
        "The emergency department metrics that are utilized in the tab are referring to the 
        Annual Emergency Department Visits related to Asthma. Data was retrieved at the state and county level. 
        The data for these emergency department visits were reported by the state's public health department to the CDC,
        which is why we were only able to report data for some states.
        This does not represent the number of individuals, since this is just reported as visits and an individual
        can visit the emergency department multiple times."
      ),
      h5("Prevalence Metrics"),
      p(
        "The prevalence metrics reported are at the state and county level. The data for the state level were
        reported by the state's respective public health department and the county level metrics were model based.
        The prevalence is for adults who currently report having asthma and prevalence of asthma in children is 
        not represented."
      ),

      h5("PM2.5 and Ozone"),
      p(
        "The data for the air quality metrics were retrieved at the state and county level. The metrics retrieved were
        the maximum, mean, median, and population-weighted metrics for the requested air quality indicators. 
        The data reported on the CDC National Environmental Public Health Tracker was retrieved from the EPA 
        AirNow API and then reported on that dashboard. "
      )

      
    ),

    div(class = "placeholder-box", "Placeholder 6 content goes here")
  )
}

data_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # ---- Your server code goes here --------------------------------------
    # Example:
    #
    # updateSelectInput(session, "state",
    #                   choices = sort(unique(data$state_air$state)))
    #
    # output$my_plot <- renderPlot({
    #   req(input$state)
    #   data$state_air |>
    #     dplyr::filter(state == input$state) |>
    #     ggplot(aes(year, pm25_mean_annual)) +
    #     geom_line() + geom_point() +
    #     theme_minimal()
    # })

  })
}
