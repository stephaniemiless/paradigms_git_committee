# =============================================================================
# "Predictions" tab
# -----------------------------------------------------------------------------
# Owner: [name]                                             # TODO
# Purpose: Machine learning models and predicted asthma outcomes.
#
# How this file works:
#   * predictions_ui()     = what the page shows (layout, inputs, output placeholders)
#   * predictions_server() = the code that builds those outputs
#   * Wrap every input/output ID in ns() in the UI, e.g. ns("my_plot"),
#     and refer to it without ns() in the server: output$my_plot.
#   * Datasets are in `data` (see R/data_loading.R), e.g. data$state_air
# =============================================================================

predictions_ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Placeholder 5"),
    p(class = "text-muted", "[Short description of this page]"),

    # ---- Your content goes here --------------------------------------------
    # Replace the placeholder below with cards, inputs and outputs. Example:
    #
    # layout_columns(
    #   col_widths = c(4, 8),
    #   card(card_header("Options"),
    #        selectInput(ns("state"), "State", choices = NULL)),
    #   card(card_header("Plot"), plotOutput(ns("my_plot")))
    # )

    div(class = "placeholder-box", "Placeholder 5 content goes here")
  )
}

predictions_server <- function(id, data) {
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
