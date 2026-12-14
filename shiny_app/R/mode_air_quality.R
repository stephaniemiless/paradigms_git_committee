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
    p(class = "text-muted", "Select your desired state, pollutant, and air quality metric."),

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

    plotly::plotlyOutput(ns("plot"), width = "100%", height = "60vh"),

    card(
      class = "mt-4",
      card_header("Annual Values"),
      DT::DTOutput(ns("table"))
    )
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

    # ---- Plot ---------------------------------------------------------------
    output$plot <- plotly::renderPlotly({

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
          tidyr::pivot_longer(
            cols = dplyr::all_of(measurement_columns),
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

      measurement_labels <- c(
        "Maximum",
        "Median",
        "Mean",
        "Population-Weighted"
      )

      filter_data <- filter_data %>%
        mutate(
          measurement = factor(
            measurement,
            levels = measurement_columns,
            labels = measurement_labels
          )
        )

      if (input$pollutant == "pm25") {
        pollutant <- "PM2.5"
      } else {
        pollutant <- "O3"
      }

      p <- ggplot(filter_data, aes(
        x = year, y = level, color = measurement, group = measurement,
        text = paste0("<br>Year: ", year, "</br>",
                      paste(pollutant, "Level: "), round(level, 4))
      )) +
        geom_line(linewidth = 1) +
        geom_point(size = 3) +
        labs(
          title = paste("Annual", pollutant, "Levels in", input$state, "(2016–2022)"),
          x = "Year",
          y = paste(pollutant, "Level")
        ) +
        scale_x_continuous(breaks = 2016:2022) +
        scale_color_manual(
          values = c(
            "Maximum"             = "#A0522D",  # sienna
            "Median"              = "#6B8E23",  # moss
            "Mean"                = "#3E6B48",  # forest green
            "Population-Weighted" = "#C49A45"   # ochre
          ),
          name = paste(pollutant, "Measurement")
        ) +
        theme_minimal()

      plotly::ggplotly(p, tooltip = "text")
    })

    # ---- Table (below the plot) --------------------------------------------
    output$table <- DT::renderDT({

      req(input$state, input$pollutant, input$measurement)

      measures <- c(max = "Maximum", med = "Median",
                    mean = "Mean", pop = "Population-Weighted")
      if (input$measurement != "all") measures <- measures[input$measurement]

      cols <- paste0(input$pollutant, "_", names(measures), "_annual")

      table_data <- data$state_air %>%
        filter(state == input$state) %>%
        arrange(year) %>%
        select(Year = year, dplyr::all_of(setNames(cols, measures)))

      DT::datatable(
        table_data,
        rownames = FALSE,
        options = list(dom = "t")   # just the table: no search box or paging
      ) %>%
        DT::formatRound(columns = unname(measures), digits = 2)
    })

  })
}