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

    wellPanel(
      style = "margin-bottom: 30px; text-align: justify;",

      h3("Motivation & Background"),

      h5("Why This Matters"),
      p("Climate change exacerbates the health impacts of poor air quality. The
WHO estimates that air pollution is responsible for 7 million premature deaths annually, making it one
of the largest global risk factors for death, trailing only high blood pressure, smoking, and diabetes.
Climate change drives frequency and intensity of wildfires, increased tropospheric ozone, and stagnant air
particularly in urban areas. Particulate matter and smog cause acute respiratory damage and increase
asthma prevalence. Through this dashboard, we hope to evaluate how air quality and asthma rates vary
geographically, which could inform at-risk populations, national economic impact, and potential policy
interventions."),

      h5("Asthma and Air Quality"),
      p("There are many different works involved with working with the air quality index and asthma or respiratory
flare ups. Throughout them, a consistent finding emerges—poor air quality has a significant association with increased emergency department visits and hospitalizations for asthma and other respiratory
conditions. Short-term exposure to air pollutants especially contribute to these adverse health outcomes,
resulting in substantial healthcare utilization and socioeconomic burden. "),

      h5("Data Sources"),
      tags$ul(
        tags$li(tags$a(href = "https://docs.airnowapi.org/", "USA EPA API", target = "_blank")),
        tags$li(tags$a(href = "https://ephtracking.cdc.gov/DataExplorer/", "CDC ER Data", target = "_blank")),
        tags$li(tags$a(href = "https://www.census.gov/data/developers/data-sets.html", "Demographic/Economic API", target = "_blank"))
      )
    ),

    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = ns("metric"),
          label = "Show",
          choices = c(
            "Asthma Prevalence" = "prevalence",
            "Mean Ozone"        = "ozone",
            "Mean PM2.5"        = "pm25"
          ),
          selected = "prevalence",
          width = "100%"
        )
      ),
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

    plotOutput(ns("top5_plot"), height = "600px")
  )
}

overview_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    county_state_prev <- data$county_state_prevalence %>%
      rename(
        county_level_label = annual_emt_statelabel,
        county_level_prev  = annual_emt_statecounty
      )

    # One state-level table per metric, all with columns: state, year, value
    prevalence_data <- county_state_prev %>%
      filter(!is.na(asth_prev_rate)) %>%
      distinct(state, year, value = asth_prev_rate)

    ozone_data <- data$state_air %>%
      select(state, year, value = o3_mean_annual)

    pm25_data <- data$state_air %>%
      select(state, year, value = pm25_mean_annual)

    # Settings for each metric: data, labels, axis limit
    metric_settings <- list(
      prevalence = list(
        data     = prevalence_data,
        title    = "States with the 5 Highest Asthma Prevalence Rates in",
        subtitle = NULL,
        y_label  = "Asthma Prevalence Rate",
        unit     = "%",
        digits   = 1,
        y_max    = 15
      ),
      ozone = list(
        data     = ozone_data,
        title    = "States with the 5 Highest Mean Ozone Levels in",
        subtitle = NULL,
        y_label  = "Mean Ozone Level",
        unit     = " ppb",
        digits   = 2,
        y_max    = 55
      ),
      pm25 = list(
        data     = pm25_data,
        title    = "States with the 5 Highest Mean Particulate Matter 2.5 Levels in",
        subtitle = "PM 2.5 refers to particulate matter with a diameter of 2.5 microns or lower",
        y_label  = "Mean PM 2.5 Level",
        unit     = " \u00b5g/m\u00b3",
        digits   = 2,
        y_max    = 13
      )
    )

    # Year choices depend on the metric (prevalence: 2016-2021, air: 2016-2022)
    observeEvent(input$metric, {
      years <- sort(unique(as.character(metric_settings[[input$metric]]$data$year)))
      current <- isolate(input$year)
      selected <- if (isTRUE(current %in% years)) current
                  else if ("2021" %in% years) "2021"
                  else tail(years, 1)
      updateSelectInput(session, "year", choices = years, selected = selected)
    })

    output$top5_plot <- renderPlot({
      req(input$metric, input$year)

      s <- metric_settings[[input$metric]]

      s$data %>%
        filter(year == input$year) %>%
        slice_max(order_by = value, n = 5) %>%
        ggplot(aes(x = reorder(state, value), y = value)) +
        geom_col(fill = "#8A9A5B") +
        geom_text(
          aes(label = paste0(round(value, s$digits), s$unit)),
          vjust = -0.5, size = 6
        ) +
        scale_y_continuous(limits = c(0, s$y_max)) +
        theme_classic() +
        labs(
          title    = paste(s$title, input$year),
          subtitle = s$subtitle,
          x        = "State",
          y        = s$y_label
        ) +
        theme(
          plot.title    = element_text(size = 18, face = "bold"),
          plot.subtitle = element_text(size = 12),
          axis.text.x   = element_text(size = 14)
        )
    })

  })
}