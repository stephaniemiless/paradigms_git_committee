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
    tags$li(tags$a(href = " https://docs.airnowapi.org/", "USA EPA API", target = "_blank")),
    tags$li(tags$a(href = " https://ephtracking.cdc.gov/DataExplorer/", "CDC ER Data", target = "_blank")),
    tags$li(tags$a(href = " https://www.census.gov/data/developers/data-sets.html", "Demographic/Economic API", target = "_blank"))
  ),

  style = "margin-bottom: 30px;"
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
    plotOutput(ns("prevalence_plot"), height = "600px")
  ),
  style = "margin-bottom: 40px;"
),

fluidRow(
  column(
    width = 12,
    plotOutput(ns("ozone_plot"), height = "600px")
  ),
  style = "margin-bottom: 40px;"
),

fluidRow(
  column(
    width = 12,
    plotOutput(ns("pm25_plot"), height = "600px")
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
    years <- sort(unique(as.character(county_state_prev$year)))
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
        geom_text(aes(label = paste0(asth_prev_rate, "%"), vjust = -0.5), size = 6) +
        scale_y_continuous(limits = c(0, 15)) + 
        theme_classic() +
        labs(title = paste("States with the 5 Highest Asthma Prevalence Rates in", input$year),
          x = "State",
          y = "Asthma Prevalence Rate") +
            theme(
  plot.title = element_text(size = 18, face = "bold"), axis.text.x = element_text(size = 14)
)
    })

    output$ozone_plot <- renderPlot({
      state_aq %>%
        filter(year == input$year) %>%
        slice_max(order_by = o3_mean_annual, n = 5) %>%
        ggplot(aes(x = reorder(state, o3_mean_annual), y = o3_mean_annual)) +
        geom_col(fill = "#8A9A5B") +
        geom_text(aes(label = paste0(round(o3_mean_annual, 2), " ppb"), vjust = -0.5), size = 6) +
        scale_y_continuous(limits = c(0, 55)) + 
        theme_classic() +
        labs(
          title = paste("States with the 5 Highest Mean Ozone Levels in", input$year),
          x = "State",
          y = "Mean Ozone Level") +
            theme(
  plot.title = element_text(size = 18, face = "bold"), axis.text.x = element_text(size = 14)
)
        })
      
      output$pm25_plot <- renderPlot({
        state_aq %>%
          filter(year == input$year) %>%
          slice_max(order_by = pm25_mean_annual, n = 5) %>%
          ggplot(aes(x = reorder(state, pm25_mean_annual), y = pm25_mean_annual)) +
          geom_col(fill = "#8A9A5B") +
          geom_text(aes(label = paste0(round(pm25_mean_annual, 2), " \u00b5g/m\u00b3"), vjust = -0.5), size = 6) +
          scale_y_continuous(limits = c(0, 13)) + 
          theme_classic() +
          labs(
            title = paste("States with the 5 Highest Mean Particulate Matter 2.5 Levels in", input$year),
            subtitle = "PM 2.5 refers to particulate matter with a diameter of 2.5 microns or lower",
            x = "State",
            y = "Mean PM 2.5 Level") +
              theme(
  plot.title = element_text(size = 18, face = "bold"), axis.text.x = element_text(size = 14), plot.subtitle = element_text(size = 12)
)
    })

    })
}
