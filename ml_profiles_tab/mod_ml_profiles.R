# =============================================================================
# "Community Profiles & Asthma" tab (machine learning)
# -----------------------------------------------------------------------------
# Owner: Eva Breiland
#
# Shows the results of sdoh_cluster_asthma_model.R (repo root):
#   * counties grouped into community profiles by social determinants of
#     health (k-means),
#   * a random forest predicting county asthma prevalence from SDOH + PM2.5 +
#     ozone,
#   * feature importance and SHAP values by profile.
#
# The tab only READS precomputed results (ml_output/ml_results.rds); nothing
# is trained when the app runs. Rerun sdoh_cluster_asthma_model.R to refresh.
#
# Same structure as the other tabs:
#   ml_profiles_ui(id)                 page layout
#   ml_profiles_server(id, data, ...)  builds the outputs
# `data` (the shared project data) is accepted for consistency but not used.
#
# Packages: shiny, bslib, dplyr, plotly (all already used by the dashboard)
# =============================================================================

# ---- Constants --------------------------------------------------------------

ML_COUNTY_GEOJSON <-
  "https://raw.githubusercontent.com/plotly/datasets/master/geojson-counties-fips.json"

# Profile colours, validated for colour-vision deficiency on the dashboard's
# cream background. Order follows the profile levels in the results file.
ML_PROFILE_COLORS <- c("#2E78B0", "#5E9A3A", "#E0A526", "#B4442E")
ML_MUTED      <- "#D9D6CC"   # counties outside the selected profiles
ML_DIV_NEG    <- "#2E6DA4"   # diverging: below average / lowers prediction
ML_DIV_MID    <- "#EDEBE4"
ML_DIV_POS    <- "#B4442E"   # diverging: above average / raises prediction
ML_SEQ        <- list(c(0, "#E5F5E0"), c(1, "#1F5F33"))

ML_VAR_LABELS <- c(
  median_age         = "Median age",
  pct_under18        = "% under 18",
  pct_65plus         = "% 65 and older",
  median_income      = "Median household income",
  poverty_rate       = "Poverty rate",
  uninsured_rate     = "Uninsured rate",
  pct_bachelors_plus = "% bachelor's degree or higher",
  log_population     = "Population",
  pm25_mean          = "PM2.5",
  o3_mean            = "Ozone",
  block_socioeconomic = "All socioeconomic",
  block_demographic   = "All demographic",
  block_air_quality   = "All air quality"
)

ML_PROFILE_BLURBS <- c(
  "Affluent, urban" =
    "Highest incomes and education, lowest poverty, and the largest populations.",
  "Middle-income" =
    "Close to the national average on most indicators. The largest group of counties.",
  "Older, rural" =
    "The oldest populations (about 28% aged 65+) in small, mostly rural counties.",
  "High poverty, low insurance" =
    "Highest poverty and uninsured rates and the lowest incomes."
)

# ---- Helpers ----------------------------------------------------------------

# Variable label for use mid-sentence ("poverty rate", but keep "PM2.5")
ml_lower <- function(x) ifelse(grepl("^PM|^Ozone", x),
                               sub("^Ozone", "ozone", x),
                               paste0(tolower(substr(x, 1, 1)), substring(x, 2)))

# `%||%` is built into R >= 4.4; define it for older versions
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x)) y else x
}

# Plain striped HTML table (Bootstrap classes), for small summary tables
ml_html_table <- function(df) {
  tags$table(
    class = "table table-sm table-striped",
    tags$thead(tags$tr(lapply(names(df), tags$th))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i)
      tags$tr(lapply(df[i, ], function(v) tags$td(as.character(v)))))))
}

ml_fmt <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")

ml_var_value <- function(var, x) {
  switch(var,
         median_income  = paste0("$", ml_fmt(x, 0)),
         log_population = ml_fmt(exp(x), 0),
         median_age     = paste(ml_fmt(x, 1), "yrs"),
         pm25_mean      = paste(ml_fmt(x, 1), "\u00b5g/m\u00b3"),
         o3_mean        = paste(ml_fmt(x, 1), "ppb"),
         paste0(ml_fmt(x, 1), "%"))
}

#' Find and read ml_results.rds. Works from the repo root, from shiny_app/
#' (the group dashboard) and from this folder.
load_ml_results <- function(path = NULL) {
  candidates <- c(path,
                  "ml_output/ml_results.rds",
                  "../ml_output/ml_results.rds",
                  "../../ml_output/ml_results.rds")
  found <- candidates[file.exists(candidates)][1]
  if (is.na(found)) {
    stop("ml_results.rds not found. Run sdoh_cluster_asthma_model.R ",
         "from the repo root first.")
  }
  readRDS(found)
}

#' Reshape the saved results into what the tab needs.
prep_ml_results <- function(res) {
  feats   <- res$features
  shap_c  <- paste0("shap_", feats)
  cr      <- as.data.frame(res$county_results)
  cr$cluster <- factor(as.character(cr$cluster),
                       levels = as.character(res$profiles$cluster))
  profiles <- levels(cr$cluster)
  colors   <- setNames(ML_PROFILE_COLORS[seq_along(profiles)], profiles)
  
  S <- as.matrix(cr[, shap_c]); colnames(S) <- feats
  for (b in names(res$blocks)) {
    cr[[paste0("shap_block_", b)]] <- rowSums(S[, res$blocks[[b]], drop = FALSE])
  }
  top_i <- max.col(abs(S), ties.method = "first")
  cr$top_driver <- ML_VAR_LABELS[feats[top_i]]
  cr$top_driver_value <- S[cbind(seq_len(nrow(S)), top_i)]
  cr$gap <- cr$asthma_prev - cr$asthma_pred_cv
  
  cr$hover <- paste0(
    "<b>", cr$county, ", ", cr$state, "</b>",
    "<br>Profile: ", cr$cluster,
    "<br>Asthma: ", ml_fmt(cr$asthma_prev), "% observed, ",
    ml_fmt(cr$asthma_pred_cv), "% predicted",
    "<br>Poverty ", ml_fmt(cr$poverty_rate), "% \u00b7 PM2.5 ",
    ml_fmt(cr$pm25_mean), " \u00b5g/m\u00b3",
    "<br>Largest driver: ", cr$top_driver, " (",
    ifelse(cr$top_driver_value >= 0, "+", ""), ml_fmt(cr$top_driver_value, 2),
    " pts)<br><i>Click for the full breakdown</i>")
  
  list(res = res, counties = cr, features = feats, profiles = profiles,
       colors = colors, states = sort(unique(cr$state)))
}

# Small building blocks for the page -----------------------------------------

ml_takeaway <- function(value, text, accent) {
  div(class = "ml-takeaway", style = paste0("border-top-color:", accent, ";"),
      div(class = "ml-takeaway-value", value),
      div(class = "ml-takeaway-text", text))
}

ml_profile_legend <- function(colors) {
  div(class = "ml-legend",
      lapply(names(colors), function(p)
        span(class = "ml-legend-item",
             span(class = "ml-swatch", style = paste0("background:", colors[[p]])),
             p)))
}

ml_css <- "
.ml-takeaway { background: #FFFFFF; border: 1px solid #D5DCC4; border-top: 4px solid;
  border-radius: 0.6rem; padding: 0.9rem 1rem; height: 100%; }
.ml-takeaway-value { font-family: Lora, serif; font-size: 1.45rem; font-weight: 700;
  color: #2F4F3A; line-height: 1.2; margin-bottom: 0.35rem; }
.ml-takeaway-text { font-size: 0.92rem; color: #3B463C; }
.ml-why { background: #EEF2E6; border-left: 4px solid #3E6B48; border-radius: 0.4rem;
  padding: 0.9rem 1.1rem; margin: 1rem 0 0.5rem 0; }
.ml-why h5 { margin-bottom: 0.4rem; }
.ml-why ul { margin-bottom: 0.3rem; }
.ml-legend { display: flex; flex-wrap: wrap; gap: 0.4rem 1.1rem; font-size: 0.9rem;
  margin-bottom: 0.25rem; }
.ml-legend-item { display: inline-flex; align-items: center; gap: 0.35rem; }
.ml-swatch { width: 14px; height: 14px; border-radius: 3px; display: inline-block; }
.ml-stat-row { display: flex; justify-content: space-between; border-bottom: 1px solid #ECE8DC;
  padding: 0.2rem 0; font-size: 0.92rem; }
.ml-stat-row span:last-child { font-variant-numeric: tabular-nums; }
.ml-muted { color: #6B6F66; font-size: 0.88rem; }
.ml-methods p, .ml-methods li { font-size: 0.95rem; }
.ml-methods table { font-size: 0.9rem; }
/* The dashboard makes its main tab bar sticky; keep this tab's sub-tabs static */
.main-tabs .ml-subtabs .tabbable > .nav, .ml-subtabs .tabbable > .nav {
  position: static; margin-top: 0; padding-top: 0; background: transparent; }
"

# ---- UI ---------------------------------------------------------------------

ml_profiles_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$head(tags$style(HTML(ml_css))),
    
    h2("Community Profiles & Asthma"),
    p(class = "text-muted",
      "We grouped U.S. counties into four community profiles based on social",
      "determinants of health, then trained a machine learning model to predict",
      "county asthma prevalence from those factors plus air pollution.",
      "SHAP values show what drives the prediction in each county and profile."),
    
    # ---- Key takeaways (always visible) ------------------------------------
    h4("Key takeaways"),
    uiOutput(ns("takeaways")),
    uiOutput(ns("why")),
    
    # ---- Sub-pages ----------------------------------------------------------
    div(class = "ml-subtabs", navset_underline(
      id = ns("subtabs"),
      
      nav_panel(
        "Map explorer",
        layout_columns(
          fill = FALSE, class = "mt-3",
          col_widths = c(3, 9),
          div(
            selectInput(ns("state"), "State", choices = NULL),
            radioButtons(
              ns("color_by"), "Color counties by",
              choices = c(
                "Community profile"                = "profile",
                "Observed asthma prevalence"       = "observed",
                "Model gap (observed \u2212 predicted)" = "gap",
                "Driver of predicted asthma (SHAP)" = "shap"
              ),
              selected = "profile"
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'shap'", ns("color_by")),
              selectInput(ns("shap_var"), "Driver",
                          choices = NULL)
            ),
            checkboxGroupInput(ns("profiles"), "Show profiles",
                               choices = NULL),
            uiOutput(ns("map_note"))
          ),
          div(
            uiOutput(ns("map_legend")),
            plotly::plotlyOutput(ns("map"), height = "560px")
          )
        ),
        layout_columns(
          fill = FALSE, class = "mt-3",
          col_widths = c(7, 5),
          card(fill = FALSE, card_header(uiOutput(ns("county_title"), inline = TRUE)),
               uiOutput(ns("county_summary")),
               plotly::plotlyOutput(ns("county_shap"), height = "340px")),
          card(fill = FALSE, card_header("Profile summary"),
               uiOutput(ns("profile_card")))
        )
      ),
      
      nav_panel(
        "Compare profiles",
        card(fill = FALSE, class = "mt-3", card_header("Profile averages"),
             p(class = "ml-muted",
               "Profiles were built from the social determinants only. Air quality",
               "and asthma are shown for comparison and were not used to form the groups."),
             tableOutput(ns("profile_table"))),
        layout_columns(
          fill = FALSE, class = "mt-3", gap = "1.5rem",
          col_widths = breakpoints(sm = 12, xxl = c(7, 5)),
          card(fill = FALSE, card_header("How each factor shifts predicted asthma, by profile"),
               p(class = "ml-muted",
                 "Average SHAP value in percentage points of asthma prevalence.",
                 "Red raises predicted asthma relative to the average prediction; blue lowers it."),
               plotly::plotlyOutput(ns("shap_heatmap"), height = "470px")),
          card(fill = FALSE, card_header("PM2.5\u2013asthma association by profile"),
               p(class = "ml-muted",
                 "Change in asthma prevalence (percentage points) per 1 \u00b5g/m\u00b3",
                 "of PM2.5, comparing counties within the same state, with 95% CI."),
               plotly::plotlyOutput(ns("pm25_plot"), height = "300px"),
               uiOutput(ns("share_table")))
        )
      ),
      
      nav_panel(
        "Methods & limitations",
        uiOutput(ns("methods"))
      )
    ))
  )
}

# ---- Server -----------------------------------------------------------------

ml_profiles_server <- function(id, data = NULL, results = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ml <- prep_ml_results(if (is.null(results)) load_ml_results() else results)
    res <- ml$res
    cr  <- ml$counties
    map_source <- ns("map")
    
    # ---- Inputs -------------------------------------------------------------
    updateSelectInput(session, "state",
                      choices = c("All states" = "all", ml$states),
                      selected = "all")
    shap_choices <- c(paste0("shap_", ml$features),
                      paste0("shap_block_", names(res$blocks)))
    names(shap_choices) <- ML_VAR_LABELS[sub("^shap_", "", shap_choices)]
    updateSelectInput(session, "shap_var", choices = shap_choices,
                      selected = "shap_block_socioeconomic")
    updateCheckboxGroupInput(session, "profiles",
                             choices = ml$profiles, selected = ml$profiles)
    
    # ---- Key takeaways -------------------------------------------------------
    prof  <- as.data.frame(res$profiles)
    share <- as.data.frame(res$block_share)
    pm    <- as.data.frame(res$pm25_by_cluster)
    acc   <- res$accuracy
    accp  <- as.data.frame(res$accuracy_by_cluster)
    
    hi <- prof[which.max(prof$asthma_prev), ]
    lo <- prof[which.min(prof$asthma_prev), ]
    pos <- pm[pm$ci_low > 0, ]
    worst <- accp[which.max(accp$RMSE), ]
    
    output$takeaways <- renderUI({
      soc <- range(share$share_socioeconomic) * 100
      air <- range(share$share_air_quality) * 100
      pm_phrase <- if (abs(hi$pm25_mean - lo$pm25_mean) < 0.5) {
        sprintf("even though their average PM2.5 is about the same (%s vs %s \u00b5g/m\u00b3).",
                ml_fmt(hi$pm25_mean), ml_fmt(lo$pm25_mean))
      } else {
        sprintf("with average PM2.5 of %s vs %s \u00b5g/m\u00b3.",
                ml_fmt(hi$pm25_mean), ml_fmt(lo$pm25_mean))
      }
      t3 <- if (nrow(pos) == 1) {
        ml_takeaway(
          pos$cluster,
          sprintf(paste("is the only profile where counties with higher PM2.5 have",
                        "clearly higher asthma (+%s points per \u00b5g/m\u00b3, 95%% CI %s to %s).",
                        "In the other profiles the association is close to zero."),
                  ml_fmt(pos$pm25_coef, 3), ml_fmt(pos$ci_low, 3), ml_fmt(pos$ci_high, 3)),
          ml$colors[[pos$cluster]])
      } else if (nrow(pos) == 0) {
        ml_takeaway("No profile",
                    "shows a clearly positive PM2.5\u2013asthma association after comparing counties within states.",
                    "#3E6B48")
      } else {
        ml_takeaway(paste(nrow(pos), "profiles"),
                    paste("show a positive PM2.5\u2013asthma association:",
                          paste(pos$cluster, collapse = ", ")),
                    "#3E6B48")
      }
      
      layout_columns(
        fill = FALSE,
        col_widths = c(3, 3, 3, 3),
        ml_takeaway(
          sprintf("%.0f\u2013%.0f%%", soc[1], soc[2]),
          sprintf(paste("of what drives the model's asthma predictions is socioeconomic",
                        "(poverty, income, insurance, education) in every profile.",
                        "Air pollution accounts for %.0f\u2013%.0f%%."), air[1], air[2]),
          "#3E6B48"),
        ml_takeaway(
          sprintf("%s%% vs %s%%", ml_fmt(hi$asthma_prev), ml_fmt(lo$asthma_prev)),
          paste0("average asthma prevalence in \u201c", hi$cluster, "\u201d vs \u201c",
                 lo$cluster, "\u201d counties, ", pm_phrase),
          ml$colors[[as.character(hi$cluster)]]),
        t3,
        ml_takeaway(
          sprintf("R\u00b2 = %s", ml_fmt(acc["Random forest", "R2"], 2)),
          paste0("when predicting asthma in states the model never saw. Predictions miss most in \u201c",
                 worst$cluster, "\u201d counties, so these data leave part of their burden unexplained."),
          "#6B6F66")
      )
    })
    
    output$why <- renderUI({
      div(class = "ml-why",
          h5("Why this matters"),
          tags$ul(
            tags$li(strong("Asthma burden follows social conditions more than measured pollution."),
                    " At the county level, where asthma is highest tracks poverty, income and",
                    " insurance more closely than outdoor PM2.5 or ozone. Air quality policy on",
                    " its own would miss much of where the burden sits."),
            tags$li(strong("Pollution matters more in some places than others."),
                    " The PM2.5\u2013asthma link differs by community type, so air quality",
                    " interventions may do the most good where that link is strongest."),
            tags$li(strong("Targeting can combine both."),
                    " Profiles give health departments a simple way to match asthma prevention",
                    " and care resources to community conditions, not just pollution readings."),
            tags$li(strong("Unexplained burden is a lead."),
                    " Counties with far more asthma than the model predicts (\u201cModel gap\u201d",
                    " on the map) point to factors these data don't capture, such as housing,",
                    " indoor air, local emission sources or access to care.")),
          p(class = "ml-muted", style = "margin-bottom:0",
            "These are associations between county averages, not causal effects on individuals.",
            " See Methods & limitations."))
    })
    
    # ---- Map ----------------------------------------------------------------
    map_data <- reactive({
      req(input$state)
      d <- cr
      if (input$state != "all") d <- d[d$state == input$state, ]
      d$shown <- d$cluster %in% input$profiles
      d
    })
    
    output$map_legend <- renderUI({
      req(input$color_by)
      if (input$color_by == "profile") {
        ml_profile_legend(ml$colors[ml$profiles %in% input$profiles])
      } else {
        txt <- switch(input$color_by,
                      observed = "Darker green = higher asthma prevalence (% of adults).",
                      gap = paste("Red = more asthma than the model predicts; blue = less.",
                                  "Grey = close to the prediction."),
                      shap = paste("Red = this factor raises predicted asthma relative to the",
                                   "average county; blue = lowers it (percentage points)."))
        p(class = "ml-muted", style = "margin-bottom:0.25rem", txt)
      }
    })
    
    output$map_note <- renderUI({
      p(class = "ml-muted",
        sprintf("%s counties in %s states. Connecticut is not included (its county",
                format(nrow(cr), big.mark = ","), length(ml$states)),
        "boundaries differ between the census and air quality files).",
        "Profiles you untick appear grey.")
    })
    
    output$map <- plotly::renderPlotly({
      req(input$color_by, input$state)
      d <- map_data()
      shown <- d[d$shown, ]
      hidden <- d[!d$shown, ]
      
      p <- plotly::plot_ly(source = map_source)
      
      if (nrow(hidden) > 0) {
        p <- p |> plotly::add_trace(
          type = "choropleth", geojson = ML_COUNTY_GEOJSON,
          locations = hidden$GEOID, z = rep(1, nrow(hidden)),
          customdata = hidden$GEOID, text = hidden$hover, hoverinfo = "text",
          colorscale = list(c(0, ML_MUTED), c(1, ML_MUTED)), showscale = FALSE,
          marker = list(line = list(color = "white", width = 0.3)),
          name = "Not selected")
      }
      
      if (nrow(shown) > 0 && input$color_by == "profile") {
        for (pr in intersect(ml$profiles, unique(as.character(shown$cluster)))) {
          s <- shown[shown$cluster == pr, ]
          col <- ml$colors[[pr]]
          p <- p |> plotly::add_trace(
            type = "choropleth", geojson = ML_COUNTY_GEOJSON,
            locations = s$GEOID, z = rep(1, nrow(s)),
            customdata = s$GEOID, text = s$hover, hoverinfo = "text",
            colorscale = list(c(0, col), c(1, col)), showscale = FALSE,
            marker = list(line = list(color = "white", width = 0.3)),
            name = pr)
        }
      } else if (nrow(shown) > 0) {
        if (input$color_by == "observed") {
          z <- shown$asthma_prev; cs <- ML_SEQ; title <- "Asthma (%)"
          zr <- list(zmin = min(cr$asthma_prev), zmax = max(cr$asthma_prev))
        } else {
          z <- if (input$color_by == "gap") shown$gap else shown[[req(input$shap_var)]]
          all_z <- if (input$color_by == "gap") cr$gap else cr[[input$shap_var]]
          lim <- max(stats::quantile(abs(all_z), 0.98, na.rm = TRUE), 0.01)
          z <- pmax(pmin(z, lim), -lim)
          cs <- list(c(0, ML_DIV_NEG), c(0.5, ML_DIV_MID), c(1, ML_DIV_POS))
          title <- if (input$color_by == "gap") "Observed \u2212<br>predicted<br>(pts)" else "SHAP<br>(pts)"
          zr <- list(zmin = -lim, zmax = lim)
        }
        p <- p |> plotly::add_trace(
          type = "choropleth", geojson = ML_COUNTY_GEOJSON,
          locations = shown$GEOID, z = z, zmin = zr$zmin, zmax = zr$zmax,
          customdata = shown$GEOID, text = shown$hover, hoverinfo = "text",
          colorscale = cs,
          marker = list(line = list(color = "white", width = 0.3)),
          colorbar = list(title = list(text = title), thickness = 14, len = 0.6))
      }
      
      p |>
        plotly::layout(
          showlegend = FALSE,
          geo = list(
            scope = "usa", projection = list(type = "albers usa"),
            fitbounds = if (input$state == "all") FALSE else "locations",
            showlakes = FALSE, bgcolor = "rgba(0,0,0,0)",
            showland = TRUE, landcolor = "#ECE9E0", subunitcolor = "white"),
          paper_bgcolor = "rgba(0,0,0,0)",
          hoverlabel = list(font = list(size = 13), bgcolor = "white"),
          margin = list(t = 10, l = 0, r = 0, b = 0)) |>
        plotly::config(displayModeBar = FALSE) |>
        plotly::event_register("plotly_click")
    })
    
    # ---- Selected county ----------------------------------------------------
    # Default: Baltimore City, MD if present, otherwise the first county.
    selected_geoid <- reactiveVal(if ("24510" %in% cr$GEOID) "24510" else cr$GEOID[1])
    
    # (suppressWarnings: the click source is not registered until the map's
    # first render, which makes plotly warn once at startup)
    map_click <- reactive(suppressWarnings(
      plotly::event_data("plotly_click", source = map_source)))
    observeEvent(map_click(), {
      ev <- map_click()
      g <- ev$customdata
      if (!is.null(g) && length(g) && g[[1]] %in% cr$GEOID) selected_geoid(g[[1]])
    })
    
    # When a state is chosen, jump to its most populous county
    observeEvent(input$state, {
      if (!is.null(input$state) && input$state != "all") {
        s <- cr[cr$state == input$state, ]
        if (!(selected_geoid() %in% s$GEOID)) {
          selected_geoid(s$GEOID[which.max(s$total_population)])
        }
      }
    }, ignoreInit = TRUE)
    
    sel <- reactive(cr[cr$GEOID == selected_geoid(), ][1, ])
    
    output$county_title <- renderUI({
      s <- sel()
      span(paste0(s$county, ", ", s$state, ": why the model predicts what it does"))
    })
    
    output$county_summary <- renderUI({
      s <- sel()
      S <- unlist(s[paste0("shap_", ml$features)])
      names(S) <- ml$features
      top <- names(sort(abs(S), decreasing = TRUE))[1:2]
      phrase <- function(v) sprintf("%s (%s) %s it by %s pts",
                                    ml_lower(ML_VAR_LABELS[[v]]), ml_var_value(v, s[[v]]),
                                    if (S[[v]] >= 0) "raises" else "lowers", ml_fmt(abs(S[[v]]), 2))
      div(
        div(class = "ml-legend",
            span(class = "ml-legend-item",
                 span(class = "ml-swatch",
                      style = paste0("background:", ml$colors[[as.character(s$cluster)]])),
                 as.character(s$cluster))),
        p(sprintf(paste("The model starts from its average prediction of %s%%. For %s it predicts",
                        "%s%% (observed: %s%%). The biggest factors: %s, and %s."),
                  ml_fmt(s$shap_baseline), s$county, ml_fmt(s$asthma_pred_cv),
                  ml_fmt(s$asthma_prev), phrase(top[1]), phrase(top[2]))),
        p(class = "ml-muted", style = "margin-bottom:0",
          "Each bar is one factor's contribution, in percentage points, relative to",
          "the average prediction. The bars add up to this county's prediction minus that average.",
          "Click any county on the map to update.")
      )
    })
    
    output$county_shap <- plotly::renderPlotly({
      s <- sel()
      S <- unlist(s[paste0("shap_", ml$features)])
      d <- data.frame(var = ml$features, shap = S,
                      label = paste0(ML_VAR_LABELS[ml$features], ": ",
                                     vapply(ml$features, function(v) ml_var_value(v, s[[v]]), "")))
      d <- d[order(abs(d$shap)), ]
      d$label <- factor(d$label, levels = d$label)
      lim <- max(abs(d$shap)) * 1.25
      plotly::plot_ly(
        d, x = ~shap, y = ~label, type = "bar", orientation = "h",
        marker = list(color = ifelse(d$shap >= 0, ML_DIV_POS, ML_DIV_NEG)),
        text = ~sprintf("%+.2f", shap), textposition = "outside",
        textfont = list(color = "#2E3B2F", size = 12), cliponaxis = FALSE,
        hovertemplate = "%{y}<br>%{x:+.3f} pts<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Contribution to predicted asthma (percentage points)",
                       range = c(-lim, lim), zeroline = TRUE, zerolinecolor = "#8C8C84",
                       gridcolor = "#ECE8DC"),
          yaxis = list(title = ""), bargap = 0.35,
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          margin = list(l = 10, r = 20, t = 5, b = 40)) |>
        plotly::config(displayModeBar = FALSE)
    })
    
    # ---- Profile card --------------------------------------------------------
    output$profile_card <- renderUI({
      pr <- as.character(sel()$cluster)
      sub <- cr[cr$cluster == pr, ]
      row <- function(label, var) {
        div(class = "ml-stat-row",
            span(label),
            span(strong(ml_var_value(var, mean(sub[[var]]))),
                 span(class = "ml-muted", paste0(" vs ", ml_var_value(var, mean(cr[[var]]))))))
      }
      sh <- share[share$cluster == pr, ]
      abs_tab <- as.data.frame(res$shap_abs_by_cluster)
      a <- unlist(abs_tab[abs_tab$cluster == pr, ml$features])
      top <- ML_VAR_LABELS[names(sort(a, decreasing = TRUE))[1:3]]
      pmr <- pm[pm$cluster == pr, ]
      tagList(
        div(class = "ml-legend",
            span(class = "ml-legend-item",
                 span(class = "ml-swatch", style = paste0("background:", ml$colors[[pr]])),
                 strong(pr))),
        p(ML_PROFILE_BLURBS[pr] %||% "",
          sprintf("%s counties.", format(nrow(sub), big.mark = ","))),
        p(class = "ml-muted", style = "margin-bottom:0.2rem",
          "Profile average vs all counties:"),
        row("Poverty rate", "poverty_rate"),
        row("Uninsured rate", "uninsured_rate"),
        row("Median household income", "median_income"),
        row("Bachelor's degree or higher", "pct_bachelors_plus"),
        row("Aged 65 and older", "pct_65plus"),
        row("PM2.5", "pm25_mean"),
        row("Asthma prevalence", "asthma_prev"),
        p(style = "margin-top:0.6rem; margin-bottom:0.3rem",
          sprintf(paste("Top drivers of predicted asthma here: %s. Socioeconomic factors make up",
                        "%.0f%% of the model's explanation and air quality %.0f%%."),
                  paste(ml_lower(top), collapse = ", "),
                  sh$share_socioeconomic * 100, sh$share_air_quality * 100)),
        p(class = "ml-muted", style = "margin-bottom:0",
          sprintf("PM2.5\u2013asthma association within states: %s pts per \u00b5g/m\u00b3 (95%% CI %s to %s).",
                  ml_fmt(pmr$pm25_coef, 3), ml_fmt(pmr$ci_low, 3), ml_fmt(pmr$ci_high, 3)))
      )
    })
    
    # ---- Compare profiles ----------------------------------------------------
    output$profile_table <- renderTable({
      out <- data.frame(
        Profile = prof$cluster,
        Counties = format(prof$n_counties, big.mark = ","),
        `Poverty (%)` = ml_fmt(prof$poverty_rate),
        `Uninsured (%)` = ml_fmt(prof$uninsured_rate),
        `Median income` = paste0("$", ml_fmt(prof$median_income, 0)),
        `Bachelor's+ (%)` = ml_fmt(prof$pct_bachelors_plus),
        `Age 65+ (%)` = ml_fmt(prof$pct_65plus),
        `Median population` = format(round(prof$median_population), big.mark = ","),
        PM25 = ml_fmt(prof$pm25_mean),
        `Ozone (ppb)` = ml_fmt(prof$o3_mean),
        `Asthma (%)` = ml_fmt(prof$asthma_prev),
        check.names = FALSE)
      names(out)[names(out) == "PM25"] <- "PM2.5 (\u00b5g/m\u00b3)"
      out
    }, striped = TRUE, spacing = "s", align = "l")
    
    output$shap_heatmap <- plotly::renderPlotly({
      m <- as.data.frame(res$shap_mean_by_cluster)
      vars <- c(ml$features, paste0("block_", names(res$blocks)))
      z <- t(as.matrix(m[, vars])); colnames(z) <- as.character(m$cluster)
      # Largest drivers on top, group totals at the bottom
      ord <- c(ml$features[order(-rowMeans(abs(z[ml$features, ])))],
               paste0("block_", names(res$blocks)))
      z <- z[ord, ]
      ylab <- ML_VAR_LABELS[ord]
      lim <- max(abs(z))
      plotly::plot_ly(
        x = colnames(z), y = factor(ylab, levels = ylab), z = z, type = "heatmap",
        zmin = -lim, zmax = lim,
        colorscale = list(c(0, ML_DIV_NEG), c(0.5, ML_DIV_MID), c(1, ML_DIV_POS)),
        xgap = 2, ygap = 2,
        text = matrix(sprintf("%+.2f", z), nrow(z)), texttemplate = "%{text}",
        textfont = list(color = "#1E261F", size = 12),
        hovertemplate = "%{x}<br>%{y}: %{z:+.3f} pts<extra></extra>",
        colorbar = list(title = list(text = "pts"), thickness = 12, len = 0.7)) |>
        plotly::layout(
          xaxis = list(title = "", side = "top", tickfont = list(size = 12)),
          yaxis = list(title = "", autorange = "reversed"),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          margin = list(l = 10, r = 10, t = 40, b = 10)) |>
        plotly::config(displayModeBar = FALSE)
    })
    
    output$pm25_plot <- plotly::renderPlotly({
      d <- pm
      d$cluster <- factor(d$cluster, levels = rev(ml$profiles))
      plotly::plot_ly(d, y = ~cluster) |>
        plotly::add_segments(x = ~ci_low, xend = ~ci_high, yend = ~cluster,
                             line = list(color = "#8C8C84", width = 2),
                             hoverinfo = "none") |>
        plotly::add_markers(x = ~pm25_coef,
                            marker = list(size = 11, color = unname(ml$colors[as.character(d$cluster)]),
                                          line = list(color = "#F7F4EC", width = 2)),
                            hovertemplate = paste0("%{y}<br>%{x:+.3f} pts per \u00b5g/m\u00b3",
                                                   "<extra></extra>")) |>
        plotly::layout(
          showlegend = FALSE,
          xaxis = list(title = "Asthma points per 1 \u00b5g/m\u00b3 PM2.5", zeroline = TRUE,
                       zerolinecolor = "#2E3B2F", gridcolor = "#ECE8DC"),
          yaxis = list(title = ""),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          margin = list(l = 10, r = 10, t = 5, b = 40)) |>
        plotly::config(displayModeBar = FALSE)
    })
    
    output$share_table <- renderUI({
      tagList(
        p(class = "ml-muted", style = "margin-top:0.8rem; margin-bottom:0.2rem",
          "Share of the model's explanation (mean |SHAP|) by factor group:"),
        ml_html_table(data.frame(
          Profile = share$cluster,
          Socioeconomic = sprintf("%.0f%%", share$share_socioeconomic * 100),
          Demographic = sprintf("%.0f%%", share$share_demographic * 100),
          `Air quality` = sprintf("%.0f%%", share$share_air_quality * 100),
          check.names = FALSE))
      )
    })
    
    # ---- Methods ------------------------------------------------------------
    
    output$methods <- renderUI({
      ks <- as.data.frame(res$k_selection)
      ari <- res$bootstrap_ari
      st <- res$settings
      created_text <- if (inherits(res$created, c("Date", "POSIXt"))) {
        format(res$created, "%b %d, %Y")
      } else if (!is.null(res$created)) {
        as.character(res$created)
      } else {
        "on an unknown date"
      }
      imp <- as.data.frame(res$importance_by_cluster, check.names = FALSE)
      tops <- vapply(seq_len(nrow(imp)), function(i)
        names(which.max(unlist(imp[i, ml$features]))), "")
      imp_sentence <- if (length(unique(tops)) == 1) {
        sprintf(" %s ranks first overall and in every profile.", ML_VAR_LABELS[[tops[1]]])
      } else {
        paste0(" Most important variable: ", paste0(imp$cluster, ": ",
                                                    ml_lower(ML_VAR_LABELS[tops]), collapse = "; "), ".")
      }
      acc_tab <- data.frame(
        Model = rownames(acc),
        R2 = ml_fmt(acc[, "R2"], 2),
        `RMSE (pts)` = ml_fmt(acc[, "RMSE"], 2),
        `MAE (pts)` = ml_fmt(acc[, "MAE"], 2), check.names = FALSE)
      names(acc_tab)[names(acc_tab) == "R2"] <- "R\u00b2"
      ks_tab <- data.frame(k = ks$k, Silhouette = ml_fmt(ks$silhouette, 3),
                           `Within-cluster SS` = ml_fmt(ks$within_ss, 0), check.names = FALSE)
      
      div(class = "ml-methods",
          accordion(
            open = c("Data", "Takeaways in brief"),
            accordion_panel(
              "Takeaways in brief",
              tags$ol(
                tags$li("Counties fall into four community profiles defined by social determinants of health."),
                tags$li(paste0("A random forest can partly predict county asthma prevalence in states it never saw (R\u00b2 ",
                               ml_fmt(acc["Random forest", "R2"], 2), ", vs 0 for predicting the national average).")),
                tags$li("In every profile, socioeconomic factors, led by poverty and income, account for most of",
                        " what drives predictions. PM2.5 and ozone account for a small share."),
                tags$li(paste0("The PM2.5\u2013asthma association is clearly positive only in ",
                               if (nrow(pos)) paste0("\u201c", paste(pos$cluster, collapse = ", "), "\u201d") else "no profile",
                               ", which suggests that vulnerability to air pollution differs by community type.")))
            ),
            accordion_panel(
              "Data",
              p(sprintf(paste("One row per county: %s counties in %s states. Values are averaged over %s\u2013%s",
                              "to line up with the 2020\u20132024 American Community Survey."),
                        format(res$n_counties %||% nrow(cr), big.mark = ","),
                        res$n_states %||% length(ml$states),
                        min(st$years), max(st$years))),
              tags$ul(
                tags$li(strong("Air quality:"), " annual mean PM2.5 (\u00b5g/m\u00b3) and ozone (ppb) by county,",
                        " CDC Environmental Public Health Tracking Network."),
                tags$li(strong("Asthma:"), " county asthma prevalence among adults (%), CDC Tracking Network."),
                tags$li(strong("Social determinants:"), " median age, % under 18, % 65+, median household income,",
                        " poverty rate, uninsured rate, % with a bachelor's degree or higher and population",
                        " (log), from the ACS 5-year estimates, 2020\u20132024."),
                tags$li("Air and census data are joined by FIPS code; asthma by state and county name.",
                        " Connecticut is excluded because the census file uses its new planning regions."))
            ),
            accordion_panel(
              "Step 1: Community profiles (k-means clustering)",
              p("Counties were clustered on the eight social determinants only, each standardized",
                " (mean 0, SD 1) so no variable dominates because of its units. Air quality and asthma",
                " were left out on purpose, so we can then compare exposure and outcomes across profiles.",
                sprintf(" We used k = %s (k-means, 50 random starts).", st$k)),
              p("Choice of k. Silhouette (higher = better-separated groups) is similar from k = 2 to 6.",
                " We chose 4 because the groups are distinct and interpretable. The modest silhouette means",
                " the profiles are convenient groupings along a continuum, not sharply separate types."),
              ml_html_table(ks_tab),
              p(sprintf(paste("Stability: refitting on %d bootstrap resamples reproduced the same grouping",
                              "closely (median adjusted Rand index %s, 10th\u201390th percentile %s\u2013%s;",
                              "1 = identical)."),
                        length(ari), ml_fmt(stats::median(ari), 2),
                        ml_fmt(stats::quantile(ari, 0.1), 2), ml_fmt(stats::quantile(ari, 0.9), 2)))
            ),
            accordion_panel(
              "Step 2: Predicting asthma (random forest)",
              p(sprintf(paste("A random forest (%s trees, ranger) predicts county asthma prevalence from",
                              "the eight social determinants plus PM2.5 and ozone."), st$n_trees)),
              p(strong("Leave-states-out cross-validation."),
                sprintf(paste(" States were split into %s groups; each group was predicted by a model",
                              "trained on the other states. Neighboring counties share air, data sources",
                              "and policy, so testing on random counties would overstate accuracy."),
                        st$n_folds),
                " All accuracy, importance and SHAP results below use these held-out predictions."),
              ml_html_table(acc_tab)
            ),
            accordion_panel(
              "Step 3: Feature importance",
              p("Permutation importance: for the held-out counties, each variable is shuffled and the",
                " increase in prediction error is recorded. A large increase means the model relies on",
                " that variable. Increases were kept per county, so they can be averaged within each profile.",
                imp_sentence)
            ),
            accordion_panel(
              "Step 4: SHAP values",
              p("SHAP values split each county's prediction into contributions from each variable,",
                " measured from the average prediction. They are in percentage points of asthma",
                " prevalence and add up exactly to the county's predicted minus average value.",
                " A positive value means the variable pushes that county's predicted asthma up."),
              p(sprintf(paste("We computed interventional SHAP values by permutation sampling",
                              "(%s feature orderings per county, in antithetic pairs) with the",
                              "held-out models. Averages by profile give the direction (mean SHAP)",
                              "and size (mean |SHAP|) of each variable's influence."), st$n_shap_perm)),
              p("Income, poverty, insurance and education are strongly correlated, so how credit is",
                " split among them is somewhat arbitrary. Read the socioeconomic total, not the split.")
            ),
            accordion_panel(
              "Step 5: Does the PM2.5 association differ by profile?",
              p("A linear model of asthma on PM2.5, ozone and profile, with state fixed effects",
                " (comparing counties within the same state), tested whether the PM2.5 slope differs",
                " across profiles.",
                sprintf(" Profiles with a clearly positive slope (95%% CI above zero): %s.",
                        if (nrow(pos)) paste(pos$cluster, collapse = ", ") else "none"),
                " See Compare profiles. This is a supplementary association analysis, not part of the",
                " machine learning model.")
            ),
            accordion_panel(
              "Limitations",
              tags$ul(
                tags$li(strong("Association, not causation."), " County-level, cross-sectional data cannot",
                        " separate pollution's effect from everything else that varies by place."),
                tags$li(strong("Ecological fallacy."), " Results describe counties, not individuals."),
                tags$li(strong("Modeled asthma estimates."), " County asthma prevalence is a CDC model-based",
                        " estimate that may itself use demographic and poverty inputs. That can inflate",
                        " the apparent importance of poverty."),
                tags$li(strong("Annual averages."), " Asthma flare-ups respond to short-term pollution",
                        " spikes, which annual means smooth over."),
                tags$li(strong("Missing variables."), " Race and ethnicity, urbanicity, housing quality,",
                        " smoking and healthcare access are not included."),
                tags$li(strong("Time mismatch."), " ACS 2020\u20132024 is paired with air and asthma",
                        " averages for 2020\u20132022."))
            ),
            accordion_panel(
              "Reproducing these results",
              p("All numbers come from ", code("sdoh_cluster_asthma_model.R"), " in the repo root,",
                " which writes ", code("ml_output/ml_results.rds"), ". This tab only reads that file.",
                " Results file created ", created_text, ".")
            )
          )
      )
    })
  })
}