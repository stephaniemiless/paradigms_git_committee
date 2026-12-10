# =============================================================================
# Static left-hand sidebar
# -----------------------------------------------------------------------------
# This panel stays the same on every tab. Fill in the text below.
# =============================================================================

app_sidebar <- function() {
  sidebar(
    width = 320,
    open = "always",              # cannot be collapsed; always visible

    # ---- Title -------------------------------------------------------------
    h3("Air Quality & Asthma Explorer"),   # TODO: final app title

    # ---- Authors -----------------------------------------------------------
    h5("Authors"),
    tags$ul(
      tags$li("Eva Breiland"),
      tags$li("Allison Chen"),
      tags$li("Fabiana Lopez Muniz"),
      tags$li("Ania Martynuk"),
      tags$li("Steph Miles")
    ),
    p(class = "text-muted small",
      "Statistical Programming Paradigms and Workflows (BSPH 140.777)"),

    hr(),

    # ---- General information -----------------------------------------------
    h5("About"),
    p("[General information about the project goes here: research question,",
      "data sources (CDC Environmental Public Health Tracking, CDC daily",
      "county-level PM2.5 and ozone), years covered, etc.]"),

    hr(),

    # ---- How to use --------------------------------------------------------
    h5("How to use this app"),
    p("[Instructions go here, e.g.:]"),
    tags$ol(
      tags$li("Pick a page from the tabs at the top."),
      tags$li("[Step 2]"),
      tags$li("[Step 3]")
    )
  )
}
