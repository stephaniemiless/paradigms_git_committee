# =============================================================================
# Static left-hand sidebar
# -----------------------------------------------------------------------------
# This panel stays the same on every tab. Fill in the text below.
# =============================================================================

app_sidebar <- function() {
  sidebar(
    width = 320,
    open = "always",              # cannot be collapsed; always visible
    bg = "#DFE6D3",

    # ---- Title -------------------------------------------------------------
    h3("Exploring US Air Quality and Asthma Prevalence"),   # TODO: final app title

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
    p("Our dashboard seeks to explore the following research question: ", strong("is there an association between air quality and asthma flare-ups in the United States at the State level?")),

    hr(),

    # ---- How to use --------------------------------------------------------
    h5("How to use this app"),
    tags$ol(
      tags$li("Pick a page from the provided tabs at the top."),
      tags$li("Scroll within a selected page to access all information"),
      tags$li("Consult the 'About' tab to access relevant definitions")
    )
  )
}
