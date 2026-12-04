## About tab

mod_about_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(7, 5),
    bslib::card(
      bslib::card_header("StratOrient platform"),
      p("Configurational analysis of firm strategic orientation and its implications for firm performance,",
        "with World Bank Enterprise Surveys data. Build an orientation index from binary survey items,",
        "audit its configurations, rank them by dominance, estimate their effects with cross-fitted",
        "doubly robust, double machine learning and joint multi-valued estimators (with survey-clustered",
        "standard errors), test complementarity, map results and fit copula models of performance."),
      h5("Author and maintainer"),
      p("Ibrahim Niankara (", a("Ibrahim.niankara@aau.ac.ae", href = "mailto:Ibrahim.niankara@aau.ac.ae"), ")"),
      h5("Funder"),
      p("BRASS Digital Lab, LLC registered in Burkina Faso (RCCM BF-OUA-01-2026-B13-02466),",
        a("brassbe1982-bdlweb.share.connect.posit.cloud", href = "https://brassbe1982-bdlweb.share.connect.posit.cloud/",
          target = "_blank"), "."),
      p("Part of the Strategic Orientation Economics research programme. Supports the doctoral course",
        em("Advanced Economics of Strategy"), "(0501750, QFEmirates Level 8), College of Business, Al Ain University,",
        "and", a("Advanced Economics of Strategy - Analytics Platform v 4.0",
                 href = "https://brassbe1982-econstrategydba.share.connect.posit.cloud/", target = "_blank"), "."),
      h5("Please cite"),
      tags$ul(lapply(app_citations(), tags$li)),
      h5("Source code"),
      tags$ul(tags$li(a("github.com/brassbe1982/StratOrient", href = "https://github.com/brassbe1982/StratOrient", target = "_blank")),
              tags$li(a("github.com/brassbe1982/StratOrientapp", href = "https://github.com/brassbe1982/StratOrientapp", target = "_blank")),
              tags$li(a("github.com/brassbe1982/TriCopula", href = "https://github.com/brassbe1982/TriCopula", target = "_blank")))
    ),
    bslib::card(
      bslib::card_header("Data, maps and licence"),
      p("World Bank Enterprise Surveys microdata are licensed by the World Bank and are not included.",
        "Load your own copy; uploaded files stay in this R session's memory. The built-in example data are simulated."),
      p("Maps use Natural Earth boundaries (public domain, naturalearthdata.com) with no third-party map tiles.",
        "Boundaries do not imply any judgement on the legal status of territories."),
      p("Licence: MIT. Copyright 2026 Ibrahim Niankara."),
      h5("Versions"), tableOutput(ns("versions"))
    )
  )
}

mod_about_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$versions <- renderTable(app_versions())
  })
}
