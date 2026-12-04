## Dominance tab: weighted means, dominance matrices, Pareto frontier, composite score

default_outcomes <- function(cols) {
  pref <- intersect(c("lnSales_usd", "lnLabProd_usd", "sales_growth", "emp_growth", "y"), cols)
  if (length(pref)) pref else utils::head(cols, 2L)
}

mod_dominance_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      selectizeInput(ns("outcomes"), "Performance outcomes", NULL, multiple = TRUE),
      actionButton(ns("go"), "Compute", class = "btn-primary"),
      selectInput(ns("heat"), "Dominance matrix of", NULL),
      helpText("A configuration dominates another on an outcome when its weighted mean is higher.",
               "These are descriptive comparisons; see the Effects tab for adjusted effects.")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("Weighted means", DT::DTOutput(ns("means"))),
      bslib::nav_panel("Dominance", plotOutput(ns("heatmap"), height = "460px")),
      bslib::nav_panel("Frontier and score", verbatimTextOutput(ns("frontier")))
    )
  )
}

mod_dominance_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    res <- reactiveVal(NULL)
    observe({
      d <- state$built
      cols <- if (is.null(d)) character(0) else app_numeric_columns(d, unlist(state$roles))
      updateSelectizeInput(session, "outcomes", choices = cols, selected = default_outcomes(cols))
      res(NULL)
    })
    observeEvent(input$go, {
      out <- tryCatch({
        validate(need(!is.null(state$built), "Build an index first."), need(length(input$outcomes) >= 1L, "Choose outcomes."))
        ww <- app_with_weights(state$built, state$roles$weights)
        wm <- StratOrient::so_wmeans(ww$data, state$spec, input$outcomes, weights = ww$weights)
        dom <- StratOrient::so_dominance(wm)
        list(wm = wm, dom = dom, pareto = StratOrient::so_pareto(wm), mds = StratOrient::so_mds(dom))
      }, error = function(e) e)
      if (inherits(out, "error")) {
        showNotification(paste("Dominance analysis failed:", err_text(out)), type = "error", duration = 10)
        return()
      }
      res(out)
      updateSelectInput(session, "heat", choices = names(out$dom))
    })
    output$means <- DT::renderDT({ need_step(!is.null(res()), "Choose outcomes and press Compute."); app_dt(res()$wm) })
    output$heatmap <- renderPlot({
      need_step(!is.null(res()), "Choose outcomes and press Compute.")
      req(input$heat %in% names(res()$dom))
      app_plot_dominance(res()$dom, input$heat)
    })
    output$frontier <- renderPrint({
      need_step(!is.null(res()), "Choose outcomes and press Compute.")
      cat("Pareto frontier (not dominated on every outcome):", paste(res()$pareto$frontier, collapse = ", "), "\n\n")
      cat("Multidimensional dominance score (share of pairwise wins over all outcomes):\n")
      print(round(res()$mds, 3))
    })
  })
}
