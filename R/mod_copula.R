## Copula tab: trivariate copula model of performance with 'TriCopula'

mod_copula_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 330,
      selectizeInput(ns("outcomes"), "Three outcomes", NULL, multiple = TRUE, options = list(maxItems = 3)),
      selectizeInput(ns("controls"), "Controls", NULL, multiple = TRUE),
      selectizeInput(ns("arms"), "Configurations against the baseline", NULL, multiple = TRUE),
      selectInput(ns("margins"), "Margins", c("gaussian", "lognormal", "gamma")),
      selectInput(ns("copula"), "Copula", c("gaussian", "student", "pcc")),
      radioButtons(ns("dependence"), "Dependence", c("Constant" = "constant",
                                                     "Varies with the configuration" = "configuration")),
      bslib::input_task_button(ns("run"), "Fit copula model"),
      helpText("Joint maximum-likelihood trivariate copula regression with the TriCopula package",
               "(Niankara 2024). Effects on each outcome plus the dependence between outcomes.")
    ),
    bslib::card(bslib::card_header(textOutput(ns("status"), inline = TRUE)),
                uiOutput(ns("missing")),
                bslib::navset_underline(
                  bslib::nav_panel("Effects", DT::DTOutput(ns("effects"))),
                  bslib::nav_panel("Dependence", DT::DTOutput(ns("dep_table"))),
                  bslib::nav_panel("Summary", verbatimTextOutput(ns("print")))))
  )
}

mod_copula_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    result <- reactiveVal(NULL); busy <- reactiveVal(FALSE)
    run <- app_runner(app_run_copula, result, busy)
    output$missing <- renderUI({
      if (!requireNamespace("TriCopula", quietly = TRUE))
        div(class = "alert alert-warning",
            "This tab needs the TriCopula package: remotes::install_github('brassbe1982/TriCopula').")
    })
    observe({
      d <- state$built
      num <- if (is.null(d)) character(0) else app_numeric_columns(d, c(unlist(state$roles), state$spec$name))
      pref <- intersect(c("lnSales_usd", "sales_growth", "emp_growth", "lnLabProd_usd"), num)
      updateSelectizeInput(session, "outcomes", choices = num, selected = utils::head(pref, 3L))
      updateSelectizeInput(session, "controls", choices = num, selected = default_controls(num, state$spec))
      arms <- setdiff(state$spec$configurations %||% character(0), state$spec$configurations[1])
      updateSelectizeInput(session, "arms", choices = arms, selected = utils::tail(arms, 1L))
    }) |> bindEvent(state$built, ignoreNULL = FALSE)
    observeEvent(input$run, {
      if (is.null(state$built)) { showNotification("Build an index first.", type = "warning"); return() }
      if (length(input$outcomes) != 3L) { showNotification("Choose exactly three outcomes.", type = "warning"); return() }
      run(list(data = state$built, spec = state$spec, outcomes = input$outcomes, controls = input$controls,
               arms = input$arms, margins = input$margins, copula = input$copula, dependence = input$dependence,
               weights = state$roles$weights))
    })
    observeEvent(result(), {
      r <- result()
      if (inherits(r, "condition")) showNotification(paste("Copula fit failed:", err_text(r)), type = "error", duration = 15)
    })
    cp <- reactive({ r <- result(); if (inherits(r, "so_copula")) r else NULL })
    output$status <- renderText(if (busy()) "Fitting..." else if (is.null(cp())) "No copula fit yet" else
      sprintf("%s copula, n = %d, effects vs %s", input$copula, cp()$n, cp()$baseline))
    output$effects <- DT::renderDT({ need_step(!is.null(cp()), "Fit the copula model."); app_dt(cp()$effects) })
    output$dep_table <- DT::renderDT({
      need_step(!is.null(cp()), "Fit the copula model.")
      app_dt(cbind(parameter = rownames(cp()$dependence), cp()$dependence))
    })
    output$print <- renderPrint({ need_step(!is.null(cp()), "Fit the copula model."); print(cp()) })
  })
}
