## Effects tab: DR / DML / joint AIPW with survey-clustered SEs, contrasts, overlap

default_controls <- function(cols, spec = NULL) {
  pref <- intersect(c(spec$settings$controls, "firm_age", "log_emp", "x1", "x2", "x3"), cols)
  if (length(pref)) pref else character(0)
}

mod_causal_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      radioButtons(ns("method"), "Estimator",
                   c("Doubly robust (pairwise)" = "dr", "Double machine learning (pairwise)" = "dml",
                     "Joint multi-valued AIPW (one population)" = "joint")),
      conditionalPanel("input.method != 'joint'", ns = ns,
                       radioButtons(ns("panel"), "Panel", c("Primary" = "primary", "Interaction" = "interaction"),
                                    inline = TRUE)),
      selectizeInput(ns("outcomes"), "Outcomes", NULL, multiple = TRUE),
      selectizeInput(ns("controls"), "Controls", NULL, multiple = TRUE),
      selectInput(ns("sector"), "Sector dummies (top 20)", none_choice()),
      selectInput(ns("country"), "Economy dummies (top 15)", none_choice()),
      selectInput(ns("learner"), "Nuisance learner",
                  c("Linear (fast)" = "lm", "Random forest, depth 4" = "forest", "Deep random forest" = "deep",
                    "Stack: linear + deep forest" = "stack")),
      bslib::layout_columns(numericInput(ns("folds"), "Folds", 3, min = 2, max = 10),
                            numericInput(ns("trim"), "Trim", 0, min = 0, max = 0.2, step = 0.01),
                            numericInput(ns("seed"), "Seed", 42, min = 1)),
      selectInput(ns("cluster"), "Cluster standard errors by", none_choice()),
      textInput(ns("label"), "Label for this fit", ""),
      bslib::input_task_button(ns("run"), "Estimate effects"),
      helpText("Forests on large samples can take minutes to hours; the app stays usable meanwhile.",
               "Survey-clustered SEs (SE_cluster) are recommended for WBES data.")
    ),
    bslib::card(bslib::card_header(textOutput(ns("status"), inline = TRUE)),
                bslib::navset_underline(
                  bslib::nav_panel("Effects", DT::DTOutput(ns("results"))),
                  bslib::nav_panel("Complementarity", DT::DTOutput(ns("contrasts"))),
                  bslib::nav_panel("Overlap", actionButton(ns("overlap_go"), "Check propensity overlap"),
                                   DT::DTOutput(ns("overlap")))))
  )
}

mod_causal_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    result <- reactiveVal(NULL); busy <- reactiveVal(FALSE)
    run <- app_runner(app_run_effects, result, busy)
    observe({
      d <- state$built
      ex <- c(state$roles$id, state$roles$weights, state$spec$name)
      num <- if (is.null(d)) character(0) else app_numeric_columns(d, c(ex, state$roles$year))
      fac <- if (is.null(d)) character(0) else app_factor_columns(d, ex)
      updateSelectizeInput(session, "outcomes", choices = num, selected = default_outcomes(num))
      updateSelectizeInput(session, "controls", choices = num, selected = default_controls(num, state$spec))
      updateSelectInput(session, "sector", choices = none_choice(fac),
                        selected = intersect(c("sector", "sector_MS"), fac)[1] %||% "")
      updateSelectInput(session, "country", choices = none_choice(fac),
                        selected = intersect(c("iso3", "country"), fac)[1] %||% "")
      updateSelectInput(session, "cluster", choices = none_choice(names(d) %||% character(0)),
                        selected = state$roles$cluster %||% "")
    })
    observeEvent(input$run, {
      if (is.null(state$built)) { showNotification("Build an index first.", type = "warning"); return() }
      if (!length(input$outcomes) || !length(input$controls)) {
        showNotification("Choose outcomes and controls.", type = "warning"); return()
      }
      if (input$method != "joint" && input$panel == "interaction" && is.null(state$design$interaction)) {
        showNotification("The design has no interaction panel.", type = "warning"); return()
      }
      lab <- nz(trimws(input$label)) %||%
        paste(toupper(input$method), if (input$method != "joint") input$panel, input$learner,
              if (!is.null(nz(input$cluster))) paste0("cl:", input$cluster), format(Sys.time(), "%H:%M:%S"))
      run(list(data = state$built, spec = state$spec, outcomes = input$outcomes, method = input$method,
               panel = input$panel %||% "primary", controls = input$controls, sector = nz(input$sector),
               country = nz(input$country), learner = input$learner, folds = input$folds,
               trim = input$trim, cluster = nz(input$cluster), id = state$roles$id %||% "firm_id",
               weights = state$roles$weights, seed = input$seed, label = lab))
    })
    observeEvent(result(), {
      r <- result()
      if (inherits(r, "error") || inherits(r, "condition")) {
        showNotification(paste("Estimation failed:", err_text(r)), type = "error", duration = 15)
      } else if (inherits(r, "so_ate")) {
        fits <- state$fits; fits[[r$label]] <- r; state$fits <- fits
        showNotification(sprintf("Fit '%s' added to the Results tab.", r$label), type = "message")
      }
    })
    fit <- reactive({ r <- result(); if (inherits(r, "so_ate")) r else NULL })
    output$status <- renderText({
      if (busy()) "Estimating..." else if (is.null(fit())) "No fit yet" else
        sprintf("%s (%s, baseline %s)", fit()$label, fit()$method, fit()$baseline)
    })
    output$results <- DT::renderDT({ need_step(!is.null(fit()), "Estimate effects."); app_dt(fit()$results) })
    output$contrasts <- DT::renderDT({
      need_step(!is.null(fit()), "Estimate effects.")
      ct <- app_contrasts(fit())
      need_step(!is.null(ct), "No superadditivity contrast matches this fit's arms and baseline.")
      app_dt(ct)
    })
    ov <- eventReactive(input$overlap_go, {
      need_step(!is.null(state$built), "Build an index first.")
      need_step(length(input$controls) > 0, "Choose controls.")
      ww <- app_with_weights(state$built, state$roles$weights)
      fac <- c(sector = nz(input$sector), country = nz(input$country))
      StratOrient::so_overlap(ww$data, state$spec, controls = input$controls,
                              factors = if (length(fac)) fac else NULL, top = c(20L, 15L), weights = ww$weights)
    })
    output$overlap <- DT::renderDT(app_dt(ov()))
  })
}
