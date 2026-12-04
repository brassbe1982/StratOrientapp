## Configurations tab: cell audit, by group, and trends

mod_cells_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,
      selectInput(ns("by"), "Split by", none_choice()),
      numericInput(ns("small"), "Small-cell threshold (firms)", 100, min = 10, step = 10),
      selectInput(ns("trend_by"), "Trends over", none_choice()),
      helpText("Shares use the survey weights. Small cells give imprecise effects.")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("Cells", plotOutput(ns("plot"), height = "420px"), DT::DTOutput(ns("table"))),
      bslib::nav_panel("Trends", DT::DTOutput(ns("trends")))
    )
  )
}

mod_cells_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    observe({
      d <- state$built
      cols <- if (is.null(d)) character(0) else app_factor_columns(d, c(state$roles$id, state$spec$name), max_levels = 60L)
      updateSelectInput(session, "by", choices = none_choice(cols))
      updateSelectInput(session, "trend_by", choices = none_choice(cols),
                        selected = if (!is.null(state$roles$year) && state$roles$year %in% cols) state$roles$year else "")
    })
    cells <- reactive({
      need_step(!is.null(state$built), "Build an index first (Index tab).")
      ww <- app_with_weights(state$built, state$roles$weights)
      StratOrient::so_cells(ww$data, state$spec, by = nz(input$by), weights = ww$weights,
                            small = as.integer(input$small %||% 100L))
    })
    output$plot <- renderPlot(app_plot_cells(cells()))
    output$table <- DT::renderDT(app_dt(cells()))
    output$trends <- DT::renderDT({
      need_step(!is.null(state$built), "Build an index first (Index tab).")
      need_step(!is.null(nz(input$trend_by)), "Choose a variable to show trends over (e.g. year).")
      ww <- app_with_weights(state$built, state$roles$weights)
      app_dt(StratOrient::so_trends(ww$data, state$spec, by = input$trend_by, weights = ww$weights))
    })
  })
}
