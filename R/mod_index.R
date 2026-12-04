## Index tab: catalogue, custom or simulated index; build configurations and design

mod_index_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      radioButtons(ns("type"), "Index", c("Catalogue (Standardized Dataset)" = "catalogue",
                                          "My own components" = "custom",
                                          "Simulated data's index" = "sim")),
      conditionalPanel("input.type == 'catalogue'", ns = ns,
                       selectInput(ns("catalogue"), "Catalogue index", app_index_choices())),
      conditionalPanel("input.type == 'custom'", ns = ns,
                       textInput(ns("name"), "Index name", "MYINDEX"),
                       selectizeInput(ns("components"), "Binary components (in bit order, 2 to 5)", NULL,
                                      multiple = TRUE, options = list(maxItems = 5)),
                       textInput(ns("labels"), "Short labels, comma-separated (optional)", "")),
      actionButton(ns("build"), "Build configurations", class = "btn-primary"),
      helpText("Firms with a missing or not-asked component are left out.",
               "The causal design (baseline and arms) is chosen from the cell sizes.")
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(bslib::card_header("Specification"), verbatimTextOutput(ns("spec"))),
      bslib::card(bslib::card_header("Causal design"), verbatimTextOutput(ns("design")),
                  textOutput(ns("dropped")))
    )
  )
}

mod_index_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    observe({
      d <- state$data
      ex <- unlist(state$roles)
      updateSelectizeInput(session, "components", choices = if (is.null(d)) character(0) else app_binary_columns(d, ex))
    })
    observeEvent(input$build, {
      res <- tryCatch({
        validate(need(!is.null(state$data), "Load a data set first."))
        spec <- switch(input$type,
          catalogue = StratOrient::so_catalogue_index(input$catalogue),
          custom = app_custom_index(input$name, input$components,
                                    trimws(strsplit(input$labels, ",")[[1]])),
          sim = { validate(need(!is.null(state$sim_spec), "Load the simulated configurations first.")); state$sim_spec })
        app_build_index(state$data, spec, weights = state$roles$weights)
      }, error = function(e) e)
      if (inherits(res, "error")) {
        showNotification(paste("Could not build the index:", err_text(res)), type = "error", duration = 10)
        return()
      }
      state$spec <- res$spec; state$built <- res$data; state$cells <- res$cells; state$design <- res$design
      showNotification(sprintf("%s built: %d firms in %d configurations.", res$spec$name, nrow(res$data),
                               sum(res$cells$n > 0)), type = "message")
      state$n_dropped <- res$n_dropped
    })
    output$spec <- renderPrint({ need_step(!is.null(state$spec), "Build an index."); print(state$spec) })
    output$design <- renderPrint({ need_step(!is.null(state$design), "Build an index."); print(state$design) })
    output$dropped <- renderText({
      req(state$built)
      sprintf("%d firms have a configuration; %d were left out.", nrow(state$built), state$n_dropped %||% 0L)
    })
  })
}
