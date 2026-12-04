## Data tab: load example, simulated or uploaded data; set column roles

mod_data_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      radioButtons(ns("source"), "Data source",
                   c("WBES example (simulated firms)" = "wbes", "Simulated configurations" = "sim",
                     "Upload my file" = "upload")),
      conditionalPanel(
        "input.source == 'sim'", ns = ns,
        numericInput(ns("sim_n"), "Firms", 3000, min = 500, max = 50000, step = 500),
        numericInput(ns("sim_seed"), "Seed", 21, min = 1)),
      conditionalPanel(
        "input.source == 'upload'", ns = ns,
        fileInput(ns("file"), "CSV, TSV, Stata, RDS or RData file",
                  accept = c(".csv", ".tsv", ".txt", ".dta", ".rds", ".rda", ".RData")),
        checkboxInput(ns("prepare"), "WBES Standardized Dataset: build outcomes, controls and weights", FALSE)),
      actionButton(ns("load"), "Load data", class = "btn-primary"),
      helpText("Uploaded files are read into this R session's memory only. Nothing is saved or sent anywhere.",
               "WBES microdata are licensed by the World Bank: load your own copy.")
    ),
    bslib::layout_columns(
      col_widths = c(5, 7),
      bslib::card(bslib::card_header("Column roles"),
                  selectInput(ns("weights"), "Survey weights", none_choice()),
                  selectInput(ns("id"), "Firm identifier", none_choice()),
                  selectInput(ns("cluster"), "Cluster for standard errors (e.g. survey)", none_choice()),
                  selectInput(ns("iso3"), "Economy ISO3 code (maps)", none_choice()),
                  selectInput(ns("year"), "Survey year", none_choice())),
      bslib::card(bslib::card_header(textOutput(ns("label"), inline = TRUE)), tableOutput(ns("summary")))
    ),
    bslib::card(bslib::card_header("Preview (first 200 rows)"), DT::DTOutput(ns("preview")))
  )
}

mod_data_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    set_roles_ui <- function(d, roles) {
      cols <- names(d)
      for (r in c("weights", "id", "cluster", "iso3", "year"))
        updateSelectInput(session, r, choices = none_choice(cols), selected = roles[[r]] %||% "")
    }
    load_data <- function(x) {
      state$data <- x$data; state$label <- x$label; state$roles <- x$roles; state$sim_spec <- x$spec
      state$spec <- NULL; state$built <- NULL; state$cells <- NULL; state$design <- NULL
      set_roles_ui(x$data, x$roles)
    }
    observeEvent(input$load, {
      x <- tryCatch({
        if (input$source == "wbes") app_demo_data("wbes")
        else if (input$source == "sim") app_demo_data("sim", n = as.integer(input$sim_n), seed = as.integer(input$sim_seed))
        else {
          validate(need(!is.null(input$file), "Choose a file first."))
          d <- app_read_data(input$file$datapath, input$file$name, prepare = isTRUE(input$prepare))
          list(data = d, roles = app_guess_roles(d), label = input$file$name, spec = NULL)
        }
      }, error = function(e) e)
      if (inherits(x, "error")) {
        showNotification(paste("Could not load the data:", err_text(x)), type = "error", duration = 10)
      } else load_data(x)
    })
    ## user edits of the roles
    observe({
      req(state$data)
      state$roles <- list(weights = nz(input$weights), id = nz(input$id), cluster = nz(input$cluster),
                          iso3 = nz(input$iso3), year = nz(input$year))
    }) |> bindEvent(input$weights, input$id, input$cluster, input$iso3, input$year, ignoreInit = TRUE)

    output$label <- renderText(state$label %||% "No data loaded")
    output$summary <- renderTable({
      need_step(!is.null(state$data), "Load a data set.")
      app_data_summary(state$data, state$roles)
    }, colnames = FALSE)
    output$preview <- DT::renderDT({
      need_step(!is.null(state$data), "Load a data set.")
      app_dt(utils::head(state$data, 200L))
    })
  })
}
