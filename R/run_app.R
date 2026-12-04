app_ui <- function(request) {
  bslib::page_navbar(
    title = "StratOrient",
    id = "nav",
    theme = bslib::bs_theme(version = 5, primary = "#2a6f97", "navbar-bg" = "#16425b"),
    fillable = FALSE,
    header = tags$style(HTML(paste(
      "pre.shiny-text-output { white-space: pre-wrap; word-break: break-word; }",
      ".leaflet-container { background: #ffffff; }"))),
    bslib::nav_panel("Data", mod_data_ui("data")),
    bslib::nav_panel("Index", mod_index_ui("index")),
    bslib::nav_panel("Configurations", mod_cells_ui("cells")),
    bslib::nav_panel("Dominance", mod_dominance_ui("dominance")),
    bslib::nav_panel("Effects", mod_causal_ui("causal")),
    bslib::nav_panel("Results", mod_results_ui("results")),
    bslib::nav_panel("Map", mod_map_ui("map")),
    bslib::nav_panel("Copula", mod_copula_ui("copula")),
    bslib::nav_spacer(),
    bslib::nav_panel("About", mod_about_ui("about"))
  )
}

app_server <- function(input, output, session, initial = NULL, results_dir = NULL) {
  state <- app_state()
  if (!is.null(initial)) {
    state$data <- initial$data; state$roles <- initial$roles; state$label <- initial$label
    state$sim_spec <- initial$spec
  }
  mod_data_server("data", state)
  mod_index_server("index", state)
  mod_cells_server("cells", state)
  mod_dominance_server("dominance", state)
  mod_causal_server("causal", state)
  mod_results_server("results", state, results_dir = results_dir)
  mod_map_server("map", state)
  mod_copula_server("copula", state)
  mod_about_server("about")
  invisible(state)
}

#' Run the StratOrient platform
#'
#' `stratorient_app()` returns the 'shiny' app object (for deployment, see
#' `inst/app/app.R`); `run_stratorient_app()` runs it locally.
#'
#' @param data Optional data frame to start with (column roles are guessed and
#'   can be changed in the Data tab).
#' @param results_dir Optional folder of saved results: `.rds` effect fits and
#'   `.csv` tables, offered in the Results tab. Default
#'   `getOption("stratorientapp.results_dir")`.
#' @param async Run estimations in a background R process ('mirai')? Default
#'   `getOption("stratorientapp.async", TRUE)`.
#' @param max_upload_mb Largest upload accepted, in MB. Default 2048 (the full
#'   Standardized Dataset is about 1 GB as CSV).
#' @param ... Passed to [shiny::runApp()] (for example `port`,
#'   `launch.browser`).
#' @return `stratorient_app()`: a `shiny.appobj`. `run_stratorient_app()`: runs
#'   the app (returns when it stops).
#' @examples
#' app <- stratorient_app()
#' class(app)
#' if (interactive()) run_stratorient_app()
#' @export
stratorient_app <- function(data = NULL, results_dir = getOption("stratorientapp.results_dir"),
                            async = getOption("stratorientapp.async", TRUE),
                            max_upload_mb = getOption("stratorientapp.max_upload_mb", 2048)) {
  initial <- if (is.null(data)) NULL else
    list(data = as.data.frame(data), roles = app_guess_roles(data), label = "Data passed to the app", spec = NULL)
  shinyApp(
    ui = app_ui,
    server = function(input, output, session) {
      old <- options(stratorientapp.async = async, shiny.maxRequestSize = max_upload_mb * 1024^2)
      session$onSessionEnded(function() options(old))
      app_server(input, output, session, initial = initial, results_dir = results_dir)
    })
}

#' @rdname stratorient_app
#' @export
run_stratorient_app <- function(data = NULL, results_dir = getOption("stratorientapp.results_dir"),
                                async = getOption("stratorientapp.async", TRUE), ...) {
  runApp(stratorient_app(data = data, results_dir = results_dir, async = async), ...)
}
