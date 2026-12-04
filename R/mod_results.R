## Results tab: compare fits, report tables and downloads; saved results

#' Read saved effect fits
#'
#' @param path An `.rds` file with one `so_ate` object or a named list of them.
#' @param name Label used for a single fit without its own label. Default: the
#'   file name.
#' @return A named list of `so_ate` objects (possibly empty).
#' @examples
#' ex <- app_demo_data("sim", n = 1500)
#' fit <- app_run_effects(ex$data, ex$spec, "y", controls = c("x1", "x2", "x3"), weights = "w")
#' f <- tempfile(fileext = ".rds"); saveRDS(fit, f)
#' names(app_read_fits(f, "my fit"))
#' @export
app_read_fits <- function(path, name = basename(path)) {
  x <- readRDS(path)
  if (inherits(x, "so_ate")) x <- stats::setNames(list(x), nz(x$label) %||% tools::file_path_sans_ext(name))
  if (!is.list(x)) return(list())
  x <- Filter(function(f) inherits(f, "so_ate"), x)
  if (length(x) && is.null(names(x))) names(x) <- paste0(tools::file_path_sans_ext(name), "_", seq_along(x))
  x
}

#' Report table of several fits
#'
#' @param fits Named list of `so_ate` objects.
#' @param se `"auto"` (SE_cluster when a fit has it, else SE_design),
#'   `"SE_cluster"`, `"SE_design"` or `"SE"`.
#' @param wide Wide formatted table?
#' @return Output of [StratOrient::so_effects_table()].
#' @examples
#' ex <- app_demo_data("sim", n = 1500)
#' fit <- app_run_effects(ex$data, ex$spec, "y", controls = c("x1", "x2", "x3"), weights = "w",
#'                        cluster = "country")
#' app_effects_table(list(DR = fit), wide = TRUE)
#' @export
app_effects_table <- function(fits, se = c("auto", "SE_cluster", "SE_design", "SE"), wide = FALSE) {
  se <- match.arg(se)
  args <- c(fits, list(wide = wide))
  if (se != "auto") args$se <- se
  suppressWarnings(do.call(StratOrient::so_effects_table, args))
}

mod_results_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      checkboxGroupInput(ns("fits"), "Fits to compare", NULL),
      fileInput(ns("upload"), "Add saved fits (.rds)", accept = ".rds", multiple = TRUE),
      selectInput(ns("saved_rds"), "Or a fit from the results folder", NULL),
      actionButton(ns("load_rds"), "Load fit"),
      tags$hr(),
      radioButtons(ns("se"), "Standard errors",
                   c("Clustered when available" = "auto", "Clustered" = "SE_cluster", "Design-based" = "SE_design",
                     "Influence-function" = "SE")),
      checkboxInput(ns("wide"), "Wide (publication) layout", TRUE),
      selectInput(ns("format"), "Table format", c("csv", "tex", "md", "html", "docx")),
      downloadButton(ns("dl_table"), "Download table"),
      downloadButton(ns("dl_fits"), "Download selected fits (.rds)")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("Table", DT::DTOutput(ns("table")), textOutput(ns("note"))),
      bslib::nav_panel("Figure", plotOutput(ns("plot"), height = "520px")),
      bslib::nav_panel("Complementarity", DT::DTOutput(ns("contrasts"))),
      bslib::nav_panel("Saved tables",
                       helpText("CSV tables in the folder set by options(stratorientapp.results_dir = ...)."),
                       selectInput(ns("saved"), "Table", NULL), DT::DTOutput(ns("saved_table")))
    )
  )
}

mod_results_server <- function(id, state, results_dir = getOption("stratorientapp.results_dir")) {
  moduleServer(id, function(input, output, session) {
    known <- reactiveVal(character(0))
    observe({
      nm <- names(state$fits)
      keep <- union(intersect(isolate(input$fits), nm), setdiff(nm, isolate(known())))
      updateCheckboxGroupInput(session, "fits", choices = nm, selected = keep)
      known(nm)
    })
    ## saved results folder: CSV tables to browse, .rds fits loaded on request
    if (!is.null(results_dir) && dir.exists(results_dir)) {
      rel <- function(p) sub(paste0("^", normalizePath(results_dir, "/"), "/?"), "", normalizePath(p, "/"))
      csv <- list.files(results_dir, "\\.csv$", full.names = TRUE, recursive = TRUE)
      rds <- list.files(results_dir, "\\.rds$", full.names = TRUE, recursive = TRUE)
      updateSelectInput(session, "saved", choices = stats::setNames(csv, rel(csv)))
      updateSelectInput(session, "saved_rds", choices = stats::setNames(rds, rel(rds)))
    }
    observeEvent(input$load_rds, {
      req(nz(input$saved_rds))
      new <- tryCatch(app_read_fits(input$saved_rds), error = function(e) list())
      fits <- state$fits; fits[names(new)] <- new; state$fits <- fits
      showNotification(sprintf("%d fit(s) added.", length(new)), type = if (length(new)) "message" else "warning")
    })
    observeEvent(input$upload, {
      fits <- state$fits; added <- 0L
      for (i in seq_len(nrow(input$upload))) {
        new <- tryCatch(app_read_fits(input$upload$datapath[i], input$upload$name[i]), error = function(e) list())
        fits[names(new)] <- new; added <- added + length(new)
      }
      state$fits <- fits
      showNotification(sprintf("%d fit(s) added.", added), type = if (added) "message" else "warning")
    })
    sel <- reactive({
      f <- state$fits[intersect(input$fits, names(state$fits))]
      need_step(length(f) > 0, "Estimate effects (Effects tab) or add saved fits, then tick them here.")
      f
    })
    tab <- reactive(app_effects_table(sel(), input$se, wide = isTRUE(input$wide)))
    output$table <- DT::renderDT(app_dt(tab(), page = 25L))
    output$note <- renderText({
      st <- attr(tab(), "se_type"); cl <- attr(tab(), "cluster")
      paste0("Standard errors in parentheses: ", paste(names(st), st, sep = " = ", collapse = "; "),
             if (length(cl)) paste0(" (clusters: ", paste(unique(cl), collapse = ", "), ")") else "", ".")
    })
    output$plot <- renderPlot(app_plot_effects(app_effects_table(sel(), input$se, wide = FALSE)))
    output$contrasts <- DT::renderDT({
      ct <- lapply(names(sel()), function(k) { x <- app_contrasts(sel()[[k]]); if (!is.null(x)) cbind(fit = k, x) })
      ct <- do.call(rbind, ct)
      need_step(!is.null(ct), "No superadditivity contrast matches the selected fits.")
      app_dt(ct)
    })
    output$dl_table <- downloadHandler(
      filename = function() paste0("stratorient_effects.", input$format),
      content = function(file) StratOrient::so_export_table(tab(), file, caption = "Effects of configurations"))
    output$dl_fits <- downloadHandler(
      filename = function() "stratorient_fits.rds",
      content = function(file) saveRDS(sel(), file))
    output$saved_table <- DT::renderDT({
      need_step(!is.null(nz(input$saved)), "No saved tables (set options(stratorientapp.results_dir = ...)).")
      app_dt(utils::read.csv(input$saved, check.names = FALSE), page = 25L)
    })
  })
}
