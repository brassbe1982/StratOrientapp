`%||%` <- function(a, b) if (is.null(a) || !length(a) || (length(a) == 1L && (is.na(a) || identical(a, "")))) b else a

## Should estimations run in a background process?
app_async <- function() isTRUE(getOption("stratorientapp.async", TRUE))

## Choices for a select input: "(none)" plus column names
none_choice <- function(x = character(0)) c("(none)" = "", x)

## Empty-string inputs from select boxes mean "not used"
nz <- function(x) if (is.null(x) || !length(x) || all(!nzchar(x))) NULL else x[nzchar(x)]

## Short error text for notifications
err_text <- function(e) conditionMessage(e)

## Run `fun(args)` synchronously or in a background R process ('mirai' with a
## shiny ExtendedTask). `result` and `busy` are reactiveVal()s; errors are stored
## as condition objects in `result`. Must be called inside a server function.
app_runner <- function(fun, result, busy) {
  task <- ExtendedTask$new(function(args) {
    mirai::mirai(do.call(fun, args), fun = fun, args = args)
  })
  observe({
    st <- task$status()
    if (identical(st, "success")) {
      result(task$result()); busy(FALSE)
    } else if (identical(st, "error")) {
      result(tryCatch(task$result(), error = function(e) e)); busy(FALSE)
    }
  })
  function(args) {
    busy(TRUE)
    if (app_async()) {
      task$invoke(args)
    } else {
      result(tryCatch(do.call(fun, args), error = function(e) e))
      busy(FALSE)
    }
    invisible(NULL)
  }
}

## A shared, empty app state
app_state <- function() {
  reactiveValues(data = NULL, roles = NULL, label = NULL, sim_spec = NULL,
                 spec = NULL, built = NULL, cells = NULL, design = NULL, n_dropped = NULL, fits = list())
}

## Datatable with the app defaults
app_dt <- function(x, digits = 4L, page = 10L) {
  x <- as.data.frame(x)
  num <- vapply(x, is.numeric, TRUE)
  x[num] <- lapply(x[num], function(v) signif(v, digits + 1L))
  DT::datatable(x, rownames = FALSE, options = list(pageLength = page, scrollX = TRUE),
                class = "compact stripe")
}

## Message card shown when a tab needs an earlier step
need_step <- function(ok, msg) validate(need(ok, msg))
