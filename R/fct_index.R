## Index definition and building

#' Define and build a strategic-orientation index
#'
#' `app_custom_index()` defines an index from binary columns (a thin wrapper of
#' [StratOrient::so_index()]). `app_build_index()` builds its configurations
#' with [StratOrient::so_build()], tabulates them with
#' [StratOrient::so_cells()] and, when the specification has no causal design
#' yet, chooses one with [StratOrient::so_choose_design()].
#'
#' @param name Index name (made syntactic, for example `"S-FIN"` becomes
#'   `"S_FIN"`).
#' @param components Binary columns, in bit order (2 to 5).
#' @param labels Short labels of the components. Default: the column names.
#' @return `app_custom_index()`: an `so_index` object.
#' @examples
#' d <- app_demo_data("wbes")$data
#' spec <- app_custom_index("FIN", c("ChecAndORSavAccOwnshp", "OverDraftFacility", "k8"),
#'                          c("ACC", "OVD", "LOAN"))
#' b <- app_build_index(d, spec, weights = "w")
#' b$cells[, c("configuration", "label", "n", "wshare")]
#' b$design
#' @export
app_custom_index <- function(name, components, labels = NULL) {
  components <- nz(components)
  if (length(components) < 2L || length(components) > 5L)
    stop("Choose 2 to 5 binary components.", call. = FALSE)
  if (is.null(labels) || length(labels) != length(components)) labels <- components
  labels <- make.unique(gsub("[^A-Za-z0-9]", "", labels))
  labels[!nzchar(labels)] <- paste0("C", which(!nzchar(labels)))
  name <- make.names(gsub("[^A-Za-z0-9_.]", "_", name %||% "INDEX"))
  StratOrient::so_index(name, stats::setNames(components, labels))
}

#' @rdname app_custom_index
#' @param data A data frame with the component columns.
#' @param spec An `so_index` object.
#' @param weights Weight column (or `NULL` for equal weights).
#' @return `app_build_index()`: a list with `data` (firms with a configuration),
#'   `spec` (with its `design` set), `cells`, `design`, `n_dropped` (firms
#'   without a configuration because a component is missing or not asked).
#' @export
app_build_index <- function(data, spec, weights = NULL) {
  b <- tryCatch(StratOrient::so_build(data, spec),
                error = function(e) StratOrient::so_build(data, spec, check = FALSE, require_asked = FALSE))
  keep <- !is.na(b[[spec$name]])
  b <- b[keep, , drop = FALSE]
  if (!nrow(b)) stop("No firm has all components observed.", call. = FALSE)
  ww <- app_with_weights(b, weights)
  cells <- StratOrient::so_cells(ww$data, spec, weights = ww$weights)
  design <- spec$design %||% StratOrient::so_choose_design(cells, spec)
  spec$design <- design
  list(data = b, spec = spec, cells = cells, design = design, n_dropped = sum(!keep))
}

#' Catalogue indices offered by the platform
#'
#' @return A named character vector (`"S-FIN"` etc.), names with descriptions.
#' @examples
#' app_index_choices()
#' @export
app_index_choices <- function() {
  ct <- StratOrient::so_catalogue()
  stats::setNames(ct$index, paste0(ct$index, ": ", ct$components))
}
