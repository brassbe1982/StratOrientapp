## Data loading and column roles (pure functions, tested in test-fct.R)

#' Example data sets for the platform
#'
#' @param kind `"wbes"`: the simulated WBES-style example of 'StratOrient'
#'   (`wbes_example`, 2,400 firms in 12 surveys) passed through
#'   [StratOrient::wbes_analysis_sample()]; `"sim"`: firms simulated by
#'   [StratOrient::so_sim()] with known configuration effects.
#' @param n,seed Size and seed for `"sim"`.
#' @return A list with `data`, `roles` (column roles: `weights`, `id`,
#'   `cluster`, `iso3`, `year`), `label` and, for `"sim"`, `spec`.
#' @examples
#' ex <- app_demo_data("wbes")
#' dim(ex$data); ex$roles
#' @export
app_demo_data <- function(kind = c("wbes", "sim"), n = 3000L, seed = 21L) {
  kind <- match.arg(kind)
  if (kind == "wbes") {
    d <- StratOrient::wbes_analysis_sample(StratOrient::wbes_example, verbose = FALSE)
    list(data = d, roles = app_guess_roles(d), label = "WBES example (simulated firms)", spec = NULL)
  } else {
    s <- StratOrient::so_sim(n = n, seed = seed)
    spec <- attr(s, "spec")
    d <- as.data.frame(s)
    attr(d, "spec") <- NULL
    roles <- list(weights = "w", id = "firm_id", cluster = "country", iso3 = NULL, year = NULL)
    list(data = d, roles = roles, label = sprintf("Simulated configurations (n = %d, seed %d)", n, seed),
         spec = spec)
  }
}

#' Read a user data file
#'
#' Reads CSV/TSV, Stata (`.dta`, with 'haven'), `.rds` or `.rda`/`.RData` files.
#' With `prepare = TRUE` the file is treated as a WBES Standardized Dataset
#' extract: [StratOrient::wbes_read_standardized()] adds survey keys, then
#' [StratOrient::wbes_analysis_sample()] builds outcomes, controls and the
#' weight `w`. The data stay in memory; nothing is written.
#'
#' @param path File path.
#' @param name Original file name (its extension sets the reader). Default:
#'   `basename(path)`.
#' @param prepare Prepare as a WBES Standardized Dataset? Default `FALSE`.
#' @return A data frame.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' utils::write.csv(data.frame(a = 1:3, b = c(0, 1, 1)), f, row.names = FALSE)
#' app_read_data(f)
#' @export
app_read_data <- function(path, name = basename(path), prepare = FALSE) {
  ext <- tolower(tools::file_ext(name))
  if (prepare) {
    if (ext != tolower(tools::file_ext(path))) {
      tmp <- file.path(tempdir(), paste0("stratorientapp_upload.", ext))
      file.copy(path, tmp, overwrite = TRUE); on.exit(unlink(tmp), add = TRUE); path <- tmp
    }
    d <- StratOrient::wbes_read_standardized(path)
    return(as.data.frame(StratOrient::wbes_analysis_sample(d, verbose = FALSE)))
  }
  d <- switch(ext,
    csv = , tsv = , txt = {
      if (requireNamespace("data.table", quietly = TRUE)) data.table::fread(path, data.table = FALSE)
      else utils::read.csv(path, sep = if (ext == "csv") "," else "\t", stringsAsFactors = FALSE)
    },
    dta = {
      if (!requireNamespace("haven", quietly = TRUE)) stop("Reading Stata files needs the 'haven' package.", call. = FALSE)
      x <- haven::zap_formats(haven::zap_labels(haven::read_dta(path)))
      ## haven >= 2.6.0 also attaches a "haven_meta" object to each column: drop it so that
      ## the columns are plain vectors, as with earlier haven versions
      x[] <- lapply(x, function(v) { attr(v, "haven_meta") <- NULL; v })
      attr(x, "haven_meta") <- NULL
      x
    },
    rds = readRDS(path),
    rda = , rdata = {
      e <- new.env(); nm <- load(path, envir = e)
      df <- Filter(is.data.frame, mget(nm, envir = e))
      if (!length(df)) stop("The file contains no data frame.", call. = FALSE)
      df[[1]]
    },
    stop("Unsupported file type '.", ext, "' (use csv, tsv, dta, rds or rda).", call. = FALSE))
  if (!is.data.frame(d)) stop("The file does not contain a data frame.", call. = FALSE)
  as.data.frame(d)
}

#' Guess column roles
#'
#' @param data A data frame.
#' @return A list with `weights`, `id`, `cluster`, `iso3`, `year` (column names
#'   or `NULL`).
#' @examples
#' app_guess_roles(app_demo_data("wbes")$data)
#' @export
app_guess_roles <- function(data) {
  first <- function(cands) { x <- intersect(cands, names(data)); if (length(x)) x[1] else NULL }
  iso <- first(c("iso3", "ISO3", "iso_a3"))
  if (!is.null(iso)) {
    v <- stats::na.omit(unique(as.character(data[[iso]])))
    if (!length(v) || !all(grepl("^[A-Z]{3}$", v))) iso <- NULL
  }
  list(weights = first(c("w", "wt_rs", "wt", "weight", "weights")),
       id = first(c("firm_id", "idstd", "id")),
       cluster = first(c("survey", "country", "iso3")),
       iso3 = iso,
       year = first(c("year", "Year")))
}

#' Binary and numeric columns
#'
#' @param data A data frame.
#' @param exclude Columns to leave out.
#' @return `app_binary_columns()`: names of columns whose non-missing values are
#'   0/1 (or logical) with both values present. `app_numeric_columns()`: numeric
#'   columns with more than two distinct values. `app_factor_columns()`:
#'   character, factor or integer columns with 2 to `max_levels` values.
#' @examples
#' d <- app_demo_data("wbes")$data
#' head(app_binary_columns(d)); head(app_numeric_columns(d))
#' @export
app_binary_columns <- function(data, exclude = NULL) {
  ok <- vapply(data, function(v) {
    if (!(is.numeric(v) || is.logical(v))) return(FALSE)
    u <- unique(v[!is.na(v)])
    length(u) == 2L && all(u %in% c(0, 1))
  }, TRUE)
  setdiff(names(data)[ok], exclude)
}

#' @rdname app_binary_columns
#' @export
app_numeric_columns <- function(data, exclude = NULL) {
  ok <- vapply(data, function(v) is.numeric(v) && length(unique(v[!is.na(v)])) > 2L, TRUE)
  setdiff(names(data)[ok], exclude)
}

#' @rdname app_binary_columns
#' @param max_levels Largest number of distinct values. Default 300.
#' @export
app_factor_columns <- function(data, exclude = NULL, max_levels = 300L) {
  ok <- vapply(data, function(v) {
    (is.character(v) || is.factor(v) || is.integer(v)) &&
      { k <- length(unique(v[!is.na(v)])); k >= 2L && k <= max_levels }
  }, TRUE)
  setdiff(names(data)[ok], exclude)
}

#' Summary of a loaded data set
#'
#' @param data A data frame.
#' @param roles Column roles (see [app_guess_roles()]).
#' @return A two-column data frame (`item`, `value`).
#' @examples
#' ex <- app_demo_data("wbes"); app_data_summary(ex$data, ex$roles)
#' @export
app_data_summary <- function(data, roles) {
  cnt <- function(col) if (is.null(col) || !col %in% names(data)) "-" else format(length(unique(stats::na.omit(data[[col]]))))
  w <- roles$weights
  data.frame(
    item = c("Firms (rows)", "Columns", "Clusters", "Economies (ISO3)", "Years",
             "Binary items", "Weights"),
    value = c(format(nrow(data)), format(ncol(data)),
              paste0(cnt(roles$cluster), if (!is.null(roles$cluster)) paste0(" (", roles$cluster, ")") else ""),
              cnt(roles$iso3),
              if (is.null(roles$year) || !roles$year %in% names(data)) "-" else
                paste(range(data[[roles$year]], na.rm = TRUE), collapse = "-"),
              format(length(app_binary_columns(data))),
              if (is.null(w) || !w %in% names(data)) "none (equal weights)" else
                sprintf("%s (CV %.2f)", w, stats::sd(data[[w]], na.rm = TRUE) / mean(data[[w]], na.rm = TRUE))),
    stringsAsFactors = FALSE)
}

## Ensure a weight column exists: equal weights when none is given
app_with_weights <- function(data, weights) {
  if (is.null(weights) || !weights %in% names(data)) { data$.w_equal <- 1; return(list(data = data, weights = ".w_equal")) }
  list(data = data, weights = weights)
}
