## Effect estimation, contrasts and copula models

#' Learners offered by the platform
#'
#' @param kind `"lm"` (linear, fast), `"forest"` (random forest, depth 4, as in
#'   the WBES series), `"deep"` (deep random forest, 300 trees) or `"stack"`
#'   (convex stack of a linear model and a deep forest).
#' @return An `so_learner` object.
#' @examples
#' app_learner("lm")
#' @export
app_learner <- function(kind = c("lm", "forest", "deep", "stack")) {
  kind <- match.arg(kind)
  switch(kind,
         lm = StratOrient::so_learner_lm(),
         forest = StratOrient::so_learner_ranger(),
         deep = StratOrient::so_learner_ranger(num.trees = 300L, max.depth = 0L),
         stack = StratOrient::so_learner_stack())
}

#' Estimate configuration effects
#'
#' Runs [StratOrient::so_ate()] (`method` `"dr"` or `"dml"`) or
#' [StratOrient::so_ate_joint()] (`method = "joint"`), with survey-clustered
#' standard errors when `cluster` is given. Used by the Effects tab, in a
#' background process when the app runs asynchronously.
#'
#' @param data A data frame with the configuration column.
#' @param spec An `so_index` object (with its design).
#' @param outcomes Outcome columns.
#' @param method `"dr"`, `"dml"` or `"joint"`.
#' @param panel `"primary"` or `"interaction"` (pairwise methods only).
#' @param controls Numeric control columns.
#' @param sector,country Optional factor columns entered as top-k dummies.
#' @param learner Learner kind, see [app_learner()].
#' @param folds Cross-fitting folds.
#' @param trim Trimming bound, or `NULL`/0 for none.
#' @param cluster Cluster column for `SE_cluster`, or `NULL`.
#' @param id Firm identifier column.
#' @param weights Weight column, or `NULL` for equal weights.
#' @param seed Seed.
#' @param label Label stored in the fit.
#' @return An `so_ate` object.
#' @examples
#' ex <- app_demo_data("sim", n = 1500)
#' fit <- app_run_effects(ex$data, ex$spec, "y", controls = c("x1", "x2", "x3"),
#'                        sector = "sector", country = "country", learner = "lm",
#'                        cluster = "country", id = "firm_id", weights = "w")
#' fit$results
#' @export
app_run_effects <- function(data, spec, outcomes, method = c("dr", "dml", "joint"), panel = c("primary", "interaction"),
                            controls, sector = NULL, country = NULL, learner = "lm", folds = 3L, trim = NULL,
                            cluster = NULL, id = "firm_id", weights = NULL, seed = 42L, label = "") {
  method <- match.arg(method); panel <- match.arg(panel)
  ww <- app_with_weights(data, weights)
  fac <- c(sector = nz(sector), country = nz(country))
  if (!length(fac)) fac <- NULL
  if (!is.null(trim) && (is.na(trim) || trim <= 0)) trim <- NULL
  args <- list(data = ww$data, spec = spec, outcomes = outcomes, weights = ww$weights, controls = controls,
               factors = fac, top = c(20L, 15L), folds = as.integer(folds), seed = as.integer(seed),
               learner = app_learner(learner), trim = trim, id = id %||% "firm_id",
               cluster = nz(cluster), label = label)
  if (method == "joint") do.call(StratOrient::so_ate_joint, args)
  else do.call(StratOrient::so_ate, c(args, list(method = method, panel = panel)))
}

#' Complementarity contrasts of an effect fit
#'
#' Tests superadditivity contrasts: the full K-way contrast and, for K >= 3,
#' the contrast among firms holding each component. A contrast defined against
#' another baseline is re-expressed in effects against the fit's baseline when
#' that baseline's arm is in the fit (for example "overdraft x loan among
#' account holders" from a joint fit against no finance).
#'
#' @param fit An `so_ate` object.
#' @return A data frame from [StratOrient::so_contrast_test()] (one row per
#'   contrast and outcome), or `NULL` when no contrast applies.
#' @examples
#' ex <- app_demo_data("sim", n = 1500)
#' fit <- app_run_effects(ex$data, ex$spec, "y", controls = c("x1", "x2", "x3"), learner = "lm",
#'                        weights = "w")
#' app_contrasts(fit)
#' @export
app_contrasts <- function(fit) {
  K <- fit$spec$K
  cands <- list(`Superadditivity (all components)` = StratOrient::so_contrast_superadditivity(K))
  if (K >= 3L) for (g in seq_len(K)) {
    cands[[sprintf("Superadditivity given %s", names(fit$spec$components)[g])]] <-
      StratOrient::so_contrast_superadditivity(K, given = g)
  }
  out <- lapply(names(cands), function(nm) {
    cc <- cands[[nm]]
    if (!identical(cc$baseline, fit$baseline) && cc$baseline %in% fit$arms) {
      ## re-base: sum_s c_s (tau_s - tau_b) = sum_s c_s tau_s - (sum_s c_s) tau_b, effects vs fit$baseline
      cc <- StratOrient::so_contrast(c(cc$coef, stats::setNames(-sum(cc$coef), cc$baseline)), fit$baseline)
    }
    if (!identical(cc$baseline, fit$baseline) || !all(names(cc$coef) %in% fit$arms)) return(NULL)
    tryCatch(StratOrient::so_contrast_test(fit, cc, name = nm), error = function(e) NULL)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) NULL else { rownames(out) <- NULL; out }
}

#' Trivariate copula model of performance
#'
#' Fits [StratOrient::so_copula()] (requires the 'TriCopula' package).
#'
#' @inheritParams app_run_effects
#' @param outcomes Three continuous outcome columns.
#' @param arms Configurations compared with the baseline.
#' @param margins,copula,dependence See [StratOrient::so_copula()].
#' @return An `so_copula` object.
#' @examples
#' \donttest{
#' if (requireNamespace("TriCopula", quietly = TRUE)) {
#'   ex <- app_demo_data("wbes")
#'   b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), "w")
#'   app_run_copula(b$data, b$spec, c("lnSales_usd", "sales_growth", "emp_growth"),
#'                  controls = c("firm_age", "log_emp"), arms = c("1_0_0", "1_1_1"), weights = "w")
#' }
#' }
#' @export
app_run_copula <- function(data, spec, outcomes, controls, arms = NULL, margins = "gaussian", copula = "gaussian",
                           dependence = "constant", weights = NULL) {
  if (!requireNamespace("TriCopula", quietly = TRUE))
    stop("The copula model needs the 'TriCopula' package (remotes::install_github('brassbe1982/TriCopula')).",
         call. = FALSE)
  if (length(outcomes) != 3L) stop("Choose exactly three outcomes.", call. = FALSE)
  ww <- app_with_weights(data, weights)
  StratOrient::so_copula(ww$data, spec, outcomes, controls = controls, arms = nz(arms), margins = margins,
                         copula = copula, dependence = dependence, weights = ww$weights)
}

#' Country statistics for maps
#'
#' @param data A data frame (with the configuration column for `"share"`).
#' @param iso3 ISO3 column.
#' @param stat `"share"` (weighted share of firms in `configuration`), `"mean"`
#'   (weighted mean of `outcome`) or `"n"` (number of firms).
#' @param spec An `so_index` object (for `"share"`).
#' @param configuration Configuration for `"share"`.
#' @param outcome Outcome for `"mean"`.
#' @param weights Weight column, or `NULL`.
#' @return A data frame with `iso3`, `value`, `n`.
#' @examples
#' ex <- app_demo_data("wbes")
#' app_country_stat(ex$data, "iso3", "mean", outcome = "lnSales_usd", weights = "w")
#' @export
app_country_stat <- function(data, iso3, stat = c("share", "mean", "n"), spec = NULL, configuration = NULL,
                             outcome = NULL, weights = NULL) {
  stat <- match.arg(stat)
  w <- if (!is.null(weights) && weights %in% names(data)) data[[weights]] else rep(1, nrow(data))
  g <- as.character(data[[iso3]])
  v <- switch(stat,
    share = {
      if (is.null(spec) || !spec$name %in% names(data)) stop("Build an index first.", call. = FALSE)
      as.numeric(as.character(data[[spec$name]]) == configuration)
    },
    mean = as.numeric(data[[outcome]]),
    n = rep(1, nrow(data)))
  ok <- !is.na(g) & !is.na(v) & !is.na(w)
  if (!any(ok)) return(data.frame(iso3 = character(0), value = numeric(0), n = integer(0)))
  sp <- split(seq_along(g)[ok], g[ok])
  data.frame(iso3 = names(sp),
             value = vapply(sp, function(i) if (stat == "n") length(i) else stats::weighted.mean(v[i], w[i]), 0),
             n = vapply(sp, length, 0L), row.names = NULL, stringsAsFactors = FALSE)
}
