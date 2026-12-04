#' StratOrientapp: interactive platform for firm strategic-orientation analysis
#'
#' A 'shiny' front end for 'StratOrient'. Start it with [run_stratorient_app()],
#' or deploy [stratorient_app()] (see `inst/app/app.R`). The tabs follow the
#' analysis: Data, Index, Configurations, Dominance, Effects, Results, Map,
#' Copula and About.
#'
#' Options:
#' * `stratorientapp.async` (default `TRUE`): run estimations in a background R
#'   process with 'mirai', so the app stays responsive.
#' * `stratorientapp.results_dir`: a folder of saved results (`.rds` effect fits
#'   and `.csv` tables) offered in the Results tab.
#' * `stratorientapp.max_upload_mb` (default 2048): largest file accepted.
#'
#' No microdata are bundled; uploaded files are read into the R session's
#' memory only and never written elsewhere.
#'
#' @references Niankara, I. (2024). Evaluating the influence of digital strategy
#'   on the interplay between quality certification and sales performance using
#'   data science and machine learning algorithms. *Journal of Open Innovation:
#'   Technology, Market, and Complexity*, 10(3), 100354.
#'   \doi{10.1016/j.joitmc.2024.100354}
#'
#'   Niankara, I., et al. (2025). GCET 2025, IEEE.
#'   \doi{10.1109/GCET68529.2025.11450624}
#' @keywords internal
"_PACKAGE"

#' @import shiny
#' @importFrom ggplot2 .data
NULL
