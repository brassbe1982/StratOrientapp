#' Citation and version information for the About tab
#'
#' @return `app_citations()`: a character vector of references.
#'   `app_versions()`: a data frame of package versions.
#' @examples
#' app_citations()
#' app_versions()
#' @export
app_citations <- function() {
  c(paste("Niankara, I. (2024). Evaluating the influence of digital strategy on the interplay between quality",
          "certification and sales performance using data science and machine learning algorithms.",
          "Journal of Open Innovation: Technology, Market, and Complexity, 10(3), 100354.",
          "doi:10.1016/j.joitmc.2024.100354"),
    "Niankara, I., et al. (2025). GCET 2025, IEEE. doi:10.1109/GCET68529.2025.11450624",
    paste0("Niankara, I. (2026). StratOrient: Configurational Analysis of Firm Strategic Orientation and ",
           "Performance. R package version ", app_pkg_version("StratOrient"),
           ". https://github.com/brassbe1982/StratOrient"),
    paste0("Niankara, I. (2026). StratOrientapp: Interactive Platform for Configurational Analysis of Firm ",
           "Strategic Orientation. R package version ", app_pkg_version("StratOrientapp"),
           ". https://github.com/brassbe1982/StratOrientapp"))
}

#' @rdname app_citations
#' @export
app_versions <- function() {
  p <- c("StratOrientapp", "StratOrient", "TriCopula", "shiny", "bslib", "ggplot2", "sf", "leaflet", "mirai", "ranger")
  data.frame(package = p, version = vapply(p, app_pkg_version, ""), row.names = NULL)
}

app_pkg_version <- function(p) {
  if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else "not installed"
}
