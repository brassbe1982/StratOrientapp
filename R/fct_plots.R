## ggplot2 figures (return ggplot objects; tested for 0 warnings)

app_theme <- function() ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")

#' Figures of the platform
#'
#' `app_plot_cells()`: weighted share of firms in each configuration (cells
#' flagged small are shaded). `app_plot_effects()`: effects with confidence
#' intervals from the long table of [StratOrient::so_effects_table()].
#' `app_plot_dominance()`: dominance matrix of one outcome (row configuration
#' dominates column configuration).
#'
#' @param cells Output of [StratOrient::so_cells()].
#' @return A ggplot object.
#' @examples
#' ex <- app_demo_data("wbes")
#' b <- app_build_index(ex$data, StratOrient::so_catalogue_index("S-FIN"), "w")
#' app_plot_cells(b$cells)
#' @export
app_plot_cells <- function(cells) {
  cells$lab <- factor(paste0(cells$configuration, " ", cells$label), levels = unique(paste0(cells$configuration, " ", cells$label)))
  cells$cell <- ifelse(cells$small, "small cell", "adequate")
  p <- ggplot2::ggplot(cells, ggplot2::aes(x = .data$wshare, y = .data$lab, fill = .data$cell)) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(values = c(`small cell` = "#c9a227", adequate = "#2a6f97"), name = NULL) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::labs(x = "Weighted share of firms", y = NULL) + app_theme()
  if ("group" %in% names(cells) && length(unique(cells$group)) > 1L)
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$group))
  p
}

#' @rdname app_plot_cells
#' @param long Long table from [StratOrient::so_effects_table()].
#' @export
app_plot_effects <- function(long) {
  long <- long[!is.na(long$estimate), , drop = FALSE]
  pd <- ggplot2::position_dodge(width = 0.6)
  ggplot2::ggplot(long, ggplot2::aes(x = .data$estimate, y = .data$target, colour = .data$fit)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey60") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$lower, xmax = .data$upper), width = 0.25,
                           orientation = "y", position = pd) +
    ggplot2::geom_point(position = pd, size = 2) +
    ggplot2::facet_wrap(ggplot2::vars(.data$outcome), scales = "free_x") +
    ggplot2::labs(x = "Effect against the baseline (95% CI)", y = "Configuration", colour = NULL) + app_theme()
}

#' @rdname app_plot_cells
#' @param dom An `so_dominance` object.
#' @param outcome Outcome to show.
#' @export
app_plot_dominance <- function(dom, outcome = names(dom)[1]) {
  D <- dom[[outcome]]$D
  df <- data.frame(row = rep(rownames(D), ncol(D)), col = rep(colnames(D), each = nrow(D)), dominates = as.vector(D))
  df$row <- factor(df$row, levels = rev(rownames(D))); df$col <- factor(df$col, levels = colnames(D))
  df$dominates <- factor(ifelse(df$dominates > 0, "row dominates column", "no"), levels = c("no", "row dominates column"))
  ggplot2::ggplot(df, ggplot2::aes(x = .data$col, y = .data$row, fill = .data$dominates)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_manual(values = c(no = "#eef2f5", `row dominates column` = "#2a6f97"), name = NULL, drop = FALSE) +
    ggplot2::labs(x = NULL, y = NULL, title = outcome) + app_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}
