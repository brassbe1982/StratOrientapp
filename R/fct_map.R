## Maps with Natural Earth boundaries (public domain), no third-party tiles

.map_cache <- new.env(parent = emptyenv())

#' Natural Earth layers bundled with the platform
#'
#' Country polygons at 1:110m and points for small economies at 1:50m, from
#' Natural Earth (public domain; <https://www.naturalearthdata.com>), with ISO3
#' codes as used by the World Bank Enterprise Surveys (Kosovo `XKX`; France and
#' Norway from `iso_a3_eh`; Somaliland drawn with Somalia). Built by
#' `data-raw/ne_countries.R`.
#'
#' @return A list with `countries` and `points` (`sf` objects with `iso3`,
#'   `name`) and `source` (credit line).
#' @examples
#' ly <- app_map_layers()
#' nrow(ly$countries); ly$source
#' @export
app_map_layers <- function() {
  if (is.null(.map_cache$layers)) {
    ## st_as_sf() loads 'sf', whose S3 methods subsetting and plotting need
    co <- sf::st_as_sf(readRDS(system.file("extdata", "ne_countries110.rds", package = "StratOrientapp", mustWork = TRUE)))
    pt <- sf::st_as_sf(readRDS(system.file("extdata", "ne_tiny50.rds", package = "StratOrientapp", mustWork = TRUE)))
    attr(co, "source") <- attr(pt, "source") <- "Natural Earth 1:110m countries and 1:50m tiny-country points (public domain)"
    .map_cache$layers <- list(countries = co, points = pt, source = attr(co, "source"))
  }
  .map_cache$layers
}

#' Join country statistics to the map layers
#'
#' @param stat Data frame with `iso3` and `value` (see [app_country_stat()]).
#' @return A list with `countries` and `points` (with `value`; points only for
#'   economies with data), `unmapped` (ISO3 codes with data but no boundary)
#'   and `source`.
#' @examples
#' ex <- app_demo_data("wbes")
#' j <- app_map_join(app_country_stat(ex$data, "iso3", "n"))
#' j$unmapped
#' @export
app_map_join <- function(stat) {
  ly <- app_map_layers()
  co <- ly$countries; pt <- ly$points
  co$value <- stat$value[match(co$iso3, stat$iso3)]
  pt$value <- stat$value[match(pt$iso3, stat$iso3)]
  pt <- pt[!is.na(pt$value), ]
  list(countries = co, points = pt, unmapped = setdiff(stat$iso3, c(co$iso3, pt$iso3)), source = ly$source)
}

#' Static and interactive maps
#'
#' `app_map_plot()` draws a publication-ready choropleth with 'ggplot2' (economies
#' without data in grey; small economies as points). `app_map_leaflet()` draws an
#' interactive map with 'leaflet' **without any tile layer**, so only the
#' public-domain Natural Earth boundaries are shown.
#'
#' @param joined Output of [app_map_join()].
#' @param title Legend title.
#' @param percent Show the values as percentages?
#' @return A ggplot object, or a leaflet htmlwidget.
#' @examples
#' ex <- app_demo_data("wbes")
#' j <- app_map_join(app_country_stat(ex$data, "iso3", "mean", outcome = "lnSales_usd", weights = "w"))
#' app_map_plot(j, "Mean log sales")
#' @export
app_map_plot <- function(joined, title = "value", percent = FALSE) {
  lab <- if (percent) function(x) paste0(round(100 * x), "%") else ggplot2::waiver()
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = joined$countries, ggplot2::aes(fill = .data$value), colour = "white", linewidth = 0.15) +
    ggplot2::scale_fill_viridis_c(name = title, na.value = "grey88", labels = lab, option = "D", direction = -1)
  if (nrow(joined$points))
    p <- p + ggplot2::geom_sf(data = joined$points, ggplot2::aes(colour = .data$value), size = 1.6, show.legend = FALSE) +
      ggplot2::scale_colour_viridis_c(option = "D", direction = -1, labels = lab)
  p + ggplot2::coord_sf(crs = "+proj=robin", datum = NA) +
    ggplot2::labs(caption = "Boundaries: Natural Earth (public domain). Boundaries do not imply any judgement on the status of territories.") +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(legend.position = "bottom", legend.key.width = grid::unit(1.6, "cm"),
                   plot.caption = ggplot2::element_text(size = 7, colour = "grey40"))
}

#' @rdname app_map_plot
#' @export
app_map_leaflet <- function(joined, title = "value", percent = FALSE) {
  co <- joined$countries; pt <- joined$points
  vals <- c(co$value, pt$value)
  dom <- if (all(is.na(vals))) c(0, 1) else range(vals, na.rm = TRUE)
  pal <- leaflet::colorNumeric("viridis", domain = dom, na.color = "#d4d4d4", reverse = TRUE)
  fmt <- function(v) ifelse(is.na(v), "no data", if (percent) sprintf("%.1f%%", 100 * v) else formatC(v, format = "g", digits = 4))
  m <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 1, worldCopyJump = TRUE)) |>
    leaflet::setView(lng = 15, lat = 20, zoom = 2) |>
    leaflet::addPolygons(data = co, fillColor = pal(co$value), fillOpacity = 0.9, color = "white", weight = 0.6,
                         label = paste0(co$name, ": ", fmt(co$value)))
  if (nrow(pt))
    m <- leaflet::addCircleMarkers(m, data = pt, radius = 4, stroke = FALSE, fillOpacity = 0.9,
                                   fillColor = pal(pt$value), label = paste0(pt$name, ": ", fmt(pt$value)))
  leaflet::addLegend(m, pal = pal, values = dom, title = title, position = "bottomright",
                     labFormat = leaflet::labelFormat(transform = function(x) if (percent) 100 * x else x,
                                                      suffix = if (percent) "%" else "")) |>
    leaflet::addControl(html = "<small>Boundaries: Natural Earth (public domain). No map tiles.</small>",
                        position = "bottomleft")
}
