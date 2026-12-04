## ============================================================================
## data-raw/ne_countries.R
## Builds inst/extdata/ne_countries110.rds and inst/extdata/ne_tiny50.rds from
## Natural Earth 1:110m Admin-0 countries and 1:50m tiny-country points (public domain,
## https://www.naturalearthdata.com/about/terms-of-use/), as distributed in the
## 'rnaturalearthdata' package (version 1.0.0). Only the columns needed for
## mapping are kept.
##
## ISO3 codes follow the World Bank Enterprise Surveys: `iso_a3_eh` (which fixes
## France and Norway, coded -99 in `iso_a3`), Kosovo = XKX (Natural Earth KOS),
## Somaliland mapped to Somalia (SOM), Northern Cyprus left unmatched (NA).
##
## Run from the package root:  Rscript data-raw/ne_countries.R
## Set NE_SOURCE_LIB to a library that contains 'rnaturalearthdata' if it is not
## in the default library (on the build machine it was the R 4.5 user library).
## ============================================================================
lib <- Sys.getenv("NE_SOURCE_LIB", "")
pkg_dir <- if (nzchar(lib)) file.path(lib, "rnaturalearthdata") else find.package("rnaturalearthdata")
e <- new.env()
lazyLoad(file.path(pkg_dir, "data", "Rdata"), envir = e)
ne_version <- read.dcf(file.path(pkg_dir, "DESCRIPTION"), fields = "Version")[1, 1]

wbes_iso3 <- function(iso_a3_eh, adm0_a3) {
  iso <- ifelse(iso_a3_eh == "-99", NA_character_, iso_a3_eh)
  iso[adm0_a3 == "KOS"] <- "XKX"
  iso[adm0_a3 == "SOL"] <- "SOM"
  iso[adm0_a3 == "PSX"] <- "PSE"
  iso
}

co <- get("countries110", e)
co <- sf::st_as_sf(data.frame(iso3 = wbes_iso3(co$iso_a3_eh, co$adm0_a3), name = co$name_long,
                              continent = co$continent, region_wb = co$region_wb,
                              geometry = sf::st_geometry(co)))
co <- sf::st_transform(co, 4326)

ti <- get("tiny_countries50", e)   # 1:50m points cover more small economies
ti <- sf::st_as_sf(data.frame(iso3 = wbes_iso3(ti$iso_a3_eh, ti$adm0_a3), name = ti$name_long,
                              geometry = sf::st_geometry(ti)))
ti <- sf::st_transform(ti, 4326)
ti <- ti[!is.na(ti$iso3) & !ti$iso3 %in% co$iso3, ]

attr(co, "source") <- attr(ti, "source") <-
  sprintf("Natural Earth 1:110m countries and 1:50m tiny-country points (public domain), via rnaturalearthdata %s", ne_version)
saveRDS(co, "inst/extdata/ne_countries110.rds", compress = "xz")
saveRDS(ti, "inst/extdata/ne_tiny50.rds", compress = "xz")
message(sprintf("countries: %d polygons (%d with ISO3); tiny: %d points; files %.0f KB and %.0f KB",
                nrow(co), sum(!is.na(co$iso3)), nrow(ti),
                file.size("inst/extdata/ne_countries110.rds") / 1024, file.size("inst/extdata/ne_tiny50.rds") / 1024))
