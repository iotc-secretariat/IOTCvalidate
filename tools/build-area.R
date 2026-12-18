# Maintainer only. Source: Secretariat iotc.core.gis.wkt 0.2.1, NUALLIO
# a238276fb119081580248809aa2298b5ea77c8d0. Check redistribution before release.
# https://iotc.org/about-iotc/competence and IOTC reporting guide, Annex A map.
env <- new.env()
utils::data("FISHING_GROUNDS_ALL", package = "iotc.core.gis.wkt", envir = env)
x <- env$FISHING_GROUNDS_ALL
wkt <- x$WKT[x$CODE == "NUALLIO"]
stopifnot(length(wkt) == 1L)
# Straight parallels and meridians in longitude/latitude degrees. Repair with GEOS.
area <- sf::st_as_sfc(wkt)
stopifnot(inherits(area[[1]], "MULTIPOLYGON"))
for (i in seq_along(area[[1]])) for (j in seq_along(area[[1]][[i]])) {
  ring <- area[[1]][[i]][[j]]
  lon <- ring[, 1]
  lat <- ring[, 2]
  # Restore nominal offshore limits from the slightly inset source vertices.
  ring[lon <= 80 & abs(lat + 45) < 0.0012, 2] <- -45
  ring[lon >= 80 & abs(lat + 55) < 0.0012, 2] <- -55
  ring[lat < -44 & abs(lon - 80) < 1e-8, 1] <- 80
  ring[abs(lon - 20) < 0.0001, 1] <- 20
  ring[abs(lon - 150) < 0.0001, 1] <- 150
  area[[1]][[i]][[j]] <- ring
}
area <- sf::st_make_valid(sf::st_sfc(area[[1]]), geos_method = "valid_linework")
if (inherits(area[[1]], "GEOMETRYCOLLECTION"))
  area <- sf::st_collection_extract(area, "POLYGON")
stopifnot(length(area) == 1L, as.numeric(sf::st_area(area)) > 5700)
stopifnot(sf::st_is_valid(area), !sf::st_is_empty(area),
          inherits(area[[1]], "MULTIPOLYGON"))
probe <- sf::st_as_sf(data.frame(x=c(55, 47, 40, 90), y=c(-5, -20, -45, -55)), coords=1:2)
stopifnot(identical(lengths(sf::st_intersects(probe, area)) > 0L, c(TRUE,FALSE,TRUE,TRUE)))
saveRDS(sf::st_as_binary(area)[[1]], "inst/iotc-area.rds", version=2, compress="xz")
