# NUALLIO is a marine polygon, including coastline exclusions. See tools/build-area.R.
# Use GEOS in the same longitude/latitude plane as the source. This keeps
# constant-latitude limits straight without changing the global sf_use_s2 setting.
inside_iotc <- function(lon, lat) {
  path <- system.file("iotc-area.rds", package = "IOTCvalidate", mustWork = TRUE)
  area <- sf::st_as_sfc(structure(list(readRDS(path)), class = "WKB"))
  points <- sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"))
  lengths(sf::st_intersects(points, area)) > 0L
}

rule_content_CTX_POS_02 <- function(inputs, context, settings, evidence) {
  lat <- inputs$latitude
  lon <- inputs$longitude
  # Eligibility can differ between fields. Pair only matching Excel rows.
  rows <- lat$rows[lat$eligible]
  j <- match(rows, lon$rows[lon$eligible])
  y <- as.numeric(lat$values)
  x <- as.numeric(lon$values[j])
  ok <- which(is.finite(x) & is.finite(y) & abs(x) <= 180 & abs(y) <= 90)
  if (!length(ok)) return(NULL)
  inside <- inside_iotc(x[ok], y[ok])
  evidence$positions <- data.frame(row = rows[ok], lon = x[ok], lat = y[ok], inside = inside)
  bad <- ok[!inside]
  if (!length(bad)) return(NULL)
  form.validation::create_validation_findings(
    sprintf("Position outside the IOTC marine area. Check both %s%d and %s%d.",
            excel_column(lat$column), rows[bad], excel_column(lon$column), rows[bad]),
    sheet = "Data", row = rows[bad], field = lat$field, column = lat$column,
    value = as.list(sprintf("Lat %g, lon %g", y[bad], x[bad])),
    expected = list("Position within the IOTC area of competence")
  )
}
