# Align prepared values with their physical rows. Metadata applies to all rows.
speed_values <- function(field, rows) {
  if (!length(field$eligible)) return(rep(NA, length(rows)))
  if (field$sheet == "Metadata") return(rep(field$values[1L], length(rows)))
  field$values[match(rows, field$rows[field$eligible])]
}

speed_times <- function(inputs, rows) {
  if (!is.null(inputs$datetime))
    return(as.POSIXct(as.numeric(speed_values(inputs$datetime, rows)),
                      origin = "1970-01-01", tz = "UTC"))
  year <- speed_values(inputs$year, rows)
  month <- speed_values(inputs$month, rows)
  day <- speed_values(inputs$day, rows)
  clock <- as.character(speed_values(inputs$time, rows))
  valid <- year %in% 1000:9999 & month %in% 1:12 & day %in% 1:31 &
    grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9](:[0-5][0-9])?$", clock)
  clock <- sub("^([0-9]{1,2}:[0-9]{2})$", "\\1:00", clock)
  stamp <- rep(NA_character_, length(rows))
  stamp[valid] <- sprintf("%04d-%02d-%02d %s", year[valid], month[valid],
                          day[valid], clock[valid])
  as.POSIXct(strptime(stamp, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}

speed_status <- function(knots, hours, metres, limit) {
  ifelse(hours == 0, ifelse(metres > 0, "Time conflict", "Same position"),
         ifelse(knots > limit, "Over limit", "Pass"))
}

speed_legs_3da <- function(inputs, limit) {
  rows <- inputs$latitude$rows
  vessel <- trimws(as.character(speed_values(inputs$vessel, rows)))
  time <- speed_times(inputs, rows)
  lat <- as.numeric(speed_values(inputs$latitude, rows))
  lon <- as.numeric(speed_values(inputs$longitude, rows))
  ok <- !is.na(vessel) & nzchar(vessel) & is.finite(time) &
    abs(lat) <= 90 & abs(lon) <= 180
  idx <- which(ok)
  idx <- idx[order(vessel[idx], time[idx], rows[idx])]
  a <- utils::head(idx, -1L)
  b <- utils::tail(idx, -1L)
  same <- vessel[a] == vessel[b]
  a <- a[same]
  b <- b[same]
  hours <- as.numeric(difftime(time[b], time[a], units = "hours"))
  points <- function(i) sf::st_as_sf(data.frame(x = lon[i], y = lat[i]),
                                     coords = c("x", "y"), crs = 4326)
  metres <- if (length(a)) {
    as.numeric(sf::st_distance(points(a), points(b), by_element = TRUE))
  } else numeric()
  knots <- metres / 1852 / replace(hours, hours == 0, NA_real_)
  data.frame(vessel = vessel[b], from_row = rows[a], to_row = rows[b],
             from_utc = time[a], to_utc = time[b], distance_nm = metres / 1852,
             elapsed_hours = hours, speed_knots = knots,
             status = speed_status(knots, hours, metres, limit))
}

# Capture the evidence for this run without repeating the distance calculation.
speed_check_3da <- function(evidence) {
  force(evidence)
  function(inputs, context, settings) {
    limit <- settings$max_speed_knots
    stopifnot(is.numeric(limit), length(limit) == 1L, is.finite(limit), limit > 0)
    evidence$limit <- limit
    legs <- speed_legs_3da(inputs, limit)
    evidence$legs <- legs
    bad <- legs$status %in% c("Over limit", "Time conflict")
    if (!any(bad)) return(NULL)
    x <- legs[bad, ]
    message <- ifelse(x$status == "Time conflict",
      sprintf("Different positions at the same UTC time as row %d.", x$from_row),
      sprintf("Implied speed from row %d exceeds %g knots (%.3f NM in %.4f h).",
              x$from_row, limit, x$distance_nm, x$elapsed_hours))
    form.validation::create_validation_findings(
      message, row = x$to_row, sheet = "Data", field = inputs$latitude$field,
      column = inputs$latitude$column, value = as.list(x$speed_knots),
      expected = list(paste("At most", limit, "knots"))
    )
  }
}
