library(IOTCvalidate)
# All six physical layouts, with and without catch validation.
options(openxlsx2.no_utils_zip = TRUE, openxlsx2.no_bsdtar = TRUE)
vessel <- c("Vessel IOTC number", "Vessel name")
prefix <- list(
  datetime = c(vessel, "Vessel type", "Day of month", "Date_Time"),
  monthly = c(vessel, "Day of month", "UTC time"),
  "year-month" = c(vessel, "Year", "Month", "Day of month", "UTC time"),
  "vessel-utc" = c("Day of month", "UTC time"),
  "vessel-datetime" = c("Day of month", "Date_Time", "Vessel Type"),
  current = c(vessel, "Vessel type", "Day of month", "Date_Time")
)
for (variant in names(prefix)) {
  legacy <- "UTC time" %in% prefix[[variant]]
  version <- if (variant == "current") "1.1.0" else "1.0.0"
  id <- if (startsWith(variant, "vessel-")) "3DA-update" else "3DA"
  body <- c("Plastic", "Metal", "Length", "Width", "Height", "Mesh",
            if (legacy) "Mesh size")
  header <- c(prefix[[variant]], "Latitude", "Longitude", "Present", "Identifier",
              "Position known", "Activity", "Identifier", "Type", "Activity",
              rep(body, 2L), "Catch unit", "KG")
  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet("Metadata")
  wb$add_worksheet("Data")
  wb$add_data("Metadata", "Example", dims = "D28")
  wb$add_data("Metadata", id, dims = "D4")
  wb$add_data("Metadata", version, dims = "G4")
  wb$add_data("Data", matrix(header, nrow = 1), dims = "B7", col_names = FALSE)
  last <- length(header) - 1L
  wb$add_data("Data", "bad", dims = paste0(openxlsx2::int2col(last), 8))
  wb$add_data("Data", "ignore", dims = paste0(openxlsx2::int2col(last + 2L), 8))
  if (legacy) {
    loc <- paste0(openxlsx2::int2col(match("UTC time", header) + 1L), 8)
    wb$add_data("Data", rep(as.POSIXct("1900-01-01 08:00:00", tz = "UTC"), 5), dims = loc)
  }
  first <- last + 2L
  put <- function(j, values) {
    wb$add_data("Data", matrix(values, ncol = 1L),
                dims = paste0(openxlsx2::int2col(j), 4), col_names = FALSE)
  }
  put(first, c("YFT", "RE", "NR", "KG", "0"))
  put(first + 1L, c("BAD_SPECIES", "BAD_FATE", "BAD_RAISING", "BAD_UNIT", "-2"))
  put(first + 2L, c("YFT", "RE", "NR", "KG", "NA"))
  put(first + 3L, c("YFT", "RE", "NR", "NA", NA_character_))
  put(53L, c(NA, NA, NA, NA, "abc"))
  wb$add_data("Metadata", 2024, dims = "D18")
  monthly <- variant %in% c("monthly", "vessel-utc", "vessel-datetime")
  if (monthly) wb$add_data("Metadata", 2, dims = "G18")
  target <- if (!legacy) "Date_Time" else if (variant == "year-month") "Year" else "Day of month"
  letter <- openxlsx2::int2col(match(target, header) + 1L)
  events <- switch(target,
    Date_Time = c("2024-02-29T12:00Z", "2023-02-28T12:00Z", "bad",
                  "2024-03-01T00:15+01:00", "2024-03-01T00:15Z"),
    Year = c("2024", "2023", "bad", "2024", "2024"),
    c("29", "30", "bad", "28", "32"))
  wb$add_data("Data", matrix(events, ncol = 1), dims = paste0(letter, 8), col_names = FALSE)
  # Out of order, one degree in one hour, followed by a simultaneous conflict.
  put_event <- function(key, values) {
    start <- paste0(openxlsx2::int2col(match(key, header) + 1L), 13)
    wb$add_data("Data", matrix(values, ncol = 1), dims = start, col_names = FALSE)
  }
  if (startsWith(variant, "vessel-")) {
    wb$add_data("Metadata", "TEST", dims = "G20")
  } else put_event("Vessel IOTC number", rep("TEST", 3))
  put_event("Latitude", c(0, 0, 0))
  put_event("Longitude", c(1, 0, 2))
  put_event("Day of month", c(8, 8, 8))
  if (variant == "year-month") {
    # F9, F11 and F12 are impossible. F8 is leap day and D10 is malformed.
    wb$add_data("Data", c(2, 2, 2, 4, 2), dims = "E8")
    wb$add_data("Data", c(29, 29, 31, 31, 31), dims = "F8")
    put_event("Year", rep(2024, 3))
    put_event("Month", rep(2, 3))
  }
  if (legacy) put_event("UTC time", c("09:00", "08:00", "09:00")) else
    put_event("Date_Time", paste0("2024-02-08T", c("09", "08", "09"), ":00Z"))
  file <- tempfile(fileext = ".xlsx")
  wb$save(file)
  x <- validate_3da(file, catch = FALSE)
  expected <- if (variant == "current") "iotc-3da" else paste0("iotc-3da-", variant)
  stopifnot(x$model$form$id == expected, x$model$form$version == version,
            x$complete, file.exists(x$report_path),
            !any(grepl("Data/utc_time", x$findings$rule_id)),
            any(x$findings$column == last, na.rm = TRUE),
            !any(x$findings$column > last, na.rm = TRUE))
  y <- validate_3da(file)
  stopifnot(y$complete, identical(y$metadata$catch_columns, c(first + 0:3, 53L)))
  fixes <- read.csv(file.path(dirname(y$report_path), "corrections.csv"))
  expected_rows <- if (variant == "vessel-datetime") c(9L, 12L) else 9L
  for (result in list(x, y)) {
    stopifnot(identical(result$speed$status, c("Over limit", "Time conflict")),
              result$speed$from_row[1] == 14, result$speed$to_row[1] == 13,
              abs(result$speed$speed_knots[1] - 60) < 0.2,
              is.na(result$speed$speed_knots[2]),
              sum(result$findings$rule_id == "Data/CTX_SPEED_01") == 2,
              file.exists(file.path(dirname(result$report_path), "speed.html")))
    if (variant == "year-month") {
      dates <- subset(result$findings, rule_id == "Data/CTX_CALENDAR_01")
      stopifnot(identical(as.integer(dates$row), c(9L, 11L, 12L)),
                all(dates$column == 6L), all(dates$severity == "error"))
    }
    pos <- subset(result$findings, rule_id == "Data/CTX_POS_02")
    stopifnot(identical(as.integer(pos$row), 13:15), all(pos$severity == "error"),
              all(pos$column == match("Latitude", header) + 1L))
    check <- result$execution$rule_id == "Data/CTX_DATE_02"
    findings <- subset(result$findings, rule_id == "Data/CTX_DATE_02")
    stopifnot(sum(check) == 1, result$execution$status[check] == "completed",
              identical(as.integer(findings$row), expected_rows),
              all(findings$severity == "error"))
  }
  stopifnot(all(paste0("Data!", letter, expected_rows) %in%
                fixes$cell[fixes$rule_id == "Data/CTX_DATE_02"]))
  addresses <- function(j) paste0("Data!", openxlsx2::int2col(j), 4:8)
  stopifnot(!any(addresses(first) %in% fixes$cell),
            all(addresses(first + 1L) %in% fixes$cell),
            !any(addresses(first + 2L) %in% fixes$cell),
            addresses(first + 3L)[4L] %in% fixes$cell,
            !addresses(first + 3L)[5L] %in% fixes$cell,
            all(addresses(53L) %in% fixes$cell))
  cat(variant, "OK\n")
}

# Open water, Atlantic, outer limits, southern step and inland Madagascar.
inside <- getFromNamespace("inside_iotc", "IOTCvalidate")
stopifnot(identical(inside(
  c(55, 0, 20, 19.99, 40, 40, 90, 90, 90, 150, 151, 47, 80),
  c(-5, 0, -40, -40, -45, -45.01, -50, -55, -55.01, -45, -45, -20, -50)),
  c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE)))
