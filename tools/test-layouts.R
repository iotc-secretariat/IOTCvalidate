# Run with the package loaded. Only synthetic workbooks are used.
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
    wb$add_data("Data", as.POSIXct("1900-01-01 08:00:00", tz = "UTC"), dims = loc)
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
  addresses <- function(j) paste0("Data!", openxlsx2::int2col(j), 4:8)
  stopifnot(!any(addresses(first) %in% fixes$cell),
            all(addresses(first + 1L) %in% fixes$cell),
            !any(addresses(first + 2L) %in% fixes$cell),
            addresses(first + 3L)[4L] %in% fixes$cell,
            !addresses(first + 3L)[5L] %in% fixes$cell,
            all(addresses(53L) %in% fixes$cell))
  cat(variant, "OK\n")
}
