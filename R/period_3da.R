# Use the engine's typed cell positions. Missing and malformed values already
# have field-level findings and must not generate additional period errors.
rule_content_CTX_DATE_02 <- function(inputs, context, settings) {
  year <- inputs$reporting_year$values
  if (length(year) != 1L || !year %in% 1000:9999) return(NULL)
  month <- inputs$reporting_month$values
  monthly <- length(month) == 1L && month %in% 1:12

  if (!is.null(inputs$date_time)) {
    field <- inputs$date_time
    if (!length(field$eligible)) return(NULL)
    event <- as.POSIXlt(field$values, origin = "1970-01-01", tz = "UTC")
    mismatch <- event$year + 1900L != year
    if (monthly) mismatch <- mismatch | event$mon + 1L != month
    expected <- if (monthly) sprintf("%04d-%02d", year, month) else as.character(year)
    message <- paste0("UTC event date falls outside ", expected,
                      if (monthly) " (Metadata!D18 and G18)." else " (Metadata!D18).")
  } else if (!is.null(inputs$year)) {
    field <- inputs$year
    mismatch <- field$values %in% 1000:9999 & field$values != year
    expected <- as.character(year)
    message <- paste0("Event year differs from ", year, " in Metadata!D18.")
  } else {
    # With no independent event date, only calendar membership is testable.
    if (!monthly) return(NULL)
    field <- inputs$day_of_month
    leap <- year %% 4 == 0 && (year %% 100 != 0 || year %% 400 == 0)
    days <- c(31, 28 + leap, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[month]
    mismatch <- field$values %in% 1:31 & field$values > days
    expected <- paste0("1-", days)
    message <- sprintf("%04d-%02d has only %d days (Metadata!D18 and G18).", year, month, days)
  }
  bad <- field$eligible[which(mismatch)]
  if (!length(bad)) return(NULL)
  form.validation::create_validation_findings(
    message, row = field$rows[bad], sheet = field$sheet, field = field$field,
    column = field$column, value = field$original[bad], expected = list(expected)
  )
}

# Check the three event cells independently of the reporting year in Metadata.
rule_content_CTX_CALENDAR_01 <- function(inputs, context, settings) {
  day <- inputs$day
  rows <- day$rows[day$eligible]
  if (!length(rows)) return(NULL)
  aligned <- function(field) field$values[match(rows, field$rows[field$eligible])]
  year <- aligned(inputs$year)
  month <- aligned(inputs$month)
  ok <- year %in% 1000:9999 & month %in% 1:12 & day$values %in% 1:31
  if (!any(ok)) return(NULL)
  year <- year[ok]
  month <- month[ok]
  leap <- year %% 4 == 0 & (year %% 100 != 0 | year %% 400 == 0)
  days <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[month] +
    (month == 2 & leap)
  bad <- day$values[ok] > days
  if (!any(bad)) return(NULL)
  i <- day$eligible[ok][bad]
  form.validation::create_validation_findings(
    sprintf("%04d-%02d has only %d days.", year[bad], month[bad], days[bad]),
    row = day$rows[i], sheet = day$sheet, field = day$field, column = day$column,
    value = day$original[i], expected = as.list(paste0("1-", days[bad]))
  )
}
