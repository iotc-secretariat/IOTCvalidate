# Several circulated workbooks share G4. Match the full fixed header before
# applying positional rules. Never infer a layout from the reporting country.
layout_3da <- function(wb) {
  meta <- wb[["Metadata"]]
  data <- wb[["Data"]]
  if (is.null(meta) || nrow(meta) < 4L || ncol(meta) < 7L)
    stop("Cannot read Metadata!D4 and G4.", call. = FALSE)
  id <- as.character(meta[[4L]][[4L]])
  version <- as.character(meta[[7L]][[4L]])
  if (!id %in% c("3DA", "3DA-update") || !version %in% c("1.0.0", "1.1.0"))
    stop("Expected 3DA 1.0.0 or 1.1.0, found ", id, " ", version, ".", call. = FALSE)
  if (is.null(data) || nrow(data) < 7L || ncol(data) < 2L)
    stop("Missing Data header in row 7.", call. = FALSE)
  header <- vapply(data, function(x) as.character(x[[7L]]), "", USE.NAMES = FALSE)
  normal <- function(x) gsub("[^a-z0-9]", "", tolower(x))
  vessel <- c("Vessel IOTC number", "Vessel name")
  event <- c("Latitude", "Longitude", "Present", "Identifier", "Position known",
             "Activity", "Identifier", "Type", "Activity")
  body <- c("Plastic", "Metal", "Length", "Width", "Height", "Mesh")
  current <- c(event, rep(body, 2L))
  legacy <- c(event, rep(c(body, "Mesh size"), 2L))
  standard <- c(vessel, "Vessel type", "Day of month", "Date_Time", current)
  layouts <- if (version == "1.1.0") list("iotc-3da" = standard) else list(
    "iotc-3da-datetime" = standard,
    "iotc-3da-monthly" = c(vessel, "Day of month", "UTC time", legacy),
    "iotc-3da-year-month" = c(vessel, "Year", "Month", "Day of month", "UTC time", legacy),
    "iotc-3da-vessel-utc" = c("Day of month", "UTC time", legacy),
    "iotc-3da-vessel-datetime" = c("Day of month", "Date_Time", "Vessel type", current)
  )
  match_header <- function(x) identical(normal(header[1L + seq_along(x)]), normal(x))
  name <- names(layouts)[vapply(layouts, match_header, logical(1))]
  if (length(name) != 1L || (id == "3DA-update" && !startsWith(name, "iotc-3da-vessel-")))
    stop("Unrecognised 3DA ", version, " layout. Check Data row 7.", call. = FALSE)
  list(name = name, version = version, width = length(layouts[[name]]) + 1L)
}

prepare_3da <- function(wb, model, width) {
  fields <- form.model::get_form_fields(model, "Data")
  stopifnot(length(fields) == width)
  wb$Data <- wb$Data[, seq_len(width), drop = FALSE]
  time <- match("Data.utc_time", names(fields))
  if (!is.na(time)) {
    wb$Data[[time]] <- lapply(wb$Data[[time]], function(x) {
      if (inherits(x, "POSIXt")) format(x, "%H:%M:%S", tz = "UTC") else x
    })
  }
  wb
}

# Only Data body cells use the literal NA marker. Explicit codes take priority.
na_strings_3da <- function(field, references) {
  if (field$sheet != "Data" || "NA" %in% field$enum) return(character())
  ref <- field$reference
  if (!is.null(ref)) {
    key <- paste(ref$catalogue, ref$table, ref$lookup, sep = "/")
    if ("NA" %in% references[[key]]$values) return(character())
  }
  "NA"
}

#' Validate Form 3DA versions 1.0.0 and 1.1.0
#'
#' Checks Metadata and the fixed Data columns selected from row 7. Catch
#' columns use rows 4 to 7 for species, fate, raising and unit codes.
#' Amounts from row 8 are optional non-negative numbers. Blank quantities
#' and the text "NA" are treated as missing, distinct from zero.
#' Event timestamps are compared in UTC with the reporting year and, where
#' present, month. Separate event years are compared with Metadata!D18.
#' Day-only layouts check that the day exists in the reporting month.
#' Consecutive usable positions per vessel are checked in UTC. Speeds over
#' 26 knots and conflicting simultaneous positions are errors. The speed
#' table includes passing legs. Invalid inputs cannot form a leg.
#' @param path Path to a completed Excel workbook.
#' @param report Write an offline HTML report and corrections CSV by default.
#' @param directory Optional new or empty folder. Defaults to a unique folder
#'   under output alongside the workbook.
#' @param catch Include catch headers and quantities. Set FALSE for fixed fields only.
#' @return The validation result with report_path when written.
#' @export
validate_3da <- function(path, report = TRUE, directory = NULL, catch = TRUE) {
  root <- system.file(package = "IOTCvalidate", mustWork = TRUE)
  wb <- form.validation::read_workbook_cells(path)
  layout <- layout_3da(wb)
  model <- read_iotc_model(root, layout$name, layout$version)
  if (!is.logical(catch) || length(catch) != 1L || is.na(catch))
    stop("catch must be TRUE or FALSE.", call. = FALSE)
  cols <- if (catch) catch_columns_3da(wb$Data, layout$width) else integer()
  evidence <- new.env(parent = emptyenv())
  plan <- form.validation::load_named_validation_plan(
    layout$name, file.path(root, "rules", layout$version), model = model,
    checks = list(rule_content_CTX_DATE_02 = rule_content_CTX_DATE_02,
                  rule_content_CTX_CALENDAR_01 = rule_content_CTX_CALENDAR_01,
                  rule_content_CTX_POS_02 = function(inputs, context, settings)
                    rule_content_CTX_POS_02(inputs, context, settings, evidence),
                  rule_content_CTX_SPEED_01 = speed_check_3da(evidence))
  )
  if (length(cols)) {
    # Regenerate the column checks for this width, retaining the YAML callbacks.
    business <- Filter(function(rule) identical(rule$kind, "custom"), plan$rules)
    model <- extend_3da(model, cols)
    headers <- catch_rules_3da(wb$Data, cols, references_3da(headers = TRUE))
    plan <- form.validation::create_validation_plan(model, rules = c(business, headers))
  }
  wb <- prepare_3da(wb, model, max(layout$width, cols))
  refs <- references_3da()
  result <- form.validation::validate_workbook(
    path, plan, references = refs, reader = function(path, timed) wb,
    prepare_data = function(data, model) {
      form.validation::convert_form_field_values(
        data, model, na_strings = function(field) {
          na_strings_3da(field, refs)
        }
      )
    },
    source = basename(path)
  )
  result$positions <- evidence$positions
  result$speed <- evidence$legs
  result$metadata$max_speed_knots <- evidence$limit
  result$metadata$catch_enabled <- catch
  result$metadata$catch_columns <- cols
  if (isTRUE(report)) {
    if (is.null(directory)) {
      prefix <- paste0(tools::file_path_sans_ext(basename(path)), "-",
                       format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-")
      directory <- tempfile(prefix, tmpdir = file.path(dirname(path), "output"))
    }
    result$report_path <- write_3da_report(result, directory)
    message("Form 3DA report: ", result$report_path)
  }
  result
}
