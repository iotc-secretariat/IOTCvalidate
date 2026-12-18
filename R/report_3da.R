# Preserve field identifiers and numeric coordinates in the validation result.
format_3da_details <- function(details, version) {
  field <- details$field_label
  field[which(details$rule_id == "Data/CTX_SPEED_01")] <- "Implied vessel speed (knots)"
  known <- !is.na(field)
  label <- gsub("_", " ", field, fixed = TRUE)
  label <- sub("^LO ", "Liaison officer ", label)
  label <- sub("^org ", "Organisation ", label)
  label <- sub("^df ", "dFOB ", label)
  label <- sub("^buoy id$", "Buoy identifier", label)
  label <- sub("^dFOB id$", "dFOB identifier", label)
  label <- sub("^buoy position$", "Buoy position known", label)
  label <- sub("^column A spacer$", "Blank column A", label)
  upper <- known & !startsWith(label, "dFOB")
  substr(label[upper], 1L, 1L) <- toupper(substr(label[upper], 1L, 1L))
  column <- excel_column(details$column)
  label[which(startsWith(field, "catch_"))] <- "Catch quantity"
  header <- which(details$rule_id %in% paste0("Data/catch_", c("species", "fate", "raising", "unit")))
  label[header] <- sub("Data/catch_", "Catch ", details$rule_id[header], fixed = TRUE)
  cell <- !is.na(column) & !is.na(details$row)
  prefix <- ifelse(details$sheet == "Metadata" & cell,
                   paste0(column, details$row), column)
  prefix[header] <- paste0(column[header], details$row[header])
  show <- known & !is.na(prefix)
  label[show] <- paste(prefix[show], label[show], sep = " - ")
  details$field_label <- label

  hints <- c(
    "Metadata/reporting_entity/reference" = "Enter a current IOTC CPC code.",
    "Metadata/flag_state/reference" = "Enter the English country name from the IOTC country list.",
    "Data/buoy_present/reference" = "Select TRUE, FALSE or NAP.",
    "Data/buoy_position/reference" = "Select TRUE, FALSE or NAP."
  )
  if (version == "1.0.0")
    hints["Metadata/flag_state/reference"] <- "Enter the IOTC country code for the vessel flag."
  hint <- unname(hints[details$rule_id])
  material <- grepl("^Data/df_(raft|tail)_(plastic|metal)/reference$", details$rule_id)
  hint[material] <- "Select TRUE, FALSE, UNK or NAP."
  mesh <- grepl("^Data/df_(raft|tail)_mesh/enum$", details$rule_id)
  hint[mesh & grepl("<7cm", details$message, fixed = TRUE)] <- "Enter <7cm, >7cm or Nap."
  use <- which(details$kind == "validation" & !is.na(hint))
  details$message[use] <- hint[use]
  details
}

#' Write an offline Form 3DA validation report
#'
#' Keep the HTML pages together. The corrections CSV lists errors and warnings.
#' Incomplete or failed checks appear separately in the HTML report.
#' @param result A result from [validate_3da()].
#' @param directory New or empty report directory.
#' @return The absolute path of index.html, invisibly.
#' @export
write_3da_report <- function(result, directory) {
  root <- system.file(package = "IOTCvalidate", mustWork = TRUE)
  version <- result$model$form$version
  name <- result$model$form$id
  if (!version %in% c("1.0.0", "1.1.0") || !grepl("^iotc-3da(-[a-z-]+)?$", name))
    stop("Expected a Form 3DA validation result.", call. = FALSE)
  model <- read_iotc_model(root, name, version)
  cols <- result$metadata$catch_columns
  model <- extend_3da(model, cols)
  report <- form.validation::prepare_validation_report_data(result, model)
  details <- format_3da_details(report$tables$details, version)
  report$tables$details <- details
  if (!is.character(directory) || length(directory) != 1L ||
      is.na(directory) || !nzchar(directory))
    stop("Supply a report directory.", call. = FALSE)
  if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE))
    stop("Cannot create report directory: ", directory, call. = FALSE)
  if (length(list.files(directory, all.files = TRUE, no.. = TRUE)))
    stop("Choose an empty report directory: ", directory, call. = FALSE)

  included <- isTRUE(result$metadata$catch_enabled)
  scope <- if (!included) "Fixed fields only. Review catch manually." else if (!length(cols))
    "No populated catch columns found." else
    sprintf("Catch columns: %d. Rows 4-7 contain codes. Quantities start at row 8.", length(cols))
  scope <- paste("Scope: Metadata and Data.", scope,
                 "Event dates are checked against the reporting period. Vessel register checks are excluded.")
  if (identical(result$status, "failed") && nrow(report$execution))
    scope <- paste(report$execution$message[[1L]], scope)

  path <- form.validation::write_validation_report(
    report, file.path(directory, "index.html"),
    title = paste("IOTC | Form 3DA |", version, "|", basename(result$source)),
    author = scope,
    stylesheet = file.path(root, "report", "3da.css"), standalone = TRUE
  )
  evidence <- c(write_speed_3da(result, directory, root),
                write_positions_3da(result, directory, root))
  add_report_pager(path, file.path(root, "report", "pagination.js"), evidence)
  fixes <- details[details$kind == "validation" &
                   details$severity %in% c("error", "warning"), , drop = FALSE]
  col <- excel_column(fixes$column)
  address <- ifelse(is.na(col) | is.na(fixes$row) | is.na(fixes$sheet), "",
                    paste0(fixes$sheet, "!", col, fixes$row))
  out <- data.frame(cell = address, fixes[c("sheet", "field_label", "severity",
                                           "value", "message", "rule_id")])
  # Prevent workbook text from becoming a formula when the CSV opens in Excel.
  out[] <- lapply(out, function(x) sub("^([[:space:]]*[=+@-])", "'\\1", x))
  utils::write.csv(out, file.path(directory, "corrections.csv"), row.names = FALSE,
                   na = "", fileEncoding = "UTF-8")
  invisible(path)
}

# Standalone reports embed the data. Only rewrite the short closing fragment
# so a large CSV is never read back into R or re-encoded.
add_report_pager <- function(path, script, evidence) {
  js <- readLines(script, warn = FALSE, encoding = "UTF-8")
  con <- file(path, "r+b")
  on.exit(close(con))
  offset <- max(0, file.size(path) - 512)
  seek(con, offset, rw = "read")
  tail_bytes <- readBin(con, "raw", n = 512L)
  pos <- grepRaw("</body>", tail_bytes, fixed = TRUE)
  if (!length(pos)) {
    warning("Report footer not recognised. Only the original pagination is available.")
    return(invisible(NULL))
  }
  code <- paste(c(evidence, "<script>", js,
    "const speed = document.getElementById('speed-link');",
    "if (speed) {",
    "  (document.querySelector('#report-overview .evidence-report-links') || document.querySelector('#report-overview'))?.append(speed);",
    "}",
    "const mapRow = document.getElementById('position-links');",
    "if (mapRow) document.querySelector('#report-overview')?.append(mapRow);",
    "</script>", ""), collapse = "\n")
  seek(con, offset + pos - 1L, rw = "write")
  writeBin(c(charToRaw(code), tail_bytes[pos:length(tail_bytes)]), con)
  invisible(NULL)
}
