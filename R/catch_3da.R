# Vectorised Excel column labels, including columns beyond AZ.
excel_column <- function(i) {
  i <- as.integer(i)
  out <- rep(NA_character_, length(i))
  out[which(i > 0L)] <- ""
  while (length(k <- which(i > 0L))) {
    out[k] <- paste0(LETTERS[(i[k] - 1L) %% 26L + 1L], out[k])
    i[k] <- (i[k] - 1L) %/% 26L
  }
  out
}

# The first column after the event block holds labels, not amounts.
# Do not drop empty columns between two used columns.
catch_columns_3da <- function(data, width) {
  if (ncol(data) <= width + 1L) return(integer())
  cols <- seq.int(width + 2L, ncol(data))
  used <- vapply(data[cols], function(x) {
    values <- unlist(x[-(1:3)], use.names = FALSE)
    any(!is.na(values) & nzchar(trimws(as.character(values))))
  }, logical(1))
  unname(cols[used])
}

extend_3da <- function(model, cols) {
  if (!length(cols)) return(model)
  fields <- model$sheets$Data$fields
  extra <- seq.int(length(fields) + 1L, max(cols))
  additions <- lapply(extra %in% cols, function(active) {
    if (active) list(type = "number", minimum = 0) else list(type = "string")
  })
  names(additions) <- paste0(ifelse(extra %in% cols, "catch_", "spacer_"),
                             excel_column(extra))
  model$sheets$Data$fields <- c(fields, additions)
  model
}

# Header cells precede the table start. Inspect them before numeric conversion.
check_header_3da <- function(inputs, context, settings) {
  values <- settings$values
  missing <- is.na(values) | !nzchar(trimws(values))
  bad <- which(missing | !toupper(values) %in% toupper(settings$codes))
  if (!length(bad)) return(NULL)
  columns <- settings$cols[bad]
  form.validation::create_validation_findings(
    message = paste(ifelse(missing[bad], "Missing", "Invalid"), settings$label, "code."),
    sheet = "Data", field = paste0("Data.catch_", excel_column(columns)),
    row = rep(settings$row, length(bad)), column = columns,
    value = as.list(values[bad])
  )
}

catch_rules_3da <- function(data, cols, references) {
  labels <- c("species", "fate", "raising", "unit")
  lapply(seq_along(labels), function(i) {
    row <- i + 3L
    values <- vapply(cols, function(j) {
      x <- data[[j]][[row]]
      if (!length(x) || is.na(x)) NA_character_ else as.character(x)
    }, character(1))
    form.validation::create_validation_rule(
      paste0("Data/catch_", labels[i]), check_header_3da,
      description = paste("Check catch", labels[i], "codes in row", row),
      parameters = list(row = row, cols = cols, label = labels[i],
                        values = values, codes = references[[labels[i]]]$values)
    )
  })
}
