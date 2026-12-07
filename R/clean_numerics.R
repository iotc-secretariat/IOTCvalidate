clean_numerics <- function(x, form = "3DA", version = "v1.0.0") {
  if (form == "3DA" && version == "v1.0.0") {
    numeric_cols <- c(
      "day_of_month",
      "latitude",
      "longitude",
      "df_raft_length",
      "df_raft_width",
      "df_raft_height",
      #"df_raft_meshsize",
      "df_tail_length",
      "df_tail_width",
      "df_tail_height"
      #"df_tail_meshsize"
    )
  } else {
    stop("No numeric column mapping for this form and version.",
         call. = FALSE)
  }

  clean_column <- function(column) {
    column <- gsub("\u00A0", "", as.character(column), fixed = TRUE)
    column <- trimws(column)
    column[column %in% c("", "NA", "N/A", "NULL", "NaN")] <- NA_character_

    is_plain_number <- grepl(
      "^-?[0-9]+(\\.[0-9]+)?([eE][+-]?[0-9]+)?$",
      column
    ) | is.na(column)

    bad_submitted_values <- unique(column[!is_plain_number])

    if (length(bad_submitted_values) > 0L) {
      stop(
        "Non-numeric values found in numeric columns: ",
        paste(bad_submitted_values, collapse = ", "),
        call. = FALSE
      )
    }

    as.numeric(column)
  }

  x <- copy(x)

  x[, (numeric_cols) := lapply(.SD, clean_column),
    .SDcols = numeric_cols]

  return(x)
}