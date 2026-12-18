write_speed_3da <- function(result, directory, root) {
  legs <- result$speed
  if (is.null(legs)) return(NULL)
  limit <- result$metadata$max_speed_knots
  total <- nrow(legs)
  exceeded <- sum(legs$status == "Over limit")
  conflicts <- sum(legs$status == "Time conflict")
  legs <- legs[legs$status %in% c("Over limit", "Time conflict"), , drop = FALSE]
  errors <- nrow(legs)
  summary <- sprintf("%d legs checked | %d over %g knots | %d time conflicts",
                     total, exceeded, limit, conflicts)
  for (key in c("from_utc", "to_utc"))
    legs[[key]] <- format(legs[[key]], "%Y-%m-%d %H:%M:%S", tz = "UTC")
  csv <- legs
  csv$vessel <- sub("^([[:space:]]*[=+@-])", "'\\1", csv$vessel)
  utils::write.csv(csv, file.path(directory, "speed.csv"), row.names = FALSE,
                   na = "", fileEncoding = "UTF-8")
  # Escape markup before embedding submitted vessel identifiers in a script.
  data <- jsonlite::toJSON(legs, dataframe = "values", digits = NA, na = "null")
  data <- gsub("<", "\\u003c", data, fixed = TRUE)
  page <- readLines(file.path(root, "report", "speed.html"), encoding = "UTF-8")
  page[page == "<!-- summary -->"] <- paste0("<p>", summary, "</p>")
  page[page == "<!-- legs -->"] <- paste0("const legs = ", data, ";")
  writeLines(enc2utf8(page), file.path(directory, "speed.html"), useBytes = TRUE)
  count <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0(
    '<a id="speed-link" class="overview-card evidence-report-link" href="speed.html">',
    '<span>Vessel speed</span><strong>', count(errors), if (errors == 1L) ' error' else ' errors',
    '</strong><small class="overview-action"><span>Open report</span>',
    '<span aria-hidden="true">&rarr;</span></small>',
    '<small>', count(exceeded), sprintf(' over %g knots', limit), ' &middot; ',
    count(conflicts), if (conflicts == 1L) ' time conflict' else ' time conflicts',
    '</small></a>'
  )
}
