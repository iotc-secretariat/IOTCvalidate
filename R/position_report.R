# Only numerical coordinates, Excel row numbers and rule outcomes enter the map.
write_positions_3da <- function(result, directory, root) {
  p <- result$positions
  if (is.null(p) || !nrow(p)) return(NULL)
  area <- sf::st_as_sfc(structure(list(readRDS(file.path(root, "iotc-area.rds"))), class = "WKB"))
  rings <- do.call(c, unclass(area[[1]]))
  page <- readLines(file.path(root, "report", "positions.html"), encoding = "UTF-8")
  page[page == "<!-- data -->"] <- paste0(
    "const points=", jsonlite::toJSON(p, dataframe = "values", digits = NA),
    ";const rings=", jsonlite::toJSON(rings, digits = 7),
    ";const land=", readLines(file.path(root, "report", "land.json")), ";")
  dest <- file.path(directory, "positions")
  dir.create(dest)
  writeLines(enc2utf8(page), file.path(dest, "index.html"), useBytes = TRUE)
  count <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0(
    '<div id="position-links" class="overview-cards evidence-report-links" ',
    'style="grid-template-columns:repeat(auto-fill,minmax(min(100%,15rem),1fr))">',
    '<a class="overview-card evidence-report-link" href="positions/index.html">',
    '<span>Position map</span><strong>', count(sum(!p$inside)), ' outside</strong>',
    '<small class="overview-action"><span>Open map</span><span aria-hidden="true">&rarr;</span></small>',
    '<small>', count(nrow(p)), ' positions checked</small></a></div>')
}
