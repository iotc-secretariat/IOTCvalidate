library(IOTCvalidate)
options(openxlsx2.no_utils_zip = TRUE, openxlsx2.no_bsdtar = TRUE)

# A complete, entirely synthetic 1.1.0 submission. No network or CPC files.
wb <- openxlsx2::wb_workbook()
wb$add_worksheet("Metadata")
wb$add_worksheet("Data")
meta <- list(D4="3DA", G4="1.1.0", D12="2025-01-01", D13="2025-01-02",
             D18=2024, D19="AUS", D20="Australia", D25="FI", D28="Synthetic")
for (cell in names(meta)) wb$add_data("Metadata", meta[[cell]], dims=cell)
body <- c("Plastic", "Metal", "Length", "Width", "Height", "Mesh")
headers <- c("Vessel IOTC number", "Vessel name", "Vessel type", "Day of month",
             "Date_Time", "Latitude", "Longitude", "Present", "Identifier",
             "Position known", "Activity", "Identifier", "Type", "Activity",
             rep(body, 2), "Catch unit", "KG")
put <- function(cell, value) {
  wb$add_data("Data", value, dims=cell, col_names=FALSE)
  invisible(NULL)
}
put("B7", matrix(headers, nrow=1))
put("AC4", c("YFT", "RE", "NR"))
put("B8", rep("TEST001", 4))
put("C8", rep("Synthetic vessel", 4))
# Vessel type codes are padded to three characters in the current catalogue.
put("D8", rep("SP ", 4))
put("E8", rep(29, 4))
put("F8", sprintf("2024-02-29T%02d:00Z", 8:11))
put("G8", rep(-5, 4))
put("H8", c(60, 60.25, 60.5, 60.75))
put("I8", rep("TRUE", 4))
put("K8", rep("TRUE", 4))
put("R8", "NA")
put("AC8", c("0", "NA", "10", "12"))
save_book <- function() {
  path <- tempfile(fileext=".xlsx")
  wb$save(path)
  path
}
path <- save_book()
good <- validate_3da(path, report=FALSE)
stopifnot(good$complete, good$valid, is.null(good$report_path),
          nrow(good$speed)==3L, all(good$speed$status=="Pass"),
          nrow(good$positions)==4L, all(good$positions$inside))
dest <- tempfile()
index <- write_3da_report(good, dest)
csv <- function(dir, name) read.csv(file.path(dir, name), stringsAsFactors=FALSE)
stopifnot(file.exists(index), nrow(csv(dest,"corrections.csv"))==0L,
          nrow(csv(dest,"speed.csv"))==0L,
          inherits(try(write_3da_report(good, dest), silent=TRUE), "try-error"))

# Mix an ordinary leg, an excessive speed and a simultaneous position conflict.
put("H8", c(60, 60.25, 61.25, 0))
put("F11", "2024-02-29T10:00Z")
put("R9", "banana")
put("AC10", -1)
bad <- validate_3da(save_book())
dir <- dirname(bad$report_path)
fixes <- csv(dir, "corrections.csv")
legs <- csv(dir, "speed.csv")
stopifnot(bad$complete, !bad$valid, nrow(fixes)==5L,
          all(fixes$severity=="error"),
          identical(sort(fixes$cell), sort(paste0("Data!",c("G10","G11","G11","R9","AC10")))),
          fixes$cell[fixes$rule_id=="Data/CTX_POS_02"] %in% "Data!G11",
          sum(fixes$rule_id=="Data/CTX_POS_02")==1L,
          identical(legs$status, c("Over limit", "Time conflict")))
html <- readLines(bad$report_path, warn=FALSE)
stopifnot(any(grepl("positions/index.html",html,fixed=TRUE)),
          any(grepl("speed.html",html,fixed=TRUE)))
embedded <- function(file, prefix) {
  lines <- readLines(file.path(dir,file),warn=FALSE)
  line <- lines[startsWith(lines,prefix)]
  stopifnot(length(line)==1L)
  jsonlite::fromJSON(sub(";.*$", "", substring(line,nchar(prefix)+1L)))
}
points <- embedded("positions/index.html","const points=")
stopifnot(nrow(points)==4L, identical(as.integer(points[!as.logical(points[,4]),1]),11L),
          nrow(embedded("speed.html","const legs = "))==2L)

# A missing mandatory coordinate must not shift later pairs onto the wrong row.
put("G9", "NA")
for (col in c("I","K","P","U","AA")) put(paste0(col,8), "bad")
fixed <- validate_3da(save_book(), catch=FALSE)
cells <- csv(dirname(fixed$report_path),"corrections.csv")$cell
stopifnot(all(paste0("Data!",c("I8","K8","P8","U8","AA8","G9","G11")) %in% cells),
          !"Data!AC10" %in% cells,
          any(fixed$findings$rule_id=="Data/latitude/mandatory"),
          identical(as.integer(fixed$positions$row),c(8L,10L,11L)))
