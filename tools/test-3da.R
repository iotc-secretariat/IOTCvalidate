# Rscript tools/test-3da.R path/to/Form-3DA.xlsx (requires openxlsx2)
files <- commandArgs(trailingOnly = TRUE)
stopifnot(length(files) == 1L)
options(openxlsx2.no_utils_zip=TRUE,openxlsx2.no_bsdtar=TRUE)
library(IOTCvalidate)
wb <- openxlsx2::wb_load(files[1])
for (col in c(9, 11, 16, 21, 27, 29)) {
  value <- if (col == 9) "UNK" else if (col == 11 || col == 16) "NAV" else "bad"
  wb$add_data("Data", value, dims = paste0(openxlsx2::int2col(col), 8))
}
tmp <- tempfile(fileext = ".xlsx")
wb$save(tmp)
z <- validate_3da(tmp, catch = FALSE)
print(head(z$findings[,c("rule_id","row","column")],12))
stopifnot(all(c(9,11,16,21,27) %in% subset(z$findings,row==8)$column),
          !any(z$findings$column > 27, na.rm=TRUE))

stopifnot(file.exists(z$report_path))
fixes <- read.csv(file.path(dirname(z$report_path), "corrections.csv"))
stopifnot(all(paste0("Data!", c("I8", "K8", "P8", "U8", "AA8")) %in% fixes$cell),
          !"Data!AC8" %in% fixes$cell)
