# geoflow 1.3.0 asks Zenodo for size = 1000, which it refuses above 100 (HTTP 400).
f <- file.path(find.package("geoflow"), "actions", "zen4R_deposit_record.R")
x <- readLines(f, warn = FALSE)
if (any(grepl("size = 1000L", x, fixed = TRUE))) {
  writeLines(gsub("size = 1000L", "size = 100L", x, fixed = TRUE), f)
  message("[patch] zen4R_deposit_record.R : size 1000 -> 100")
} else {
  message("[patch] zen4R_deposit_record.R : size already patched or line not found")
}
