# Run from the repository root with Rscript --vanilla run.R
options(stringsAsFactors = FALSE, digits = 15, warn = 1)
invisible(Sys.setlocale("LC_COLLATE", "C"))
dir.create("output", showWarnings = FALSE)
getcsv <- function(name, dir = "data") read.csv(file.path(dir, paste0(name, ".csv")),
  na.strings = c("", "NA"), fileEncoding = "UTF-8")
parfile <- function(name) getcsv(name, "parameters")
ref <- function(name) getcsv(name, "reference")
emit <- function(x, name) write.csv(x, file.path("output", paste0(name, ".csv")),
  row.names = FALSE, na = "", fileEncoding = "UTF-8")
lookup <- function(x, keys, id = "iso_alpha3") {
  stopifnot(!anyDuplicated(x[[id]]), all(keys %in% x[[id]]))
  x[match(keys, x[[id]]), , drop = FALSE]
}
ratio <- function(x,y) ifelse(y > 0, x/y, NA_real_)
for (script in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) {
  message("Running ", script)
  source(script, encoding = "UTF-8")
}
writeLines(capture.output(sessionInfo()), "output/session.txt")
if(!"--no-checks" %in% commandArgs(TRUE)) source("verify.R",encoding="UTF-8")
