#!/usr/bin/env Rscript

# collect_parquet_in_file_order() must return rows in input-file order and in
# row order within each file, every time. Row-position identifiers
# (source_record_index) and order-dependent rules depend on it.

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "cgm_workflow.R"))

directory <- file.path(tempdir(), paste0("file-order-test-", Sys.getpid()))
dir.create(directory, recursive = TRUE, showWarnings = FALSE)
files <- character()
expected <- character()
for (i in 1:30) {
  rows <- data.frame(
    key = sprintf("f%02d-r%03d", i, seq_len(200)),
    value = as.double(seq_len(200))
  )
  if (i %% 2 == 1) rows$extra <- "x"  # optional column, present in some files only
  path <- file.path(directory, sprintf("part-%02d.parquet", 31 - i))  # names sort against input order
  write_parquet(rows, path)
  files <- c(files, path)
  expected <- c(expected, rows$key)
}

for (attempt in 1:5) {
  data <- collect_parquet_in_file_order(files, c("key", "value", "extra"))
  stopifnot(
    identical(data$key, expected),
    identical(names(data), c("key", "value", "extra")),
    sum(is.na(data$extra)) == 15 * 200
  )
}
cat("File-order tests passed.\n")
