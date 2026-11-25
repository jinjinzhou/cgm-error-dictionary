#!/usr/bin/env Rscript

arguments <- commandArgs(trailingOnly = TRUE)
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))

config_path <- if (length(arguments) >= 1L) {
  arguments[[1]]
} else {
  file.path(analysis_root, "config", "analysis_config.yaml")
}
max_files <- if (length(arguments) >= 2L) {
  as.numeric(arguments[[2]])
} else {
  Inf
}
batch_size <- if (length(arguments) >= 3L) {
  as.integer(arguments[[3]])
} else {
  100L
}
output_path <- if (length(arguments) >= 4L) arguments[[4]] else NULL
workers <- if (length(arguments) >= 5L) {
  as.integer(arguments[[5]])
} else {
  NULL
}

source(file.path(analysis_root, "R", "cgm_workflow.R"))
result <- convert_aireadi_json_to_parquet(
  config_path = config_path,
  batch_size = batch_size,
  max_files = max_files,
  output_path = output_path,
  workers = workers
)
cat(normalizePath(result), "\n")
