#!/usr/bin/env Rscript

arguments <- commandArgs(trailingOnly = TRUE)
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
config_path <- if (length(arguments)) {
  arguments[[1]]
} else {
  file.path(analysis_root, "config", "analysis_config.yaml")
}

source(file.path(analysis_root, "R", "cgm_workflow.R"))
result <- run_injection_benchmark_analysis(config_path)
cat(normalizePath(result), "\n")
