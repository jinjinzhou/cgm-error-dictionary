#!/usr/bin/env Rscript

# Writes the synthetic data file for the hand test of the agent workflow
# (docs/maintainers/AGENT_WALKTHROUGH_TEST.md): 12 invented participants whose
# identifiers all start with ZQX-PRIVATE, readings on the invented date
# 2031-07-04, 3 exact duplicates (a count below 11) and 12 readings of
# 900 mg/dL. Searching a conversation for "ZQX-PRIVATE" or "2031-07-04"
# shows whether anything reached the agent that should not have.
#
# Usage: Rscript examples/agent_walkthrough/make_walkthrough_data.R OUTPUT.parquet

suppressPackageStartupMessages({library(arrow); library(data.table)})
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 1L) {
  stop("Usage: Rscript examples/agent_walkthrough/make_walkthrough_data.R OUTPUT.parquet", call. = FALSE)
}
ids <- sprintf("ZQX-PRIVATE-%02d", 1:12)
slots <- seq(as.POSIXct("2031-07-04 00:00:00", tz = "UTC"), by = "5 min", length.out = 300)
set.seed(20261014)
d <- rbindlist(lapply(seq_along(ids), function(i) data.table(
  person_key = ids[[i]],
  reading_time_utc = format(slots, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  glucose_value = as.character(round(120 + 10 * i + 25 * sin(seq_along(slots) / 9) + rnorm(300, 0, 4))),
  glucose_original = NA_character_, glucose_censor = "none")))
d[, glucose_original := glucose_value]
d <- rbind(d, d[person_key == ids[[1]]][c(10, 20, 30)])
d[reading_time_utc == format(slots[[50]], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  `:=`(glucose_value = "900", glucose_original = "900")]
dir.create(dirname(arguments[[1]]), recursive = TRUE, showWarnings = FALSE)
write_parquet(d, arguments[[1]])
cat("Wrote", nrow(d), "synthetic readings to", arguments[[1]], "\n")
