#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(arrow)
  library(data.table)
})

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
example_dir <- dirname(script_path)
data_dir <- file.path(example_dir, "data")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

set.seed(20260806)
participants <- sprintf("SYN%03d", 1:3)
times <- seq(
  as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
  by = "5 min",
  length.out = 48
)
time_text <- format(times, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

synthetic <- rbindlist(lapply(seq_along(participants), function(index) {
  data.table(
    person_key = participants[[index]],
    reading_time_utc = time_text,
    glucose_value = as.character(round(
      125 + index * 5 + 25 * sin(seq_along(times) / 6)
    )),
    glucose_original = NA_character_,
    glucose_censor = "none"
  )
}))
synthetic[, glucose_original := glucose_value]

# Known artifacts used to teach interpretation and test the software.
synthetic[person_key == "SYN001" & reading_time_utc == time_text[[3]],
          person_key := ""]
synthetic[person_key == "SYN001" & reading_time_utc == time_text[[4]],
          reading_time_utc := NA_character_]
synthetic[person_key == "SYN001" & reading_time_utc == time_text[[6]], `:=`(
  glucose_value = "Low",
  glucose_original = "Low",
  glucose_censor = "low"
)]
synthetic[person_key == "SYN002" & reading_time_utc == time_text[[7]], `:=`(
  glucose_value = "High",
  glucose_original = "High",
  glucose_censor = "high"
)]
synthetic[person_key == "SYN002" & reading_time_utc == time_text[[8]], `:=`(
  glucose_value = "not_recorded",
  glucose_original = "not_recorded"
)]
synthetic[person_key == "SYN003" & reading_time_utc == time_text[[9]], `:=`(
  glucose_value = "20",
  glucose_original = "20"
)]
synthetic[person_key == "SYN003" & reading_time_utc == time_text[[10]], `:=`(
  glucose_value = "500",
  glucose_original = "500"
)]

# Remove five adjacent SYN003 observations, producing a 30-minute interval.
synthetic <- synthetic[!(
  person_key == "SYN003" & reading_time_utc %in% time_text[20:24]
)]

# Add one exact duplicate and one same-time conflicting value.
exact_duplicate <- copy(synthetic[
  person_key == "SYN001" & reading_time_utc == time_text[[12]]
])
conflict <- copy(synthetic[
  person_key == "SYN002" & reading_time_utc == time_text[[15]]
])
conflict[, `:=`(
  glucose_value = "275",
  glucose_original = "275",
  glucose_censor = "none"
)]
synthetic <- rbindlist(list(synthetic, exact_duplicate, conflict), use.names = TRUE)
setorder(synthetic, person_key, reading_time_utc, glucose_value, na.last = TRUE)

output_path <- file.path(data_dir, "synthetic_cgm.parquet")
write_parquet(synthetic, output_path, compression = "zstd")

cat("Created synthetic Parquet:", output_path, "\n")
cat("Rows:", nrow(synthetic), "\n")
