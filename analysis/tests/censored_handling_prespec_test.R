#!/usr/bin/env Rscript

# Low/High derivation (analysis/R/censored_handling_prespec.R): the metrics
# with Low and High readings dropped are derived from counts and sums made
# with them kept as 39 and 401 mg/dL. The VHA analysis of the paper, section 6,
# used it on counts from its database query; those scripts are not in this
# repository.
#
# Covers, on invented readings:
#   1. Every DROP metric equals the same metric computed from the readings
#      themselves with Low and High removed, and every KEEP metric equals the
#      one computed with them as 39 and 401.
#   2. A unit with fewer than two readings left after dropping has no DROP
#      metrics.
#   3. summarize_censored_handling() counts the units and writes its three
#      tables.

suppressPackageStartupMessages(library(data.table))

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "censored_handling_prespec.R"))

failures <- character()
check <- function(condition, message) {
  if (!isTRUE(condition)) failures <<- c(failures, message)
}

# Invented readings: censor is "low", "high" or "" (not censored).
set.seed(20261108)
make_unit <- function(patient_id, n_plain, n_low, n_high, center) {
  data.table(
    patient_id = patient_id, window_id = 1L,
    glucose = c(round(pmin(400, pmax(40, rnorm(n_plain, center, 45)))),
                rep(39, n_low), rep(401, n_high)),
    censor = c(rep("", n_plain), rep("low", n_low), rep("high", n_high))
  )
}
readings <- rbind(
  make_unit("P01", 280, 0, 12, 210),
  make_unit("P02", 280, 9, 0, 95),
  make_unit("P03", 280, 4, 6, 150),
  make_unit("P04", 280, 0, 0, 140),
  make_unit("P05", 1, 3, 2, 150)   # one reading left after dropping
)

aggregate_keep <- function(x) {
  x[, .(n = .N, n_low = sum(censor == "low"), n_high = sum(censor == "high"),
        sum_g = sum(glucose), sumsq_g = sum(glucose^2),
        n_tir = sum(glucose >= 70 & glucose <= 180), n_tbr70 = sum(glucose < 70),
        n_tbr54 = sum(glucose < 54), n_tar180 = sum(glucose > 180),
        n_tar250 = sum(glucose > 250)),
    by = .(patient_id, window_id)]
}
direct_metrics <- function(g) {
  if (length(g) < 2L) return(rep(NA_real_, 8L))
  c(mean_glucose = mean(g), gmi = 3.31 + 0.02392 * mean(g),
    cv_pct = 100 * sd(g) / mean(g),
    tir_70_180_pct = 100 * mean(g >= 70 & g <= 180),
    tbr_70_pct = 100 * mean(g < 70), tbr_54_pct = 100 * mean(g < 54),
    tar_180_pct = 100 * mean(g > 180), tar_250_pct = 100 * mean(g > 250))
}
metric_names <- c("mean_glucose", "gmi", "cv_pct", "tir_70_180_pct",
                  "tbr_70_pct", "tbr_54_pct", "tar_180_pct", "tar_250_pct")

derived <- derive_censored_policy_metrics(aggregate_keep(readings))
check(nrow(derived) == 5L, "one row per unit")

# 1. Derived metrics equal direct computation, for KEEP and DROP.
for (id in c("P01", "P02", "P03", "P04")) {
  row <- derived[patient_id == id]
  g <- readings[patient_id == id]
  keep <- direct_metrics(g$glucose)
  drop <- direct_metrics(g[censor == ""]$glucose)
  for (i in seq_along(metric_names)) {
    m <- metric_names[[i]]
    check(abs(row[[paste0(m, "_keep")]] - keep[[i]]) < 1e-9,
          sprintf("%s: KEEP %s matches the readings", id, m))
    check(abs(row[[paste0(m, "_drop")]] - drop[[i]]) < 1e-9,
          sprintf("%s: DROP %s matches the readings without Low/High", id, m))
    check(abs(row[[paste0("d_", m)]] - (drop[[i]] - keep[[i]])) < 1e-9,
          sprintf("%s: change in %s is DROP minus KEEP", id, m))
  }
}
check(derived[patient_id == "P04", all(abs(unlist(.SD)) < 1e-9),
              .SDcols = paste0("d_", metric_names)],
      "a unit without Low/High readings does not change")
check(derived[patient_id == "P01", has_high & !has_low], "P01 has High only")
check(derived[patient_id == "P02", has_low & !has_high], "P02 has Low only")

# 2. Fewer than two readings left: no DROP metrics.
check(derived[patient_id == "P05", all(is.na(unlist(.SD)))
              , .SDcols = paste0(metric_names, "_drop")],
      "P05: no DROP metrics with one reading left")
check(is.na(derived[patient_id == "P05", relevant_any]),
      "P05: not evaluable for a relevant change")

# 3. The summary.
out_dir <- tempfile("censored_handling_")
summary <- summarize_censored_handling(aggregate_keep(readings), "patient", out_dir = out_dir)
relevant <- summary$relevant
check(identical(relevant$n_units, c(3L, 3L, 5L)),
      "units with any High (P01, P03, P05), any Low (P02, P03, P05), all")
check(identical(relevant$n_evaluable, c(2L, 2L, 4L)),
      "P05 is outside every denominator")
check(summary$n_primary == 3L, "primary subset is the units with any High")
check(all(file.exists(file.path(out_dir, paste0("prespecified_", c(
  "relevant_change_patient.csv", "change_distribution_any_high_patient.csv",
  "dose_response_any_high_patient.csv"))))), "the three tables are written")

if (length(failures)) {
  cat("FAILED:\n", paste0("  - ", failures, "\n"), sep = "")
  quit(status = 1L)
}
cat("censored_handling_prespec_test passed\n")
