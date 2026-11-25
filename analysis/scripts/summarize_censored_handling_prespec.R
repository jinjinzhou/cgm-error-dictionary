#!/usr/bin/env Rscript
# Pre-specified summary of the consequence of dropping Low/High readings.
# Plan: Supplement, section 6 (written 2026-09-19, before the analysis was run).
# Input: a run directory written by run_censor_mapping_sensitivity.R.
# Output: aggregate tables only (no participant-level rows).

suppressMessages({library(arrow); library(data.table)})
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 1L) stop("Usage: summarize_censored_handling_prespec.R RUN_DIR", call. = FALSE)
run_dir <- normalizePath(arguments[[1]], mustWork = TRUE)

diffs <- as.data.table(read_parquet(file.path(run_dir, "patient_metric_differences.parquet")))
profile <- as.data.table(read_parquet(file.path(run_dir, "patient_censor_profile.parquet")))
crossing <- as.data.table(read_parquet(file.path(run_dir, "patient_any_target_crossing.parquet")))

excl <- diffs[policy_id == "exclude_censored"]
metrics <- c("mean_glucose", "gmi", "tar_250_pct", "tar_180_pct",
             "tir_70_180_pct", "tbr_70_pct", "tbr_54_pct", "cv_pct")
stopifnot(all(metrics %in% unique(excl$metric)))
wide <- dcast(excl[metric %in% metrics], patient_id ~ metric, value.var = "delta")
wide <- merge(wide, profile[, .(patient_id, has_high, has_low, has_any_censor,
                                censored_pct, high_pct, low_pct)], by = "patient_id")
cross_excl <- crossing[policy_id == "exclude_censored", .(patient_id, any_crossing)]
wide <- merge(wide, cross_excl, by = "patient_id", all.x = TRUE)

wide[, relevant_tir := abs(tir_70_180_pct) >= 5]
wide[, relevant_gmi := abs(gmi) >= 0.3]
wide[, relevant_mean := abs(mean_glucose) >= 10]
wide[, relevant_any := (relevant_tir | relevant_gmi | relevant_mean)]

subsets <- list(
  "any High reading (primary)" = wide[has_high == TRUE],
  "any Low reading (secondary)" = wide[has_low == TRUE],
  "whole time-eligible cohort" = wide
)

cat("\n=== Participants ===\n")
print(data.table(subset = names(subsets), n = sapply(subsets, nrow)))

cat("\n=== Clinically relevant change when Low/High are dropped ===\n")
rel <- rbindlist(lapply(names(subsets), function(nm) {
  d <- subsets[[nm]]
  data.table(
    subset = nm, n = nrow(d),
    tir_ge_5pp = sum(d$relevant_tir, na.rm = TRUE),
    gmi_ge_0.3 = sum(d$relevant_gmi, na.rm = TRUE),
    mean_ge_10 = sum(d$relevant_mean, na.rm = TRUE),
    any_of_three = sum(d$relevant_any, na.rm = TRUE),
    pct_any = round(100 * mean(d$relevant_any, na.rm = TRUE), 2),
    any_target_crossing = sum(d$any_crossing, na.rm = TRUE),
    pct_target_crossing = round(100 * mean(d$any_crossing, na.rm = TRUE), 2)
  )
}))
print(rel)

cat("\n=== Distribution of change (dropped minus kept), primary subset: any High ===\n")
d <- subsets[[1]]
dist <- rbindlist(lapply(metrics, function(m) {
  x <- d[[m]]
  data.table(metric = m, median = median(x, na.rm = TRUE),
             q25 = quantile(x, .25, na.rm = TRUE), q75 = quantile(x, .75, na.rm = TRUE),
             p05 = quantile(x, .05, na.rm = TRUE), p95 = quantile(x, .95, na.rm = TRUE),
             min = min(x, na.rm = TRUE), max = max(x, na.rm = TRUE))
}))
print(dist[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])

cat("\n=== Dose-response in the primary subset: share of readings that are High ===\n")
d[, high_stratum := cut(high_pct, c(0, 0.5, 1, 2, 5, 100), include.lowest = TRUE,
                        labels = c("<=0.5%", "0.5-1%", "1-2%", "2-5%", ">5%"))]
dose <- d[, .(n = .N,
              median_abs_mean_glucose_change = round(median(abs(mean_glucose), na.rm = TRUE), 2),
              median_abs_tar250_change_pp = round(median(abs(tar_250_pct), na.rm = TRUE), 2),
              pct_relevant_any = round(100 * mean(relevant_any, na.rm = TRUE), 1),
              pct_target_crossing = round(100 * mean(any_crossing, na.rm = TRUE), 1)),
          by = high_stratum][order(high_stratum)]
print(dose)
cat("\nSpearman correlation, high_pct vs |change in mean glucose|:",
    round(cor(d$high_pct, abs(d$mean_glucose), method = "spearman", use = "complete.obs"), 3), "\n")

p <- mean(d$relevant_any, na.rm = TRUE)
rule <- if (!is.finite(p)) "UNDETERMINED (no participant with a High reading)" else if (p >= 0.10) "MAIN RESULT (p >= 10%)" else if (p < 0.02) "NEGLIGIBLE framing (p < 2%)" else "SUPPLEMENTARY (2% <= p < 10%)"
cat(sprintf("\n=== Pre-specified decision rule ===\np = %.2f%% of %d participants with any High reading -> %s\n",
            100 * p, nrow(d), rule))

fwrite(rel, file.path(run_dir, "prespecified_relevant_change.csv"))
fwrite(dist, file.path(run_dir, "prespecified_change_distribution_any_high.csv"))
fwrite(dose, file.path(run_dir, "prespecified_dose_response_any_high.csv"))
