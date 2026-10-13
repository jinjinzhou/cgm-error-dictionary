# Pre-specified summary of dropping device Low/High readings versus keeping
# them as 39/401 mg/dL. Input: one row per unit (patient, or patient-window)
# with counts and sums under the KEEP policy:
#   patient_id, window_id, n, n_low, n_high, sum_g, sumsq_g,
#   n_tir, n_tbr70, n_tbr54, n_tar180, n_tar250
# The DROP policy is derived exactly: a 39 is below 54 and below 70; a 401 is
# above 180 and above 250; neither is in range.

derive_censored_policy_metrics <- function(agg) {
  d <- data.table::as.data.table(agg)
  num <- c("n", "n_low", "n_high", "sum_g", "sumsq_g", "n_tir", "n_tbr70",
           "n_tbr54", "n_tar180", "n_tar250")
  for (column in num) d[[column]] <- as.numeric(d[[column]])
  metrics <- function(n, s, ss, tir, b70, b54, a180, a250) {
    mean_g <- s / n
    sd_g <- sqrt(pmax(0, (ss - n * mean_g^2) / (n - 1)))
    data.table::data.table(
      mean_glucose = mean_g,
      gmi = 3.31 + 0.02392 * mean_g,
      cv_pct = 100 * sd_g / mean_g,
      tir_70_180_pct = 100 * tir / n,
      tbr_70_pct = 100 * b70 / n,
      tbr_54_pct = 100 * b54 / n,
      tar_180_pct = 100 * a180 / n,
      tar_250_pct = 100 * a250 / n
    )
  }
  keep <- with(d, metrics(n, sum_g, sumsq_g, n_tir, n_tbr70, n_tbr54, n_tar180, n_tar250))
  n_drop <- d$n - d$n_low - d$n_high
  n_drop[n_drop < 2] <- NA_real_
  drop <- with(d, metrics(
    n_drop,
    sum_g - 39 * n_low - 401 * n_high,
    sumsq_g - 39^2 * n_low - 401^2 * n_high,
    n_tir, n_tbr70 - n_low, n_tbr54 - n_low, n_tar180 - n_high, n_tar250 - n_high
  ))
  delta <- drop - keep
  data.table::setnames(keep, paste0(names(keep), "_keep"))
  data.table::setnames(drop, paste0(names(drop), "_drop"))
  data.table::setnames(delta, paste0("d_", names(delta)))
  out <- cbind(d[, .(patient_id, window_id, n, n_low, n_high)], keep, drop, delta)
  out[, high_pct := 100 * n_high / n]
  out[, low_pct := 100 * n_low / n]
  out[, has_high := n_high > 0]
  out[, has_low := n_low > 0]
  out[, relevant_tir := abs(d_tir_70_180_pct) >= 5]
  out[, relevant_gmi := abs(d_gmi) >= 0.3]
  out[, relevant_mean := abs(d_mean_glucose) >= 10]
  out[, relevant_any := relevant_tir | relevant_gmi | relevant_mean]
  target_status <- function(tir, b70, b54, cv) {
    paste(tir > 70, b70 < 4, b54 < 1, cv <= 36)
  }
  out[, any_target_crossing :=
        target_status(tir_70_180_pct_keep, tbr_70_pct_keep, tbr_54_pct_keep, cv_pct_keep) !=
        target_status(tir_70_180_pct_drop, tbr_70_pct_drop, tbr_54_pct_drop, cv_pct_drop)]
  out[]
}

summarize_censored_handling <- function(agg, unit_label, out_dir = NULL, prefix = "prespecified") {
  d <- derive_censored_policy_metrics(agg)
  subsets <- list("any High reading (primary)" = d[has_high == TRUE],
                  "any Low reading (secondary)" = d[has_low == TRUE],
                  "all units" = d)
  relevant <- data.table::rbindlist(lapply(names(subsets), function(name) {
    s <- subsets[[name]]
    data.table::data.table(
      unit = unit_label, subset = name, n_units = nrow(s),
      n_patients = data.table::uniqueN(s$patient_id),
      # Units with fewer than two uncensored readings have no DROP metrics;
      # they are outside every percentage denominator below.
      n_evaluable = sum(!is.na(s$relevant_any)),
      tir_ge_5pp = sum(s$relevant_tir, na.rm = TRUE),
      gmi_ge_0.3 = sum(s$relevant_gmi, na.rm = TRUE),
      mean_ge_10 = sum(s$relevant_mean, na.rm = TRUE),
      any_of_three = sum(s$relevant_any, na.rm = TRUE),
      pct_any = round(100 * mean(s$relevant_any, na.rm = TRUE), 2),
      patients_with_any_relevant_unit =
        data.table::uniqueN(s$patient_id[which(s$relevant_any)]),
      any_target_crossing = sum(s$any_target_crossing, na.rm = TRUE),
      pct_target_crossing = round(100 * mean(s$any_target_crossing, na.rm = TRUE), 2)
    )
  }))
  primary <- subsets[[1]]
  delta_columns <- grep("^d_", names(primary), value = TRUE)
  distribution <- data.table::rbindlist(lapply(delta_columns, function(column) {
    x <- primary[[column]]
    if (!any(is.finite(x))) x <- NA_real_
    data.table::data.table(
      unit = unit_label, metric = sub("^d_", "", column),
      median = median(x, na.rm = TRUE),
      q25 = quantile(x, .25, na.rm = TRUE), q75 = quantile(x, .75, na.rm = TRUE),
      p05 = quantile(x, .05, na.rm = TRUE), p95 = quantile(x, .95, na.rm = TRUE),
      min = suppressWarnings(min(x, na.rm = TRUE)), max = suppressWarnings(max(x, na.rm = TRUE))
    )
  }))
  primary[, high_stratum := cut(high_pct, c(0, 0.5, 1, 2, 5, 100), include.lowest = TRUE,
                                labels = c("<=0.5%", "0.5-1%", "1-2%", "2-5%", ">5%"))]
  dose <- primary[, .(
    n_units = .N,
    median_abs_mean_glucose_change = round(median(abs(d_mean_glucose), na.rm = TRUE), 2),
    median_abs_tar250_change_pp = round(median(abs(d_tar_250_pct), na.rm = TRUE), 2),
    pct_relevant_any = round(100 * mean(relevant_any, na.rm = TRUE), 1),
    pct_target_crossing = round(100 * mean(any_target_crossing, na.rm = TRUE), 1)
  ), by = high_stratum][order(high_stratum)]
  dose[, unit := unit_label]
  spearman <- tryCatch(
    suppressWarnings(stats::cor(primary$high_pct, abs(primary$d_mean_glucose),
                                method = "spearman", use = "complete.obs")),
    error = function(e) NA_real_
  )
  p <- mean(primary$relevant_any, na.rm = TRUE)
  rule <- if (is.na(p)) "undetermined" else if (p >= 0.10) "main result" else
    if (p < 0.02) "negligible framing" else "supplementary"
  if (!is.null(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(relevant, file.path(out_dir, paste0(prefix, "_relevant_change_", unit_label, ".csv")))
    data.table::fwrite(distribution, file.path(out_dir, paste0(prefix, "_change_distribution_any_high_", unit_label, ".csv")))
    data.table::fwrite(dose, file.path(out_dir, paste0(prefix, "_dose_response_any_high_", unit_label, ".csv")))
  }
  list(relevant = relevant, distribution = distribution, dose = dose,
       spearman = spearman, p_primary = p, n_primary = nrow(primary), rule = rule)
}
