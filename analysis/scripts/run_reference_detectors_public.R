#!/usr/bin/env Rscript
# Runs the dictionary's reference detectors on converted public datasets.
# Device parameters come from the governed device profile named in each
# dataset's profile. Aggregate output only.
# Usage: Rscript analysis/scripts/run_reference_detectors_public.R OUT_ROOT DATASET_ID [DATASET_ID ...]
suppressMessages({library(data.table); library(arrow); library(yaml)})
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "reference_detectors.R"))
devices <- read_yaml(file.path(analysis_root, "config", "device_profiles.yaml"))$profiles
arguments <- commandArgs(trailingOnly = TRUE)
out_root <- path.expand(arguments[[1]])
for (dataset in arguments[-1]) {
  folder <- file.path(out_root, dataset)
  profile <- read_yaml(file.path(folder, "dataset_profile.yaml"))
  device <- devices[[profile$device$profile_id]]
  d <- as.data.table(read_parquet(file.path(folder, "data", "observations.parquet")))
  setnames(d, "glucose_mg_dl", "glucose")
  a <- device$parameters$acquisition; g <- device$parameters$glucose
  result <- reference_detectors(d, interval_minutes = a$nominal_interval_minutes,
                                low_code = g$analytical_min_mg_dl, high_code = g$analytical_max_mg_dl,
                                cap_low = g$reportable_min_mg_dl, cap_high = g$reportable_max_mg_dl,
                                gap_minutes = a$gap_threshold_minutes,
                                system_anchor = dataset != "brown_2019")   # amendment 3: the transmitter's identity is not distributed
  if (dataset == "brown_2019") result[entry == "DUP-003", note := "not checked: transmitter identity not distributed"]
  if (dataset == "colas_2019") {                       # amendment 3: timestamps are built from file order
    result[entry == "TIME-003", `:=`(records = NA, records_pct = NA, participants = NA, participants_pct = NA,
                                     note = "not checked: time built from file order")]
  }
  result <- cbind(dataset = dataset, device_profile = profile$device$profile_id, rows = nrow(d),
                  people = uniqueN(d$patient_id), result)
  fwrite(result, file.path(folder, "reference_detectors.csv"))
  cat(sprintf("\n=== %s | %s | %s readings | %s participants\n", dataset, profile$device$profile_id,
              format(nrow(d), big.mark = ","), format(uniqueN(d$patient_id), big.mark = ",")))
  print(result[, .(entry, what = substr(what, 1, 58), records, records_pct, participants, participants_pct, note = substr(note, 1, 40))], nrows = 50)
}
