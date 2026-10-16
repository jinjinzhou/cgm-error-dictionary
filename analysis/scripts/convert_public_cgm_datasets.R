#!/usr/bin/env Rscript
# Converts public CGM source tables to the framework's Parquet layout and
# writes a dataset profile for each. Source files are never modified.
# Plan: Supplement, section 5 (written 2026-09-26, before any data value was read).
# Usage: Rscript analysis/scripts/convert_public_cgm_datasets.R DATA_ROOT OUT_ROOT DATASET_ID [DATASET_ID ...]
suppressMessages({library(data.table); library(arrow); library(yaml)})
arguments <- commandArgs(trailingOnly = TRUE)
data_root <- arguments[[1]]; out_root <- path.expand(arguments[[2]]); datasets <- arguments[-(1:2)]
origin <- as.POSIXct("2000-01-01 00:00:00", tz = "UTC")
read_table <- function(file, sep) {
  path <- if (file.exists(file)) file else file.path(data_root, file)
  d <- fread(file = path, sep = sep, colClasses = "character", encoding = "UTF-8", showProgress = FALSE, header = TRUE, fill = TRUE)
  setnames(d, sub("^﻿", "", names(d))); d[, source_row := .I]; d
}
clock_seconds <- function(clock) as.numeric(as.difftime(clock, format = "%H:%M:%S", units = "secs"))
relative_time <- function(days, clock) origin + suppressWarnings(as.numeric(days)) * 86400 + clock_seconds(clock)
absolute_time <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
# Reads "m/d/Y h:m:s AM" without %p, whose AM/PM words follow the system
# language (a Chinese or other non-English setting reads every value as NA).
us_12h_time <- function(x) {
  suffix <- toupper(sub("^.*([AaPp])[Mm]\\s*$", "\\1", x))
  suffix[!grepl("[AaPp][Mm]\\s*$", x)] <- NA_character_
  t <- as.POSIXct(sub("\\s*[AaPp][Mm]\\s*$", "", x), format = "%m/%d/%Y %H:%M:%S", tz = "UTC")
  hour <- as.integer(format(t, "%H"))
  t[!is.na(hour) & hour > 12] <- NA
  t + ifelse(suffix == "P" & hour < 12, 12, ifelse(suffix == "A" & hour == 12, -12, 0)) * 3600
}

readers <- list(
  shah_2019 = function() {
    d <- read_table("Shah_2019/NonDiabDeviceCGM.csv", ",")[RecordType == "CGM"]
    list(data = d[, .(patient_id = PtID, timestamp = relative_time(DeviceDtDaysFromEnroll, DeviceTm),
                      glucose_original = Value, source_row)], semantics = "unknown",
         device = "dexcom_g6_public_jaeb", codes = c(low = 39, high = 401))
  },
  weinstock_2016 = function() {
    d <- read_table("Weinstock_2016/Data Tables/BDataCGM.txt", "|")
    list(data = d[, .(patient_id = PtID, timestamp = relative_time(DeviceDaysFromEnroll, DeviceTm),
                      glucose_original = Glucose, source_row)], semantics = "unknown",
         device = "dexcom_seven_plus_public_jaeb", codes = c(low = 39, high = 401))
  },
  aleppo_2017 = function() {
    d <- read_table("Aleppo_2017/Data Tables/HDeviceCGM.txt", "|")[RecordType == "CGM"]
    list(data = d[, .(patient_id = PtID, timestamp = relative_time(DeviceDtTmDaysFromEnroll, DeviceTm),
                      system_time = relative_time(DexInternalDtTmDaysFromEnroll, DexInternalTm),
                      glucose_original = GlucoseValue, source_row)], semantics = "unknown",
         device = "dexcom_g4_public_jaeb", codes = c(low = 39, high = 401))
  },
  brown_2019 = function() {
    utf8 <- file.path(out_root, "tmp", "brown_2019_utf8.txt")
    if (!file.exists(utf8) || file.size(utf8) == 0) {
      dir.create(dirname(utf8), recursive = TRUE, showWarnings = FALSE)
      status <- system2("iconv", c("-f", "UTF-16", "-t", "UTF-8", shQuote(file.path(data_root, "Brown_2019/Data Files/DexcomClarityCGM_a.txt"))), stdout = utf8)
      if (!identical(as.integer(status), 0L) || file.size(utf8) == 0) {
        unlink(utf8); stop("iconv could not convert the Brown 2019 source file", call. = FALSE)
      }
    }
    d <- read_table(utf8, "|")
    list(data = d[, .(patient_id = PtID, timestamp = absolute_time(DataDtTm),
                      system_time = origin + suppressWarnings(as.numeric(TransmitterTime)),
                      glucose_original = CGM, source_row)], semantics = "unknown",
         device = "dexcom_g6_public_jaeb", codes = c(low = 39, high = 401))
  },
  lynch_2022 = function() {
    d <- read_table("Lynch_2022/Data Tables/IOBP2DeviceCGM.txt", "|")[RecordType == "CGM"]
    list(data = d[, .(patient_id = PtID, timestamp = us_12h_time(DeviceDtTm),
                      glucose_original = Value, source_row)], semantics = "unknown",
         device = "dexcom_g6_public_jaeb", codes = c(low = 39, high = 401))
  },
  hall_2018 = function() {
    d <- read_table("Hall_2018/pbio.2005143.s010", "\t")
    list(data = d[, .(patient_id = subjectId, timestamp = absolute_time(DisplayTime), system_time = absolute_time(InternalTime),
                      glucose_original = GlucoseValue, source_row)], semantics = "local_wall_time",
         device = "dexcom_g4_public_hall_2018", codes = c(low = 39, high = 401))
  },
  colas_2019 = function() {
    paths <- Sys.glob(file.path(data_root, "Colas_2019/S1/*.csv"))
    if (!length(paths)) stop("No Colas 2019 files under ", file.path(data_root, "Colas_2019/S1"), call. = FALSE)
    d <- rbindlist(lapply(paths, function(p) {
      x <- fread(file = p, sep = ",", colClasses = "character", header = TRUE, showProgress = FALSE)
      seconds <- clock_seconds(x$hora)
      day <- cumsum(c(0, diff(seconds) < 0))                     # a new day each time the clock time decreases
      data.table(patient_id = gsub("[^A-Za-z0-9]+", "_", sub("[.]csv$", "", basename(p))),
                 timestamp = origin + day * 86400 + seconds, glucose_original = x$glucemia)
    }))
    d[, source_row := .I]
    list(data = d, semantics = "unknown", device = "medtronic_ipro2_public_colas_2019", codes = c(low = 39, high = 401))
  },
  anderson_2016 = function() {
    d <- read_table("Anderson_2016/Data Tables/CGM.txt", "|")
    list(data = d[, .(patient_id = DeidentID, timestamp = absolute_time(DisplayTime), system_time = absolute_time(InternalTime),
                      glucose_original = CGM, source_row)], semantics = "local_wall_time",
         device = "dexcom_g4_public_jaeb", codes = c(low = 39, high = 401))
  }
)

for (dataset in datasets) {
  if (is.null(readers[[dataset]])) stop("Unknown dataset id: ", dataset, ". Known: ", paste(names(readers), collapse = ", "), call. = FALSE)
  converted <- readers[[dataset]](); d <- converted$data
  d[, glucose_mg_dl := suppressWarnings(as.numeric(glucose_original))]
  # Censor state: text tokens, or the numeric codes the source documents for out-of-range readings.
  token <- tolower(trimws(d$glucose_original))
  d[, glucose_censor := fifelse(token %in% c("low", "lo") | (!is.na(glucose_mg_dl) & glucose_mg_dl == converted$codes[["low"]]), "low",
                        fifelse(token %in% c("high", "hi") | (!is.na(glucose_mg_dl) & glucose_mg_dl == converted$codes[["high"]]), "high", "none"))]
  d[token %in% c("low", "lo"), glucose_mg_dl := converted$codes[["low"]]]
  d[token %in% c("high", "hi"), glucose_mg_dl := converted$codes[["high"]]]
  folder <- file.path(out_root, dataset); dir.create(file.path(folder, "data"), recursive = TRUE, showWarnings = FALSE)
  write_parquet(d, file.path(folder, "data", "observations.parquet"), compression = "zstd")
  profile <- list(
    project = paste0("public_", dataset),
    input = list(path = file.path(folder, "data"), format = "parquet"),
    columns = c(list(patient_id = "patient_id", timestamp = "timestamp", glucose = "glucose_mg_dl", glucose_original = "glucose_original",
                     glucose_censor = "glucose_censor"),
                # The device's second clock, where the source has one, for DUP-001, VALUE-001, DUP-002 and DUP-003.
                if ("system_time" %in% names(d)) list(system_time = "system_time")),
    # Brown 2019's TransmitterTime is a counter that restarts with each transmitter, and the
    # transmitter's identity is not distributed, so it cannot group readings into bins: DUP-002
    # uses it, DUP-003 is not run (as in run_reference_detectors_public.R).
    time = c(list(timezone = "unknown", timestamp_semantics = converted$semantics),
             if (dataset == "brown_2019") list(system_time_anchors_bins = FALSE)),
    device = list(profile_id = converted$device),
    glucose_unit = "mg/dL", profile = "conservative_cgm_v1", mode = "audit_only",
    output_directory = file.path(folder, "results_device_profile"),
    execution = list(engine = "partitioned_hash", batch_size = 500000L, max_rows_per_bucket = 5000000L,
                     input_fingerprint = "metadata", keep_staging = FALSE, protected_output_confirmed = TRUE,
                     staging_storage_multiplier = 3L, output_storage_multiplier = 1L)
  )
  write_yaml(profile, file.path(folder, "dataset_profile.yaml"))
  cat(sprintf("%s: %s rows, %s participants, unparsed timestamps %s, missing glucose %s -> %s\n", dataset,
              format(nrow(d), big.mark = ","), format(uniqueN(d$patient_id), big.mark = ","),
              format(sum(is.na(d$timestamp)), big.mark = ","), format(sum(is.na(d$glucose_mg_dl)), big.mark = ","), folder))
}
