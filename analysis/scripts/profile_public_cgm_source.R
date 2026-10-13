#!/usr/bin/env Rscript
# Source profile of a public CGM table: aggregate counts only (no participant
# rows, no identifiers). Used to write the row-selection rule for a dataset
# before it is audited.
# Plan: Supplement, section 5 (written 2026-09-26, before any data value was read).
# Usage: Rscript analysis/scripts/profile_public_cgm_source.R DATA_ROOT WORK_DIR DATASET_ID
suppressMessages(library(data.table))
arguments <- commandArgs(trailingOnly = TRUE)
data_root <- arguments[[1]]; work <- path.expand(arguments[[2]]); dataset <- arguments[[3]]
dir.create(work, recursive = TRUE, showWarnings = FALSE)

specs <- list(
  shah_2019 = list(file = "Shah_2019/NonDiabDeviceCGM.csv", sep = ",", id = "PtID", glucose = "Value",
                   times = c("DeviceDtDaysFromEnroll", "DeviceTm")),
  weinstock_2016 = list(file = "Weinstock_2016/Data Tables/BDataCGM.txt", sep = "|", id = "PtID", glucose = "Glucose",
                        times = c("DeviceDaysFromEnroll", "DeviceTm")),
  anderson_2016 = list(file = "Anderson_2016/Data Tables/CGM.txt", sep = "|", id = "DeidentID", glucose = "CGM",
                       times = c("InternalTime", "DisplayTime", "DisplayTimeAdjusted")),
  aleppo_2017 = list(file = "Aleppo_2017/Data Tables/HDeviceCGM.txt", sep = "|", id = "PtID", glucose = "GlucoseValue",
                     times = c("DeviceDtTmDaysFromEnroll", "DeviceTm", "DexInternalDtTmDaysFromEnroll", "DexInternalTm"),
                     hide = c("ParentHDeviceUploadsID", "SiteID")),
  brown_2019 = list(file = "Brown_2019/Data Files/DexcomClarityCGM_a.txt", sep = "|", id = "PtID", glucose = "CGM",
                    times = c("DataDtTm", "DataDtTm_adj"), encoding = "UTF-16", hide = c("DexcomIndex", "TransmitterTime")),
  lynch_2022 = list(file = "Lynch_2022/Data Tables/IOBP2DeviceCGM.txt", sep = "|", id = "PtID", glucose = "Value",
                    times = c("DeviceDtTm", "InternalDtTm"), hide = "SortOrd"),
  hall_2018 = list(file = "Hall_2018/pbio.2005143.s010", sep = "\t", id = "subjectId", glucose = "GlucoseValue",
                   times = c("DisplayTime", "InternalTime")),
  colas_2019 = list(glob = "Colas_2019/S1/*.csv", sep = ",", id = "file", glucose = "glucemia", times = "hora", hide = "V1"),
  cgmacros_2025 = list(glob = "CGMacros_clean/CGMacros-*/CGMacros-[0-9][0-9][0-9].csv", sep = ",", id = "file",
                       glucose = c("Libre GL", "Dexcom GL"), times = "Timestamp",
                       keep = c("Timestamp", "Libre GL", "Dexcom GL"))
)
spec <- specs[[dataset]]; if (is.null(spec)) stop("unknown dataset id")
read_one <- function(path) {
  if (!is.null(spec$encoding)) {
    utf8 <- file.path(work, paste0(dataset, "_utf8.txt"))
    if (!file.exists(utf8) || file.size(utf8) == 0) {
      status <- system2("iconv", c("-f", spec$encoding, "-t", "UTF-8", shQuote(path)), stdout = utf8)
      if (!identical(as.integer(status), 0L) || file.size(utf8) == 0) {
        unlink(utf8); stop("iconv could not convert ", path, call. = FALSE)
      }
    }
    path <- utf8
  }
  d <- fread(file = path, sep = spec$sep, colClasses = "character", encoding = "UTF-8", showProgress = FALSE, header = TRUE, fill = TRUE,
             select = spec$keep)
  setnames(d, sub("^﻿", "", names(d))); d
}
if (!is.null(spec$glob)) {
  paths <- Sys.glob(file.path(data_root, spec$glob))
  d <- rbindlist(lapply(paths, function(p) cbind(file = basename(p), read_one(p))), fill = TRUE)
  cat(sprintf("files read: %d\n", length(paths)))
} else d <- read_one(file.path(data_root, spec$file))
if (!nrow(d)) stop("No rows were read for ", dataset, ": check that the source file is under ", data_root, call. = FALSE)
cat(sprintf("dataset %s | rows %s | participants %s | columns: %s\n", dataset, format(nrow(d), big.mark = ","),
            format(uniqueN(d[[spec$id]]), big.mark = ","), paste(setdiff(names(d), "file"), collapse = ", ")))

signature <- function(x) gsub("[0-9]", "9", x)
top <- function(t, k) paste(sprintf("'%s' (%s)", names(t)[seq_len(min(k, length(t)))], format(as.integer(t)[seq_len(min(k, length(t)))], big.mark = ",")), collapse = "; ")
for (column in setdiff(names(d), c(spec$id, "RecID", "file", spec$hide))) {
  x <- d[[column]]; blank <- sum(is.na(x) | x == "")
  if (column %in% spec$times) {
    s <- sort(table(signature(x[!(is.na(x) | x == "")])), decreasing = TRUE)
    cat(sprintf("\n[%s] time-like; blank %s; formats: %s\n", column, format(blank, big.mark = ","), top(s, 4)))
    next
  }
  numeric <- suppressWarnings(as.numeric(x))
  tokens <- x[is.na(numeric) & !(is.na(x) | x == "")]
  if (uniqueN(x) <= 30) {
    cat(sprintf("\n[%s] %d distinct values: %s\n", column, uniqueN(x), top(sort(table(x, useNA = "ifany"), decreasing = TRUE), 30)))
  } else {
    q <- quantile(numeric, c(0, .01, .5, .99, 1), na.rm = TRUE)
    cat(sprintf("\n[%s] blank %s; non-numeric %s; numeric min %.1f, p1 %.1f, median %.1f, p99 %.1f, max %.1f\n", column,
                format(blank, big.mark = ","), format(length(tokens), big.mark = ","), q[1], q[2], q[3], q[4], q[5]))
    if (length(tokens)) cat("    tokens: ", top(sort(table(tokens), decreasing = TRUE), 8), "\n")
    if (column %in% spec$glucose) {
      count <- function(flag) format(sum(flag, na.rm = TRUE), big.mark = ",")
      cat(sprintf("    below 39: %s; at 39: %s; at 40: %s; at 400: %s; at 401: %s; 402 to 500: %s; above 500: %s; with decimals: %s\n",
                  count(numeric < 39), count(numeric == 39), count(numeric == 40), count(numeric == 400), count(numeric == 401),
                  count(numeric > 401 & numeric <= 500), count(numeric > 500), count(numeric != round(numeric))))
    }
  }
}
