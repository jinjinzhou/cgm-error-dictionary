#!/usr/bin/env Rscript
# Builds the synthetic test files for the tool audit.
# Usage: Rscript analysis/scripts/build_tool_audit_fixtures.R [OUT_DIR]
# Everything here is synthetic. Output is deterministic (fixed seeds).

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
arguments <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(arguments) >= 1) arguments[[1]] else file.path(analysis_root, "tool_audit", "fixtures")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

n_days <- 14L; per_day <- 288L; n <- n_days * per_day
start <- as.POSIXct("2025-01-06 00:00:00", tz = "UTC")  # January: no daylight-saving change
grid <- start + 300 * (seq_len(n) - 1L)

# ---- synthetic person ------------------------------------------------------
make_person <- function(seed, base, meal_amp, n_high_episodes, high_len, n_low_episodes, low_len) {
  set.seed(seed)
  step <- seq_len(n) - 1L
  tod <- (step %% per_day) / per_day
  series <- base + 10 * sin(2 * pi * (tod - 0.25))
  for (day in 0:(n_days - 1L)) for (meal in c(90L, 150L, 222L)) {       # 07:30, 12:30, 18:30
    i0 <- day * per_day + meal + sample(-6:6, 1)
    amp <- runif(1, meal_amp[1], meal_amp[2]); x <- 0:47
    idx <- i0 + x; ok <- idx >= 1 & idx <= n
    series[idx[ok]] <- series[idx[ok]] + (amp * (x / 9) * exp(1 - x / 9))[ok]
  }
  noise <- as.numeric(stats::filter(rnorm(n, 0, 4), 0.9, method = "recursive"))
  series <- pmin(pmax(series + noise, 60), 330)
  episode <- rep(FALSE, n)
  place <- function(length_out, target, code) {
    repeat {
      i0 <- sample(40:(n - length_out - 40), 1)
      span <- (i0 - 30):(i0 + length_out + 30)
      if (!any(episode[span])) break
    }
    ramp <- 12L
    for (j in seq_len(ramp)) {                                           # approach and leave the cap smoothly
      up <- i0 - ramp + j - 1L; down <- i0 + length_out + ramp - j
      series[up] <<- series[up] + (target - series[up]) * (j / (ramp + 1))
      series[down] <<- series[down] + (target - series[down]) * (j / (ramp + 1))
    }
    series[i0:(i0 + length_out - 1L)] <<- code
    episode[span] <<- TRUE
  }
  for (k in seq_len(n_high_episodes)) place(high_len, 398, 401)
  for (k in seq_len(n_low_episodes)) place(low_len, 42, 39)
  value <- round(series)
  value[value > 400 & value != 401] <- 400; value[value < 40 & value != 39] <- 40
  list(value = as.integer(value), plain = which(!episode & value >= 80 & value <= 250))
}

person_a <- make_person(20260919, base = 150, meal_amp = c(40, 110), n_high_episodes = 2, high_len = 24, n_low_episodes = 1, low_len = 4)
person_b <- make_person(20260920, base = 170, meal_amp = c(60, 120), n_high_episodes = 10, high_len = 25, n_low_episodes = 3, low_len = 4)

# ---- Dexcom Clarity-style writer -------------------------------------------
header <- c("Index", "Timestamp (YYYY-MM-DDThh:mm:ss)", "Event Type", "Event Subtype", "Patient Info",
            "Device Info", "Source Device ID", "Glucose Value (mg/dL)", "Insulin Value (u)",
            "Carb Value (grams)", "Duration (hh:mm:ss)", "Glucose Rate of Change (mg/dL/min)",
            "Transmitter Time (Long Integer)", "Transmitter ID")
metadata_rows <- function(person) rbind(
  c("", "FirstName", "", "Synthetic", "", "", "", "", "", "", "", "", ""),
  c("", "LastName", "", person, "", "", "", "", "", "", "", "", ""),
  c("", "DateOfBirth", "", "1970-01-01", "", "", "", "", "", "", "", "", ""),
  c("", "Device", "", "", "Dexcom G6 Mobile App", "Android G6", "", "", "", "", "", "", ""),
  c("", "Alert", "Fall", "", "", "Android G6", "", "", "", "", "3", "", ""),
  c("", "Alert", "High", "", "", "Android G6", "250", "", "", "", "", "", ""),
  c("", "Alert", "Low", "", "", "Android G6", "70", "", "", "", "", "", ""),
  c("", "Alert", "Signal Loss", "", "", "Android G6", "", "", "", "00:20:00", "", "", ""),
  c("", "Alert", "Rise", "", "", "Android G6", "", "", "", "", "3", "", ""),
  c("", "Alert", "Urgent Low", "", "", "Android G6", "55", "", "", "", "", "", "")
)
stamp <- function(x) if (is.character(x)) x else format(x, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
write_export <- function(file, person, time_text, glucose_text, transmitter_time) {
  egv <- cbind(time_text, "EGV", "", "", "", "Android G6", glucose_text, "", "", "", "",
               format(transmitter_time, scientific = FALSE, trim = TRUE), "8SYNTH")
  body <- rbind(metadata_rows(person), egv)
  body <- cbind(as.character(seq_len(nrow(body))), body)
  con <- file(file.path(out_dir, file), open = "w", encoding = "UTF-8")
  writeLines(paste(header, collapse = ","), con)
  writeLines(apply(body, 1, paste, collapse = ","), con)
  close(con)
}
rows <- function(person) data.frame(time = grid, time_text = stamp(grid), glucose = as.character(person$value),
                                    tt = 1000000 + 300 * (seq_len(n) - 1L), stringsAsFactors = FALSE)
emit <- function(file, person_label, d) {
  write_export(file, person_label, d$time_text, d$glucose, d$tt)
  data.frame(file = file, egv_rows = nrow(d))
}
pick <- function(person, size, seed, keep = NULL) {
  set.seed(seed); pool <- if (is.null(keep)) person$plain else intersect(person$plain, keep)
  sort(sample(pool, size))
}
day_rows <- function(day) ((day - 1L) * per_day + 1L):(day * per_day)
a <- rows(person_a); b <- rows(person_b)
written <- list()
add <- function(file, entry, what, person_label, d) {
  written[[length(written) + 1L]] <<- cbind(emit(file, person_label, d), entry = entry, injected = what)
}

add("R0A_reference_person_A.csv", "none", "clean reference, person A", "PersonA", a)
add("R0B_reference_person_B.csv", "none", "clean reference, person B", "PersonB", b)

d <- rbind(a, a[day_rows(5), ])
add("F01_DUP-001_repeated_day.csv", "DUP-001", "day 5 (288 rows) repeated at end of file", "PersonA", d)

i <- pick(person_a, 100, 1); extra <- a[i, ]; extra$glucose <- as.character(person_a$value[i] + 50L)
d <- rbind(a, extra); d <- d[order(d$time, seq_len(nrow(d))), ]
add("F02_VALUE-001_same_time_different_value.csv", "VALUE-001", "100 timestamps with a second row, glucose +50", "PersonA", d)

i <- pick(person_a, 100, 2); extra <- a[i, ]; extra$time <- extra$time + 150; extra$time_text <- stamp(extra$time)
extra$glucose <- as.character(person_a$value[i] + 30L); extra$tt <- extra$tt + 150
d <- rbind(a, extra); d <- d[order(d$time), ]
add("F03_BIN-001_extra_record_in_bin.csv", "BIN-001", "100 extra rows 150 s after a regular reading, glucose +30", "PersonA", d)

d <- a; k <- day_rows(6); d$time[k] <- d$time[k[1]] + 298 * (seq_along(k) - 1L); d$time_text <- stamp(d$time)
add("F04_TIME-004_298_second_spacing.csv", "TIME-004", "day 6 recorded at 298-second spacing", "PersonA", d)

d <- a; i <- pick(person_a, 40, 5); d$glucose[i[1:20]] <- "0"; d$glucose[i[21:40]] <- "999"
add("F05_VALUE-004_out_of_bound.csv", "VALUE-004", "20 readings set to 0 and 20 to 999", "PersonA", d)

d <- a; d$glucose[pick(person_a, 200, 6)] <- ""
add("F06_VALUE-002_blank_glucose.csv", "VALUE-002", "200 readings with blank glucose", "PersonA", d)

d <- a; d$time_text[pick(person_a, 50, 7)] <- "2025-02-30T25:61:00"
add("F07_TIME-001_unparseable_timestamp.csv", "TIME-001", "50 rows with an unparseable timestamp", "PersonA", d)

d <- a[c(unlist(lapply(8:14, day_rows)), unlist(lapply(1:7, day_rows))), ]
add("F08_TIME-003_file_order_not_time_order.csv", "TIME-003", "days 8 to 14 placed before days 1 to 7", "PersonA", d)

gone <- c(unlist(lapply(4:8, day_rows)), pick(person_a, 300, 9, keep = setdiff(seq_len(n), unlist(lapply(4:8, day_rows)))))
d <- a[-gone, ]
add("F09_COMPLETE_low_coverage.csv", "COMPLETE-001;COMPLETE-002", "5-day block and 300 scattered readings removed", "PersonA", d)

k <- day_rows(7)[13:24]; extra <- a[k, ]; extra$glucose <- as.character(person_a$value[k] + 25L)
d <- rbind(a, extra); d <- d[order(d$time, seq_len(nrow(d))), ]
add("F10_TIME-002_repeated_hour.csv", "TIME-002", "01:00 to 01:55 on day 7 repeated with glucose +25", "PersonA", d)

d <- a; k <- unlist(lapply(11:14, day_rows)); d$glucose[k] <- formatC(person_a$value[k] / 18.016, format = "f", digits = 1)
add("F11_FILE-003_unit_switch.csv", "FILE-003", "last 4 days in mmol/L under a mg/dL header", "PersonA", d)

token <- function(d) { d$glucose[d$glucose == "39"] <- "Low"; d$glucose[d$glucose == "401"] <- "High"; d }
add("F12A_VALUE-003_low_high_text_person_A.csv", "VALUE-003", "39 and 401 written as Low and High", "PersonA", token(a))
add("F12B_VALUE-003_low_high_text_person_B.csv", "VALUE-003", "39 and 401 written as Low and High", "PersonB", token(b))

d <- a; d$glucose[pick(person_a, 10, 13, keep = which(person_a$value >= 100 & person_a$value <= 140))] <- "401"
add("F13_VALUE-005_isolated_cap_value.csv", "VALUE-005", "10 isolated readings of 401 among readings near 120", "PersonA", d)

d <- a; k <- day_rows(10)[169:240]; d$glucose[k] <- d$glucose[k[1]]
add("F14_SIGNAL-002_flat_line.csv", "SIGNAL-002", "6 hours from 14:00 on day 10 held at one value", "PersonA", d)

extra <- a[day_rows(3), ]; extra$time <- extra$time + 62 * 60; extra$time_text <- stamp(extra$time); extra$tt <- extra$tt + 62 * 60
d <- rbind(a, extra)
add("F15_DUP-004_shifted_repeat.csv", "DUP-004", "day 3 repeated with timestamps shifted by 1 h 2 min, appended", "PersonA", d)

manifest <- do.call(rbind, written)
manifest$sha256 <- unname(tools::sha256sum(file.path(out_dir, manifest$file)))
write.csv(manifest, file.path(out_dir, "manifest.csv"), row.names = FALSE)

describe <- function(label, v) data.frame(
  person = label, readings = length(v), mean_glucose = round(mean(v), 2), cv_pct = round(100 * sd(v) / mean(v), 2),
  tir_70_180_pct = round(100 * mean(v >= 70 & v <= 180), 2), tbr_70_pct = round(100 * mean(v < 70), 2),
  tar_180_pct = round(100 * mean(v > 180), 2), low_39_pct = round(100 * mean(v == 39), 2), high_401_pct = round(100 * mean(v == 401), 2))
truth <- rbind(describe("A", person_a$value), describe("B", person_b$value))
write.csv(truth, file.path(out_dir, "reference_truth.csv"), row.names = FALSE)
print(truth, row.names = FALSE)
cat(sprintf("%d files written to %s\n", nrow(manifest), out_dir))
