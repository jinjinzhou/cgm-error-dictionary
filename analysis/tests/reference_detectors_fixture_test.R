#!/usr/bin/env Rscript
# Validates analysis/R/reference_detectors.R on the synthetic test files of the
# tool audit, whose injected errors are known from their construction
# (analysis/scripts/build_tool_audit_fixtures.R).
# Usage: Rscript analysis/tests/reference_detectors_fixture_test.R
suppressMessages(library(data.table))
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "reference_detectors.R"))
fixture_dir <- file.path(analysis_root, "tool_audit", "fixtures")

read_fixture <- function(file) {
  raw <- fread(file.path(fixture_dir, file), colClasses = "character", header = TRUE, showProgress = FALSE)
  egv <- raw[`Event Type` == "EGV"]
  token <- tolower(trimws(egv[["Glucose Value (mg/dL)"]]))
  glucose <- suppressWarnings(as.numeric(token))
  glucose[token %in% c("low", "lo")] <- 39; glucose[token %in% c("high", "hi")] <- 401
  data.table(patient_id = sub("_.*", "", file),
             timestamp = as.POSIXct(egv[["Timestamp (YYYY-MM-DDThh:mm:ss)"]], format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
             glucose = glucose, source_row = seq_len(nrow(egv)))
}
expected <- rbindlist(list(
  data.table(file = "R0A", entry = c("DUP-001", "VALUE-001", "TIME-003", "BIN-001", "TIME-004", "VALUE-002", "TIME-001", "VALUE-004", "VALUE-005", "VALUE-005", "VALUE-003", "VALUE-003"),
             what = c("", "", "", "", "", "", "", "", "isolated Low code", "isolated High code", "Low code", "High code"),
             records = c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 4, 48)),
  data.table(file = "F01", entry = c("DUP-001", "TIME-003"), what = "", records = c(288, 1)),
  data.table(file = "F02", entry = "VALUE-001", what = "", records = 200),
  data.table(file = "F03", entry = c("BIN-001", "TIME-004"), what = "", records = c(200, 0)),
  data.table(file = "F04", entry = c("TIME-004", "BIN-001"), what = "", records = c(2, 4)),
  data.table(file = "F05", entry = "VALUE-004", what = "", records = 40),
  data.table(file = "F06", entry = "VALUE-002", what = "", records = 200),
  data.table(file = "F07", entry = "TIME-001", what = "", records = 50),
  data.table(file = "F08", entry = "TIME-003", what = "", records = 1),
  data.table(file = "F10", entry = "VALUE-001", what = "", records = 24),
  data.table(file = "F11", entry = "VALUE-004", what = "", records = 1152),
  data.table(file = "F12A", entry = c("VALUE-003", "VALUE-003", "VALUE-002"), what = c("Low code", "High code", ""), records = c(4, 48, 0)),
  data.table(file = "F12B", entry = c("VALUE-003", "VALUE-003"), what = c("Low code", "High code"), records = c(12, 250)),
  data.table(file = "F13", entry = "VALUE-005", what = "isolated High code", records = 10),
  data.table(file = "F15", entry = c("BIN-001", "TIME-003", "DUP-001"), what = "", records = c(576, 1, 0))
))
files <- list.files(fixture_dir, pattern = "^(R0|F[0-9]).*[.]csv$")
results <- rbindlist(lapply(files, function(file) {
  cbind(file = sub("_.*", "", file), reference_detectors(read_fixture(file)))
}))
check <- merge(expected, results[, .(file, entry, what_found = what, found = records, participants)], by = c("file", "entry"), allow.cartesian = TRUE)
check <- check[what == "" | what == what_found]
check <- check[!(what == "" & entry %in% c("VALUE-003", "VALUE-005"))]
check[, ok := found == records]
print(check[, .(file, entry, what = what_found, expected = records, found, ok)], nrows = 200)
coverage <- results[entry == "COMPLETE-002" & file == "F09"]
cat(sprintf("\nF09 coverage check: participants below 70%% = %s (expected 1); %s\n", coverage$participants, coverage$note))
cat(sprintf("\n%d of %d checks passed\n", sum(check$ok), nrow(check)))

# Two clocks. The test files carry one clock, so a second clock (display time
# plus 7 hours) is added to the clean reference file and conflicts are injected.
base <- read_fixture(grep("^R0A", files, value = TRUE))
base[, system_time := timestamp + 7 * 3600]
inject <- function(rows, display_shift = 0, system_shift = 0) {
  extra <- base[rows]
  extra[, `:=`(timestamp = timestamp + display_shift, system_time = system_time + system_shift,
               source_row = nrow(base) + seq_len(.N))]
  rbind(base, extra)
}
far <- seq(100, by = 50, length.out = 20); near <- seq(2000, by = 50, length.out = 10)
cases <- list(
  clean          = list(data = base, anchor = TRUE),
  system_far     = list(data = inject(far, system_shift = 30 * 86400), anchor = TRUE),    # same display time, system time 30 days later
  system_near    = list(data = inject(near, system_shift = 2 * 3600), anchor = TRUE),     # same display time, system time 2 hours later
  display_far    = list(data = inject(far, display_shift = 30 * 86400), anchor = TRUE),   # same system time, display time 30 days later
  display_far_no_anchor = list(data = inject(far, display_shift = 30 * 86400), anchor = FALSE))
expected_clocks <- rbindlist(list(
  data.table(case = "clean", item = c("DUP-002", "DUP-002 near", "DUP-003", "DUP-003 near", "COMPLETE-001"), records = c(0, 0, 0, 0, 0)),
  data.table(case = "system_far", item = c("DUP-002", "DUP-002 near", "DUP-003", "DUP-003 near"), records = c(40, 0, 0, 0)),
  # a copy moved 2 hours on the system clock shares its system-time bin with the clean row 2 hours later
  data.table(case = "system_near", item = c("DUP-002", "DUP-002 near", "DUP-003", "DUP-003 near"), records = c(20, 20, 20, 20)),
  data.table(case = "display_far", item = c("DUP-002", "DUP-002 near", "DUP-003", "DUP-003 near", "COMPLETE-001"), records = c(0, 0, 40, 0, 0)),
  # without the system anchor the 20 moved copies stay in and open 20 gaps
  data.table(case = "display_far_no_anchor", item = c("DUP-002", "DUP-003", "COMPLETE-001"), records = c(0, NA, 20))
))
found_clocks <- rbindlist(lapply(names(cases), function(case) {
  result <- reference_detectors(cases[[case]]$data, system_anchor = cases[[case]]$anchor)
  result[, item := ifelse(grepl("^of these", what), paste(entry, "near"), entry)]
  cbind(case = case, result[entry %in% c("DUP-002", "DUP-003", "COMPLETE-001"), .(item, found = records)])
}))
check_clocks <- merge(expected_clocks, found_clocks, by = c("case", "item"), all.x = TRUE, sort = FALSE)
check_clocks[, ok := (is.na(records) & is.na(found)) | (!is.na(records) & !is.na(found) & records == found)]
cat("\nTwo-clock checks\n")
print(check_clocks[, .(case, entry = item, expected = records, found, ok)], nrows = 50)
cat(sprintf("\n%d of %d two-clock checks passed\n", sum(check_clocks$ok), nrow(check_clocks)))
if (!all(check$ok) || coverage$participants != 1 || !all(check_clocks$ok)) quit(status = 1)
