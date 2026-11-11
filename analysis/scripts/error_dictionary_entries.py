"""Hand-authored dictionary content layered on top of cgm_quality_checklist.yaml.

Everything that is governed (id, label, detection, parameters, action, certainty,
severity, status) comes from the YAML. This module adds what a drop-in
dictionary entry needs and the YAML does not carry:

  plain      one-sentence definition an analyst can read without the framework
  detector   minimal reference detector in R/dplyr against a plain data frame
             (columns: pid, ts, glucose, and where needed display_time,
             system_time, glucose_raw, src_order, sensor_id, transmitter_time)
  fixture    a tiny worked example: input rows and which ones the rule flags
  ml_impact  what the error does to a model trained on the data
  evidence   how the rule is verified: the synthetic test that exercises it,
             or a note saying what it needs and that no test exists yet
"""

DOMAINS = [
    ("file_schema", "File and schema",
     "The file has to open and say what its columns and units are before any rule about glucose can run."),
    ("identity_session", "Identity and session",
     "Whose reading this is, and which sensor produced it."),
    ("timestamp", "Timestamp",
     "When the reading happened, on which clock, and in which timezone. Dexcom exports carry two clocks: display time (what the user saw) and system time (the device's own clock)."),
    ("duplicate_conflict", "Duplicates and conflicts",
     "The same moment recorded more than once, or recorded with clocks that disagree. A 5-minute device can produce at most 288 readings a day; more than that is the usual first sign of this family."),
    ("glucose_value", "Glucose value",
     "What the number means. Dexcom reports 40 to 400 mg/dL and codes anything outside that as 39 or 401; those two values are censored states, not measurements."),
    ("signal_plausibility", "Signal plausibility",
     "Trajectories a sensor can produce but a body probably did not. None of these has a validated automatic detector; all default to review."),
    ("completeness", "Completeness",
     "What is missing, how much, and whether missingness depends on glucose itself."),
    ("transformation_analysis", "Transformation and analysis",
     "Errors the analyst introduces after the device: binning, interpolation, record weighting, windows, and metric definitions."),
    ("provenance_reproducibility", "Provenance and reproducibility",
     "Whether anyone can trace, repeat, and reverse what the cleaning did."),
    ("privacy_release", "Privacy and release",
     "What must never leave the protected environment."),
]

# What published QC work already reports for a rule. Keys are source ids from
# the evidence registry so the renderer can link them; numbers are as reported
# by the cited paper.
PRIOR_REPORTS = {
    "DUP-001": [
        ("CGM-WILLIAMSON-2025", "Duplicate and time-shifted uploads in a clinical data warehouse: 2,038 patients over two weeks, errors in 528; 25.7% of affected patients had a significant change in at least one metric and 11 crossed a clinical threshold after correction."),
        ("CGM-QOCGM-2025", "Handles duplicate timestamps in its preprocessing step."),
        ("INTEROP-AIREADI-V3", "AI-READI's public pipeline checks for duplicate records at conversion."),
    ],
    "DUP-004": [
        ("CGM-WILLIAMSON-2025", "The time-shifted upload is the second error class in the same study; resolution used device and observation identifiers and sequential context."),
    ],
    "ID-002": [
        ("CGM-WILLIAMSON-2025", "Duplication occurred both across and within device identifiers, motivating lineage-aware session checks."),
    ],
    "TIME-002": [
        ("CGM-GVC-CALC-2026", "GVC-Calc strips timezone information from timestamps on import."),
        ("DEVICE-DEXCOM-TIME-V3", "Dexcom documents systemTime and displayTime as two device clocks; displayTime follows the user's device settings."),
    ],
    "TIME-003": [
        ("INTEROP-AIREADI-V3", "AI-READI's sanity checks flag files whose start time is later than their end time."),
    ],
    "VALUE-001": [
        ("CGM-GVC-CALC-2026", "GVC-Calc keeps the first row of any duplicated timestamp, resolving conflicting values arbitrarily and without a log."),
    ],
    "VALUE-002": [
        ("INTEROP-AIREADI-V3", "The AI-READI example notebook shows how vendor-coded Low and High tokens must be handled before numeric analysis."),
    ],
    "VALUE-003": [
        ("CGM-GVC-CALC-2026", "GVC-Calc (Nature Metabolism, 2026) coerces glucose to numeric on import, so Low and High tokens become missing and are silently dropped; the article does not state this."),
        ("DEVICE-DEXCOM-EGV-V3", "Dexcom codes readings below 40 mg/dL as 39 and above 400 as 401."),
        ("INTEROP-AIREADI-V3", "AI-READI preserves the original Low and High tokens in its JSON representation rather than substituting numbers."),
    ],
    "VALUE-004": [
        ("INTEROP-AIREADI-V3", "AI-READI's sanity checks flag negative glucose values."),
        ("CGM-GLU-2020", "GLU includes outlier detection with user-configurable thresholds."),
    ],
    "SIGNAL-003": [
        ("CLIN-CGM-RESEARCH-BEST-PRACTICES-2024", "Nature Metabolism 2024 comment: sensor accuracy is reduced during warm-up, under external compression, and with medication interference, and algorithm updates can occur mid-study."),
        ("SIGNAL-COMPRESSION-2022", "A supervised detector for compression artifacts on CGM sensors; establishes the artifact and its overnight timing."),
    ],
    "COMPLETE-001": [
        ("CGM-GVC-CALC-2026", "GVC-Calc segments wear periods at gaps over 45 minutes and auto-detects the sampling interval as the median gap; both are silent defaults."),
        ("CGM-GLU-2020", "GLU's quality control excludes days with insufficient data and reports gaps."),
        ("CGM-QOCGM-2025", "QoCGM handles missing data explicitly in batch preprocessing."),
    ],
    "COMPLETE-002": [
        ("CLIN-CGM-RESEARCH-BEST-PRACTICES-2024", "Nature Metabolism 2024 comment: reliable interpretation of consensus metrics needs 14 consecutive days with at least 70% of data collected, and missing data from outpatient wear must be accounted for statistically."),
        ("MISSING-DURATION-2026", "Monitoring duration and missing data change downstream CGM analyses; motivates a coverage threshold."),
        ("MISSING-COVERAGE-BIAS-2026", "Biases in glucose metrics relate directly to low CGM coverage across diverse populations."),
    ],
    "COMPLETE-003": [
        ("MISSING-WEARABLE-2024", "Missing-data statistics reveal non-random data loss in wearable diabetes monitoring."),
        ("CGM-MISSING-METRICS-2025", "Imputation strategy changes metric accuracy when missingness is structured."),
    ],
    "ANALYSIS-002": [
        ("CGM-GVC-CALC-2026", "GVC-Calc linearly interpolates every gap up to 45 minutes onto a regular grid before computing any metric; longer gaps start a new wear period."),
        ("CGM-MISSING-IMPUTATION-2026", "Imputation of missing CGM data is itself an analytic choice with measurable effects."),
    ],
    "ANALYSIS-003": [
        ("CGM-IGLU-2021", "iglu computes reading-based metrics and expects preprocessed, regularly sampled input."),
    ],
    "ANALYSIS-005": [
        ("CLIN-CGM-RESEARCH-BEST-PRACTICES-2024", "Nature Metabolism 2024 comment: proprietary AGP metrics differ across devices, so export raw CSV values and compute metrics uniformly; a change of 5 absolute points in time in range is clinically relevant for an individual, 3 points between groups."),
        ("CGM-GVC-CALC-2026", "GVC-Calc reports alternative implementations of the same metric side by side (for example two ADRR variants), which is the declared-definition practice this rule asks for."),
        ("CGM-AGATA-2023", "AGATA warns that detrending changes CGM-derived metrics and should not be a default preprocessing step."),
        ("CLIN-TIR-2019", "Consensus thresholds for TIR, TBR, and TAR that every metric definition should cite."),
    ],
    "PROV-002": [
        ("DQ-OHDSI-2021", "The OHDSI Data Quality Dashboard writes machine-readable results with status and failure reason for every check."),
    ],
}

# Problems no entry covers yet. Candidates for new entries.
CANDIDATE_RULES = [
    ("Days with more than 288 readings", "A 5-minute device cannot produce more than 288 readings in a day. A direct per-day count catches duplication that DUP-001 to BIN-001 miss, since those rules only see it indirectly.", "duplicate_conflict"),
    ("Unmapped or many-to-one participant identifiers", "When a study identifier is joined to a source identifier, some source ids may not map and one study id may map to several source ids. ID-001 does not cover the many-to-one case.", "identity_session"),
    ("Dual-clock conflicts longer than 24 hours", "DUP-002 and DUP-003 have no time limit. The VHA pipeline removed only conflicts within 24 hours; longer ones, for example after travel across time zones, were neither removed nor flagged there and reached TIME-004, BIN-001 and VALUE-005.", "timestamp"),
    ("Unused device lineage fields", "Exports often carry a transmitter id, transmitter time, and upload or generation fields. These are exactly the fields DUP-001, DUP-004, and ID-002 ask for, and pipelines rarely use them.", "identity_session"),
    ("Sensor sessions", "Sensor session boundaries (each sensor is worn for a fixed number of days) would give ANALYSIS-002 and SIGNAL-003 the context they lack.", "completeness"),
    ("Sparse periods at the start and end of a data extract", "Readings far before or after the main collection period can be sparse. No entry sets an inclusion window.", "completeness"),
    ("Raw-versus-cleaned smoothness check", "Per-participant mean absolute first and second differences and RMSSD, compared between raw and cleaned data, check the cleaning itself. This is an outcome of cleaning, not a rule, and belongs in a consequence analysis.", "transformation_analysis"),
]

# Shared helper shown once at the top of the detector section.
HELPER = """# Shared helper: canonical 5-minute bin (UTC epoch origin, floor, [start, start+5min))
bin5 <- function(t) as.POSIXct(floor(as.numeric(t) / 300) * 300, tz = "UTC")"""

ENTRIES = {
    # ------------------------------------------------------------ file_schema
    "FILE-001": dict(
        plain="The file cannot be read to the end, so you do not know what you are missing.",
        detector="""files <- list.files(dir, "\\\\.parquet$", full.names = TRUE)
opens <- vapply(files, function(f)
  !inherits(try(arrow::open_dataset(f)$schema, silent = TRUE), "try-error"),
  logical(1))
if (any(!opens)) stop("Unreadable file(s): ", paste(files[!opens], collapse = ", "))
# default action: stop the whole run; fix or remove the file, then re-run""",
        ml_impact="Silent loss of whole participants or periods biases the training population before any modeling starts.",
        evidence=dict(
                      synthetic="A deliberately malformed Parquet fixture is detected and stops the audit.",
                      note="Default action: stop the whole run (not quarantine one file and continue)."),
    ),
    "FILE-002": dict(
        plain="A column you need is absent, renamed, retyped, or hidden somewhere unexpected.",
        detector="""required <- c("pid", "ts", "glucose")      # after applying your column mapping
missing  <- setdiff(required, names(cgm))
stopifnot(length(missing) == 0)""",
        ml_impact="A silently renamed column turns into a wrong join or a wrong feature; the model trains on the wrong grain without an error.",
        evidence=dict(
                      synthetic="A missing mapped field stops the audit.",
                      note="Default action: stop the whole run."),
    ),
    "FILE-003": dict(
        plain="You do not know whether glucose is in mg/dL or mmol/L, or the unit changes mid-file.",
        detector="""# Declare the unit once. Never infer it from the value range.
stopifnot(unit %in% c("mg/dL", "mmol/L"))
if (unit == "mmol/L") cgm$glucose <- cgm$glucose * 18
# Flag (do not convert) an hour or more of readings that fit the other unit
lo <- if (unit == "mg/dL") 39 / 18 else 39; hi <- if (unit == "mg/dL") 401 / 18 else 401
cgm |> arrange(pid, ts) |> group_by(pid) |>
  mutate(run = consecutive_id(glucose >= lo & glucose <= hi)) |>
  group_by(pid, run) |> filter(all(glucose >= lo & glucose <= hi), n() >= 12)""",
        fixture=dict(columns=["glucose", "unit", "flag"],
                     rows=[["180", "mg/dL", ""], ["10.0", "mmol/L", "convert ×18 → 180"], ["7.2", "(missing)", "FILE-003: unit unknown"]]),
        ml_impact="An 18-fold scale error in part of the data is catastrophic for any model and invisible to most loss curves.",
        evidence=dict(synthetic="Unit-dependent checks are skipped when the unit is unknown rather than guessed. The four mmol/L days in tool-audit test file F11 are flagged as two runs (1,128 of 1,152 readings); no other test file is flagged."),
    ),
    # ------------------------------------------------------- identity_session
    "ID-001": dict(
        plain="The participant identifier is missing, malformed, or disagrees with where the file came from.",
        detector="""cgm |> filter(is.na(pid) | trimws(pid) == "")""",
        ml_impact="Records with no owner cannot be split by participant; they leak across train and test folds.",
        evidence=dict(synthetic="One injected missing identifier recovered (1 record)."),
    ),
    "ID-002": dict(
        plain="Two sensors or devices report for the same person at the same time, so the person has more than one glucose trace.",
        detector="""cgm |> group_by(pid, sensor_id) |>
  summarise(start = min(ts), end = max(ts), .groups = "drop") |>
  arrange(pid, start) |> group_by(pid) |>
  mutate(overlap_min = as.numeric(lag(end) - start, units = "mins")) |>
  filter(overlap_min > 15)          # needs a lineage column; otherwise cannot run""",
        ml_impact="Overlapping streams double-count exposure time and give a model two conflicting targets for one timestamp.",
        evidence=dict(note="Needs a sensor or transmitter identifier column; the rule cannot run without one. No synthetic test yet."),
    ),
    # -------------------------------------------------------------- timestamp
    "TIME-001": dict(
        plain="The timestamp is empty or cannot be parsed into a real instant.",
        detector="""# Parse with an explicit format and timezone, then:
cgm |> filter(is.na(ts))""",
        ml_impact="Unparseable times drop rows or, worse, parse to a default date and stack readings on one day.",
        evidence=dict(synthetic="One injected missing timestamp recovered (1 record)."),
    ),
    "TIME-002": dict(
        plain="The clock jumped by about an hour, or the file is in local time when it claims UTC, so daily profiles are shifted.",
        detector="""cgm |> arrange(pid, src_order) |> group_by(pid) |>
  mutate(d_ts = as.numeric(ts - lag(ts), units = "secs"),
         d_tx = transmitter_time - lag(transmitter_time)) |>
  filter(abs(d_ts - d_tx) >= 60)    # |d_ts - d_tx| ≈ 3600 s is a DST-shaped shift""",
        ml_impact="Hour-of-day and meal-time features are wrong by an hour for part of the record; the model learns a blurred circadian pattern.",
        evidence=dict(synthetic="Time-semantics test passes on a deterministic fixture. Tool-audit test file F10 (a repeated hour) is not yet flagged as TIME-002 by the reference detectors."),
    ),
    "TIME-003": dict(
        plain="Time goes backwards within a participant's file even though the device clock kept moving forward.",
        detector="""cgm |> arrange(pid, src_order) |> group_by(pid) |>
  filter(ts < lag(ts))""",
        fixture=dict(columns=["src_order", "ts", "glucose", "flag"],
                     rows=[["1", "08:00", "150", ""], ["2", "08:05", "152", ""], ["3", "07:10", "151", "TIME-003"], ["4", "08:10", "155", ""]]),
        ml_impact="Sequence models assume monotone time; a reversal corrupts every lag feature around it.",
        evidence=dict(synthetic="Detected by the reference detectors in the tool-audit test files F01 and F08 (one reversal each); none flagged in the clean reference file R0A."),
    ),
    "TIME-004": dict(
        plain="A reading is stamped one to three seconds before a 5-minute boundary, so it lands in the wrong bin and looks like a duplicate of the reading before it.",
        detector="""cgm |> mutate(bin = bin5(display_time)) |> group_by(pid, bin) |>
  mutate(span   = as.numeric(max(display_time) - min(display_time), units = "secs"),
         latest = display_time == max(display_time)) |>   # latest reading within its own bin
  ungroup() |>
  filter(span >= 297, span < 300, latest) |>
  mutate(display_time_corrected = display_time + (300 - span))""",
        fixture=dict(columns=["display_time", "bin", "span (s)", "flag"],
                     rows=[["08:00:02", "08:00", "", ""], ["08:04:59", "08:00", "297", "TIME-004 → 08:05:02"], ["08:10:01", "08:10", "", ""]]),
        ml_impact="Without the correction, one reading per affected 5-minute slot is discarded; the model sees a spurious gap.",
        evidence=dict(synthetic="Detected by the reference detectors in the tool-audit test file F04 (2 records); none flagged in F03, where the extra reading is not near a bin boundary."),
    ),
    # ------------------------------------------------------ duplicate_conflict
    "DUP-001": dict(
        plain="The same reading appears twice: same person, same display time, same system time, same glucose.",
        detector="""cgm |> group_by(pid, display_time, system_time, glucose) |>
  mutate(n = n(), keep = row_number(src_order) == 1) |> ungroup() |>
  filter(n > 1, !keep)              # rows to exclude""",
        fixture=dict(columns=["display_time", "system_time", "glucose", "flag"],
                     rows=[["08:00", "08:00", "150", "keep"], ["08:00", "08:00", "150", "DUP-001 exclude"], ["08:05", "08:05", "152", ""]]),
        ml_impact="Duplicated rows overweight some states and, if the copy lands in a different fold, leak the training set into the test set.",
        evidence=dict(
                      synthetic="One injected duplicate recovered (1 record)."),
    ),
    "DUP-002": dict(
        plain="One display-time slot maps to two different system-time slots, so the device recorded the same displayed moment on two different internal clocks. Possible causes include a display clock set back (end of daylight saving time, travel west, a manual correction) and readings stored again with a different system time, for example after an upload from another device.",
        detector="""cgm |> mutate(db = bin5(display_time), sb = bin5(system_time)) |>
  group_by(pid, db) |> filter(n_distinct(sb) > 1)       # whole group is the conflict""",
        fixture=dict(columns=["display_time", "system_time", "glucose", "flag"],
                     rows=[["08:00", "08:00", "150", "DUP-002 group"], ["08:00", "09:00", "150", "DUP-002 group"], ["08:05", "08:05", "152", ""]]),
        ml_impact="Time-shifted copies of a segment put the same trajectory at two times; the model learns a pattern that never happened once.",
        evidence=dict(
                      synthetic="Deterministic fixture: positive, negative, missing-time, and immutability cases pass."),
    ),
    "DUP-003": dict(
        plain="One system-time slot maps to two different display-time slots: the mirror image of DUP-002. Possible causes include a change of the device time or time zone (travel, daylight saving, a manual correction) and two display devices set to different times.",
        detector="""cgm |> mutate(db = bin5(display_time), sb = bin5(system_time)) |>
  group_by(pid, sb) |> filter(n_distinct(db) > 1)""",
        ml_impact="Same as DUP-002: a segment appears at two clock times.",
        evidence=dict(
                      synthetic="Deterministic fixture passes."),
    ),
    "DUP-004": dict(
        plain="A run of readings is repeated later with a fixed offset, such as exactly one hour or one day, which is what a re-uploaded file with a clock change looks like.",
        detector="""# For each pid: follow each reading to the one 5 min later (copies may
# interleave with the original readings), then compare glucose runs:
#   shifts 60, 300, 1440 min: flag >= 12 identical readings
#   any other shift (found from repeated 36-reading windows): flag >= 36
# Not reported: runs of Low/High codes (39/401), runs with < 3 distinct
# values (flat lines are SIGNAL-002), overlapping windows.
# Reference implementation: analysis/R/cgm_quality_handlers.R, detect_fixed_shift_sequences()""",
        ml_impact="A copied day inflates apparent stability and can leak an identical sequence across a time-based split.",
        evidence=dict(synthetic="45 of 45 injected sequences recovered; a day repeated with a 62-minute shift found. Background recurrence: 0 candidates in 50 iid, 50 autocorrelated, 50 low-innovation and 50 flat 7-day traces; exactly daily-periodic stress traces are flagged, by design. No finding in the 17 other tool-audit files.",
                      note="Runs in both audit engines; a finding goes to review by a person and changes no data."),
    ),
    # ----------------------------------------------------------- glucose_value
    "VALUE-001": dict(
        plain="Two different glucose values at exactly the same person and timestamps.",
        detector="""cgm |> group_by(pid, display_time, system_time) |>
  filter(n_distinct(glucose) > 1)""",
        fixture=dict(columns=["display_time", "system_time", "glucose", "flag"],
                     rows=[["08:00", "08:00", "150", "VALUE-001 group"], ["08:00", "08:00", "212", "VALUE-001 group"]]),
        ml_impact="Two labels for one input; whichever row survives an arbitrary dedup decides the target.",
        evidence=dict(
                      synthetic="One injected group recovered (2 records)."),
    ),
    "VALUE-002": dict(
        plain="The glucose field is empty, non-numeric, or a code nobody recognizes.",
        detector="""codes <- c("Low", "High", "LO", "HI")
cgm |> filter(is.na(glucose_raw) | glucose_raw == "" |
              (!glucose_raw %in% codes &
               is.na(suppressWarnings(as.numeric(glucose_raw)))))""",
        ml_impact="Coerced to NA these are just missing; coerced to 0 they become severe hypoglycemia.",
        evidence=dict(
                      synthetic="One injected unrecognized token recovered."),
    ),
    "VALUE-003": dict(
        plain="The device said Low or High instead of a number, or wrote its numeric code for Low or High (39 and 401 mg/dL in Dexcom exports). It is a censored reading, not a measurement of 39 or 401.",
        detector="""cgm |> mutate(
  censor  = case_when(glucose_raw %in% c("Low", "LO", "39")   ~ "low",   # 39/401: only where the
                      glucose_raw %in% c("High", "HI", "401") ~ "high"), # device writes numeric codes
  glucose = case_when(censor == "low"  ~ 39,
                      censor == "high" ~ 401,
                      TRUE ~ suppressWarnings(as.numeric(glucose_raw))))
# Keep `censor`. Re-run metrics with 40/400 and with exclusion as sensitivity analyses.""",
        fixture=dict(columns=["glucose_raw", "censor", "glucose (primary)", "sensitivity"],
                     rows=[["Low", "low", "39", "40 · excluded"], ["High", "high", "401", "400 · excluded"], ["180", "", "180", "180"]]),
        ml_impact="Treating 39 and 401 as exact values puts a hard floor and ceiling on the target; a regression model learns to predict the cap. Keep the censor flag as a feature or use a censored loss.",
        evidence=dict(
                      synthetic="One Low and one High state preserved (2 records, warning)."),
    ),
    "VALUE-004": dict(
        plain="A glucose value below 39 or above 401 mg/dL, outside anything the device can report.",
        detector="""cgm |> filter(glucose < 39 | glucose > 401)""",
        fixture=dict(columns=["glucose", "flag"],
                     rows=[["12", "VALUE-004"], ["39", "censored, see VALUE-003"], ["180", ""], ["450", "VALUE-004"]]),
        ml_impact="Impossible extremes dominate squared-error losses and create false severe events in classification targets.",
        evidence=dict(
                      synthetic="Two injected values recovered."),
    ),
    "VALUE-005": dict(
        plain="A 39 or 401 with no reading in the 15 minutes before or after it that is within 60 mg/dL of the cap.",
        detector="""# Parameters: window_minutes = 15, cap_distance_mg_dl = 60
caps <- cgm |> filter(glucose %in% c(39, 401)) |>
  mutate(cap = if_else(glucose == 39, 40, 400))
support <- caps |>
  inner_join(cgm |> select(pid, ts2 = ts, g2 = glucose), by = "pid",
             relationship = "many-to-many") |>
  filter(ts2 != ts,
         abs(as.numeric(ts2 - ts, units = "mins")) <= 15,   # neighbor = within the time window
         g2 >= 39, g2 <= 401,                                # and a real device reading
         abs(g2 - cap) <= 60) |>                             # and close to the cap
  distinct(pid, ts)
isolated <- caps |> anti_join(support, by = c("pid", "ts"))  # flagged for sensitivity analysis""",
        fixture=dict(columns=["ts", "glucose", "flag"],
                     rows=[["07:50", "68", ""], ["07:55", "52", "supports the 39 (within 15 min, within 60 of 40)"], ["08:00", "39", "kept"],
                           ["", "", ""],
                           ["07:55", "190", "within 15 min but 150 above the cap"], ["08:00", "39", "VALUE-005 isolated"], ["08:05", "185", "within 15 min but 145 above the cap"],
                           ["", "", ""],
                           ["07:40", "70", "close to the cap but 20 min away"], ["08:00", "39", "VALUE-005 isolated"], ["08:20", "75", "close to the cap but 20 min away"]]),
        ml_impact="An isolated cap is either a real severe excursion or a startup artifact; deleting it removes the rarest and most clinically important class from the training data. Flag, do not drop, and test both.",
        evidence=dict(synthetic="Verified on a deterministic fixture: six valid but far neighbors do not support a 39, a close reading 20 minutes away does not, a close reading 12 minutes away does.",),
    ),
    "BIN-001": dict(
        plain="After the boundary shift, a 5-minute slot still holds more than one reading for the same person.",
        detector="""# on rows left after DUP-001 copies, VALUE-001, DUP-002/003 and VALUE-004 are set aside
cgm |> mutate(bin = bin5(display_time_corrected)) |>
  group_by(pid, bin) |> filter(n() > 1)            # whole bin is the conflict group""",
        fixture=dict(columns=["display_time", "bin", "glucose", "flag"],
                     rows=[["08:00:02", "08:00", "150", "BIN-001 group"], ["08:02:40", "08:00", "171", "BIN-001 group"], ["08:05:01", "08:05", "152", ""]]),
        ml_impact="Two readings in one slot force an arbitrary choice or an average at exactly the model's sampling resolution; whichever survives shapes the lag features around it.",
        evidence=dict(
                      synthetic="Deterministic fixture: boundary, negative, missing-time, and immutability cases pass."),
    ),
    # ------------------------------------------------------ signal_plausibility
    "SIGNAL-001": dict(
        plain="Glucose changed faster than physiology and the sensor's own lag plausibly allow.",
        detector="""cgm |> arrange(pid, ts) |> group_by(pid) |>
  mutate(rate = (glucose - lag(glucose)) / as.numeric(ts - lag(ts), units = "mins")) |>
  filter(abs(rate) > 5)             # candidates only; never auto-delete""",
        ml_impact="Spikes are exactly what an anomaly or hypoglycemia model needs to learn; blanket removal deletes true positives.",
        evidence=dict(note="No validated threshold. The 5 mg/dL/min candidate value is a screening convention only."),
    ),
    "SIGNAL-002": dict(
        plain="The same value repeats for an hour or more at the normal cadence: a frozen sensor, or a genuinely flat night.",
        detector="""cgm |> arrange(pid, ts) |> group_by(pid) |>
  mutate(run = consecutive_id(glucose)) |> group_by(pid, run) |>
  summarise(minutes = as.numeric(max(ts) - min(ts), units = "mins"),
            value = first(glucose), .groups = "drop") |>
  filter(minutes >= 60)""",
        fixture=dict(columns=["ts", "glucose", "flag"],
                     rows=[["02:00", "112", "run start"], ["02:05 … 03:10", "112 ×14", "SIGNAL-002 candidate (70 min)"], ["03:15", "114", ""]]),
        ml_impact="Frozen runs teach a forecasting model that persistence is safe and shrink estimated variability.",
        evidence=dict(note="No validated duration threshold; 60 minutes is a candidate."),
    ),
    "SIGNAL-003": dict(
        plain="A sudden low or an unstable stretch that matches a known device situation: sleeping on the sensor, the first hours after insertion, or a calibration.",
        detector="""# No deterministic detector. Needs sensor start time, posture or sleep,
# device status, or a fingerstick to adjudicate. Screen with SIGNAL-001 and
# VALUE-003 output and route candidate windows to manual review.""",
        ml_impact="Compression lows are the classic false hypoglycemia label in overnight data; a model trained on them alarms on posture.",
        evidence=dict(note="Needs auxiliary context fields (for example sensor session or calibration records). No synthetic test yet."),
    ),
    # ------------------------------------------------------------ completeness
    "COMPLETE-001": dict(
        plain="Readings are farther apart than 5 minutes, or a gap is longer than 15 minutes.",
        detector="""cgm |> arrange(pid, ts) |> group_by(pid) |>
  mutate(gap_min = as.numeric(ts - lag(ts), units = "mins")) |>
  filter(gap_min > 15)""",
        fixture=dict(columns=["ts", "gap (min)", "flag"],
                     rows=[["08:00", "", ""], ["08:05", "5", ""], ["08:40", "35", "COMPLETE-001"], ["08:45", "5", ""]]),
        ml_impact="Fixed-length windows silently span gaps; the model reads 30 minutes of nothing as 30 minutes of the last value.",
        evidence=dict(
                      synthetic="One injected gap over 15 minutes recovered (warning)."),
    ),
    "COMPLETE-002": dict(
        plain="A participant wore the sensor for too little of the analysis window to trust their summary metrics.",
        detector="""# dataset profile:  analysis_window: {days: 14, anchor: first_reading}
cgm |> group_by(pid) |>
  mutate(start = min(ts)) |>
  filter(ts < start + lubridate::days(14)) |>
  summarise(coverage = n_distinct(floor(as.numeric(ts - start, units = "mins") / 5))
                       / (14 * 288)) |>
  filter(coverage < 0.70)           # report; do not exclude by default
# Reference implementation: analysis/R/cgm_coverage_checks.R, compute_window_coverage()""",
        ml_impact="Low-coverage participants have noisy targets and biased means; report coverage as a feature or weight rather than dropping them.",
        evidence=dict(
                      synthetic="Both audit engines flag the participants below 70% of a declared 14-day window on a deterministic fixture; duplicates and readings after the window do not count."),
    ),
    "COMPLETE-003": dict(
        plain="Gaps are more likely after certain glucose values or at certain hours, so the missing data are not missing at random.",
        detector="""cgm |> arrange(pid, ts) |> group_by(pid) |>
  mutate(gap_next = as.numeric(lead(ts) - ts, units = "mins") > 5.5,
         range    = cut(glucose, c(-Inf, 54, 70, 180, 250, Inf)),
         hour     = lubridate::hour(ts)) |> ungroup() |>
  group_by(range) |>
  summarise(gap_risk = mean(gap_next, na.rm = TRUE), n = n())""",
        ml_impact="If lows precede gaps, every imputation and every time-in-range label is biased in the direction that hides hypoglycemia.",
        evidence=dict(synthetic="Selective-missingness test passes on deterministic fixtures."),
    ),
    # ---------------------------------------------------- transformation_analysis
    "ANALYSIS-001": dict(
        plain="Different steps of the pipeline round timestamps into bins differently, so a reading can belong to two bins or none.",
        detector="""# Declare once, reuse everywhere:
bin5 <- function(t) as.POSIXct(floor(as.numeric(t) / 300) * 300, tz = "UTC")
# origin 1970-01-01T00:00:00Z · floor · left-closed, right-open · UTC""",
        ml_impact="Inconsistent binning creates phantom duplicates and gaps at exactly the resolution the model samples.",
        evidence=dict(
                      synthetic="Cross-stage contract mismatches detected on exact boundary fixtures."),
    ),
    "ANALYSIS-002": dict(
        plain="A value was invented across a gap that is too long, or across a sensor change.",
        detector="""# analysis/R/cgm_interpolation_checks.R
grid <- gap_aware_grid(raw, "pid", "ts", "glucose",
                       interval_minutes = 5, max_gap_minutes = 15,
                       session_col = "sensor_id")
# segments break at gap > 15 min or a sensor change; approx() runs inside a
# segment only, so nothing is invented across a gap
flags <- detect_interpolation_across_gaps(raw, derived, "pid", "ts",
                                          max_gap_minutes = 15,
                                          session_col = "sensor_id")""",
        ml_impact="Interpolated stretches are smooth and predictable; a forecaster trained on them looks better than it is.",
        evidence=dict(synthetic="A naive grid across a 40-minute gap, a sensor change and the series ends was flagged; the gap-aware grid had no flags and kept every raw reading."),
    ),
    "ANALYSIS-003": dict(
        plain="Percent-of-readings was reported as percent-of-time although the readings are not evenly spaced.",
        detector="""in_range <- glucose >= 70 & glucose <= 180
tir_readings <- mean(in_range)
w <- pmin(as.numeric(lead(ts) - ts, units = "mins"), 15)     # bounded interval weights
tir_time <- sum(w * in_range, na.rm = TRUE) / sum(w, na.rm = TRUE)
# report both; they diverge when sampling is irregular""",
        ml_impact="Any label derived from reading counts inherits the missingness pattern of the sensor.",
        evidence=dict(
                      synthetic="Two interval-irregularity warnings on 90 records.",
                      note="Currently the audit only warns. The goal is to recalculate the metrics with time weighting and report both."),
    ),
    "ANALYSIS-004": dict(
        plain="Raw and cleaned metrics were computed over different windows, so the difference is the window and not the cleaning.",
        detector="""anchor <- raw |> group_by(pid) |>
  summarise(t0 = min(ts), t1 = t0 + lubridate::days(180))
raw_w     <- raw     |> inner_join(anchor, by = "pid") |> filter(ts >= t0, ts < t1)
cleaned_w <- cleaned |> inner_join(anchor, by = "pid") |> filter(ts >= t0, ts < t1)""",
        ml_impact="A before-and-after evaluation of a cleaning step is meaningless without a common window.",
        evidence=dict(
                      synthetic="Raw-anchored pairing verified in the companion workflow."),
    ),
    "ANALYSIS-005": dict(
        plain="Time in range, thresholds, GMI, or a smoothing step is defined differently in the code, the tables, and the text.",
        detector="""thresholds <- list(tir = c(70, 180), titr = c(70, 140),
                   tbr = 70, tbr_level2 = 54, tar = 180, tar_level2 = 250,
                   cv_target = 36)
# One versioned definition file. Every table cites its version.
# Any detrending, smoothing, clipping, or winsorization is declared and sensitivity-tested.""",
        ml_impact="A target defined two ways is two targets; the model fits whichever one the training split happened to use.",
        evidence=dict(synthetic="Range boundaries and metric partition invariants verified on the synthetic smoke fixture.",
                      note="Not yet: declaring smoothing or other transformations, comparing definitions between runs, or inspecting downstream code and reports."),
    ),
    # --------------------------------------------- provenance_reproducibility
    "PROV-001": dict(
        plain="The cleaned data replaced the raw data, or the removed rows are gone without a record of what they were.",
        detector="""stopifnot(cleaned_path != raw_path)
issue_log <- excluded |>
  select(pid, ts, glucose, rule_id, action, reason, run_id)   # one row per removed record
arrow::write_parquet(issue_log, file.path(out, "cleaning_log.parquet"))""",
        ml_impact="Without the raw layer you cannot re-clean when a rule changes, and you cannot test whether cleaning improved the model.",
        evidence=dict(
                      synthetic="Input checksums unchanged after every audit and cleaning run.",
                      note="Limitation: the code cannot make the raw storage read-only; that needs local access controls."),
    ),
    "PROV-002": dict(
        plain="You cannot say which input, which rule versions, and which parameters produced a given cleaned file.",
        detector="""manifest <- list(
  input_sha256      = digest::digest(file = raw_path, algo = "sha256"),
  checklist_version = "0.3.0", software_version = ver, run_id = run_id,
  parameters        = params)
yaml::write_yaml(manifest, file.path(out, "run_manifest.yaml"))""",
        ml_impact="A model card that cannot name its data lineage cannot be audited.",
        evidence=dict(synthetic="Run manifests, row counts, and checksums verified on synthetic fixtures.",
                      note="Limitation: the code commit, the audit's R and package versions, and a dataset changelog are not recorded."),
    ),
    "PROV-003": dict(
        plain="Running the same code on the same input twice gives different counts or metrics.",
        detector="""# analysis/scripts/check_idempotence.R RUN_A RUN_B  (exit 0 identical, 1 not)
cmp <- compare_run_directories(run_a, run_b, tolerance = 1e-6)
# tables compared after sorting rows; run ids, run times and fingerprints of
# generated files excluded
stopifnot(all(cmp$identical))""",
        ml_impact="Non-deterministic preprocessing makes every model comparison confounded by the run.",
        evidence=dict(synthetic="Repeat in-memory, partitioned and approved-pipeline runs on identical inputs were identical; a changed reading was detected."),
    ),
    # ---------------------------------------------------------- privacy_release
    "PRIVACY-001": dict(
        plain="Something that could identify a person is still in the files you are about to share.",
        detector="""# Release preflight, fail closed:
#   enumerate every file and check its checksum against a signed manifest
#   block record-level file types (parquet, csv, rds) from the release set
#   scan file names and text for identifier, date, and device-id patterns
#   require an explicit false declaration for each risk and an approved review""",
        ml_impact="A leaked identifier in a public training set is unrecoverable; the dataset has to be withdrawn.",
        evidence=dict(synthetic="Safe and risky release fixtures behave as expected."),
    ),
}
