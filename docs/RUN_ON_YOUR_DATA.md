# Running the audit on your own data

This guide takes a CGM dataset from a file to an audit report and, if you
approve, a cleaned copy. Nothing in this repository ever changes your input
file. Allow about 30 minutes the first time.

To do the same in a conversation with a coding agent (Claude Code or
Codex), see `AGENT_WORKFLOW.md`.

## 0. Install

```bash
git clone https://github.com/jinjinzhou/cgm-error-dictionary
cd cgm-error-dictionary
Rscript setup.R
```

`setup.R` installs any missing R packages (arrow, data.table, digest, dplyr,
tidyr, rlang, yaml, jsonlite, tzdb, and ggplot2 for the paper's Figure S2)
into your user library. Run
`Rscript examples/synthetic_setup/run_all.R` once to confirm that everything
works on synthetic data before you use real data.

The tests in `analysis/tests/` are a different thing: they check that the code
itself gives the right answers, on small synthetic files whose answers are
known in advance. They are for anyone who changes the code (see "Running the
checks" in the README). You do not need them to audit your data; the audit's
report is about your data, and the tests are about the program.

## 1. Put your data in Parquet

The audit reads Parquet: one file, or a folder of `.parquet` files. Your table
needs at least three columns, under any names:

| Role | Example | Required |
|---|---|---|
| Participant identifier | `patient_id` | yes |
| Time of the reading | `timestamp` | yes |
| Glucose | `glucose` | yes |
| Glucose exactly as the source wrote it, for example the text `Low` | `glucose_original` | no |
| Low or High status | `glucose_censor` (`low`, `high`, `none`) | no |

If your data are in CSV, convert them first, for example in R:

```r
arrow::write_parquet(read.csv("my_cgm.csv"), "my_cgm.parquet")
```

Keep your data, and every output, in a folder **outside** this repository,
in storage approved for those data. Never commit data to the repository.
For example:

```text
~/Projects/
├── cgm-error-dictionary/          <- this repository: code only, run commands from here
└── my_cgm_audit/                  <- your project folder, in approved storage
    ├── cgm.parquet                <- your data (or a folder of .parquet files)
    ├── analyst_intake.csv         <- copied from examples/synthetic_setup/, answers filled in
    ├── dataset_profile.generated.yaml   <- written in step 3
    └── results/                   <- written in steps 4 and 5
```

With this layout the intake answer for `input_path` is `cgm.parquet` and for
`output_directory` is `results`, because paths are read relative to the
intake file.

## 2. Answer the intake questions

Copy `examples/synthetic_setup/analyst_intake.csv` into your data folder and
change only the `answer` column. Paths are read relative to the intake file.

| Field | What to write |
|---|---|
| `project_name` | A short name for the audit |
| `input_path` | The Parquet file or folder, for example `cgm.parquet` |
| `patient_id_column`, `timestamp_column`, `glucose_column` | Your column names |
| `glucose_original_column`, `glucose_censor_column` | Your column names, or leave blank |
| `system_time_column` | The device's second clock (for example Dexcom `systemTime`), or leave blank; DUP-002 and DUP-003 run only when it is given, and DUP-001 and VALUE-001 then compare both clocks |
| `glucose_unit` | `mg/dL` or `mmol/L`, as your source documents it |
| `timezone` | For example `UTC` or `America/Los_Angeles`; `unknown` if you do not know |
| `timestamp_semantics` | `offset_aware_instant`, `local_wall_time`, `device_system_clock`, or `unknown` |
| `source_template` | A device profile id from `analysis/config/device_profiles.yaml`, for example `dexcom_g6_api_v3_us`, or `Generic / device not yet verified` |
| `output_directory` | Where results go, for example `results` |
| `protected_output_confirmed` | `yes` only if that folder is approved for these data |

Do not guess. `unknown` and `Generic / device not yet verified` are valid
answers; the audit then skips the checks that depend on them and says so.

## 3. Generate the dataset profile and review it

```bash
Rscript analysis/scripts/generate_profile_from_intake.R ~/Projects/my_cgm_audit/analyst_intake.csv
```

This reads only the Parquet footers (column names, types, row counts), never
glucose values or identifiers. It writes, next to the intake file:

- `dataset_profile.generated.yaml`, the input for the next step
- `intake_review.generated.yaml`, which separates what you answered, what was
  observed in the file, and what was chosen automatically. **Read it.**
- `schema_inventory.generated.csv`, every column with its type and role

If a column you named is missing, the script stops and writes
`intake_mapping_errors.generated.csv`.

## 4. Audit and decide

```bash
Rscript analysis/scripts/audit_decide_clean.R ~/Projects/my_cgm_audit/dataset_profile.generated.yaml
```

The command runs the audit, then the cleaning decision, and stops wherever a
person has to decide. Its exit status tells you where it stopped:

| Exit | Meaning | What to do |
|---|---|---|
| 0 | Nothing needed cleaning, or cleaning ran and was verified | Read the report |
| 3 | Stopped for human review, or approved but nothing could be applied within the policy's limits | Read `cleaning_decision.md`, then step 5 |
| 4 | Blocked (a file could not be read, a required column is missing, a provenance or privacy check failed, versions are incompatible), or the cleaning step refused | Read the message; approval cannot unblock it |
| 5 | Cleaning ran but the re-audit did not confirm it | Report it as a bug |

With the policy as distributed (unsigned), no automatic cleaning is ever
approved: unless the run is blocked (exit 4) or nothing needs cleaning
(exit 0), expect "human review required" (exit 3). The audit writes, in the output folder:
`quality_report.md` (start here), `quality_summary.csv` (one row per
dictionary entry, with whether it was checked in full, in part, or not at
all), and `quality_issues.parquet` (the flagged records). An entry that was
not checked is never counted as passed. Step 9 lists every file the audit writes.

To audit without any cleaning step, run
`Rscript analysis/scripts/audit_cgm.R ~/Projects/my_cgm_audit/dataset_profile.generated.yaml`
instead.

## 5. Approve and clean

After you have read `cleaning_decision.md`, run the same command with your
name:

```bash
Rscript analysis/scripts/audit_decide_clean.R ~/Projects/my_cgm_audit/dataset_profile.generated.yaml \
  --approved-by "Your Name" --approval-note "Read the review packet on 2026-10-09"
```

Only the entries the cleaning policy lists, within its limits, change data;
being definite is not enough. Low and High readings (VALUE-003) are kept,
with their original code. Everything else stays and is listed for review. The cleaning step writes a new folder with:

- `observations_cleaned.parquet`, the cleaned copy
- `cleaning_log.parquet`, one row per excluded or standardized record, with
  the rule, the action and why (unchanged records have no row)
- `cleaning_manifest.yaml`, the approver, the counts (rows in = retained +
  excluded), and the versions used
- `verification/`, the re-audit of the cleaned copy

It also writes `cleaning_report.md` (the result in words) and a table of
readings removed per participant; step 9 lists every file.

## 6. Checks that run outside the audit

Steps 2 to 5 are all an ordinary run needs: the main program checks every
entry it can and reports every finding. Four dictionary entries are not
about one dataset at one moment, so the audit lists them as "Checked outside
the audit" and names the tool. Run them only in the situations below. Two
other entries, TIME-002 and ANALYSIS-004, need more than one file or a
column most files lack; step 8 explains how to check them.

| Entry | When | Run |
|---|---|---|
| PROV-003, same input gives the same result | After any step you rerun | `Rscript analysis/scripts/check_idempotence.R RUN_FOLDER_1 RUN_FOLDER_2` (exit 0: identical apart from run ids and times) |
| ANALYSIS-002, no interpolation across long gaps | When you resample or fill readings for analysis | In R: `detect_interpolation_across_gaps(raw, derived)` from `analysis/R/cgm_interpolation_checks.R`; `gap_aware_grid()` in the same file builds a grid that never crosses a gap |
| ANALYSIS-001, the same 5-minute bins at every stage | When you change `analysis/config/analysis_config.yaml` | `Rscript analysis/scripts/validate_cgm_configuration.R` |
| PRIVACY-001, nothing identifying leaves | Before you share any output file | See step 7 |

For PROV-003, run the same step twice on the same file with the same code
and settings, and compare the two run folders. After each audit,
`results/latest_run.yaml` names the folder it wrote (`output_directory`);
note both. For example, two audits:

```bash
Rscript analysis/scripts/audit_cgm.R ~/Projects/my_cgm_audit/dataset_profile.generated.yaml
grep output_directory ~/Projects/my_cgm_audit/results/latest_run.yaml
Rscript analysis/scripts/audit_cgm.R ~/Projects/my_cgm_audit/dataset_profile.generated.yaml
grep output_directory ~/Projects/my_cgm_audit/results/latest_run.yaml
Rscript analysis/scripts/check_idempotence.R FIRST_FOLDER SECOND_FOLDER
```

Exit 0 means every table and report matches apart from run identifiers and
times; otherwise the differing files are listed. Compare two runs of the
same step only (two audits, or two cleaning runs), and run it before
reporting numbers from the pipeline.

For ANALYSIS-002, check any series you resample or fill against the readings
it came from. In R, from the repository folder, with the cleaned copy from
step 5:

```r
library(arrow); library(data.table)
source("analysis/R/cgm_interpolation_checks.R")
raw <- as.data.table(read_parquet(
  "~/Projects/my_cgm_audit/results/cgm-cleaning-RUN/observations_cleaned.parquet"))
raw <- raw[!is.na(timestamp) & is.finite(glucose_mg_dl)]
grid <- gap_aware_grid(raw, "patient_id", "timestamp", "glucose_mg_dl",
                       interval_minutes = 5, max_gap_minutes = 15)
flags <- detect_interpolation_across_gaps(raw, grid, max_gap_minutes = 15)
nrow(flags)
```

`gap_aware_grid()` builds a five-minute grid that never fills a gap longer
than 15 minutes (the ANALYSIS-002 limit). To check a series made another
way, pass it as the second argument: it needs `patient_id`, `timestamp` and
`glucose_mg_dl`. Zero rows means no value was filled across a long gap or
past the first or last reading; otherwise each row says which value and why.

## 7. Before sharing anything: the privacy check

Audit outputs name participants and times, so keep them in protected
storage. Before you share a file (with a collaborator, in a paper, or in a
repository), list the files in a release manifest, fill in a declaration,
and run the check:

```bash
cp analysis/config/release_privacy_declaration.example.yaml ~/Projects/my_cgm_audit/release/release_privacy_declaration.yaml
# edit it: set candidate_id and candidate_version to the manifest's
# release_candidate id and version, declare what the files contain,
# and record who has reviewed them
Rscript analysis/scripts/preflight_release_privacy.R \
  ~/Projects/my_cgm_audit/release/release_candidate_manifest.yaml \
  ~/Projects/my_cgm_audit/release/release_privacy_declaration.yaml \
  analysis/config/privacy_release_policy.yaml \
  ~/Projects/my_cgm_audit/release/privacy_check
```

The manifest lists each file by its path relative to the manifest and its
md5:

```yaml
release_candidate:
  id: my-cgm-audit-tables
  version: 0.1.0
files:
  - relative_path: table1.md
    md5: 0123456789abcdef0123456789abcdef
```

Share tables as text (for example Markdown). The distributed policy always
blocks file types that can hold records, such as `.csv`, `.parquet`,
`.xlsx` and `.rds` (see `analysis/config/privacy_release_policy.yaml`).

The check fails (exit 2, status `blocked`) when a file is missing or has
changed, a file type can hold records, the declaration's candidate id or
version does not match the manifest, a declaration says identifiable
content is included, a review is still pending, or a file contains text the
policy does not allow. A pass means only that these checks found nothing; it
does not replace your institution's review. Give the last argument, the
output folder, so the results are not written inside the repository.

## 8. Two entries the audit cannot check on one file

The audit reports TIME-002 and ANALYSIS-004 as not checked (or, for
TIME-002, as a warning about missing information) because each needs
something a single audit input does not have. Each has its own tool. Run
it when the situation below applies.

### TIME-002: the clock shifted, for example by an hour

**What the audit reports.** If the intake gives `timezone: unknown` or
`timestamp_semantics: unknown`, the audit reports TIME-002 as a warning on
every reading, with coverage "partial". The warning means that the meaning
of the timestamps was not declared; it is not a detected shift. Otherwise
the audit reports TIME-002 as not applicable and not executed. The audit
never compares clocks for TIME-002, even when `system_time_column` is
given.

**What the check needs.** For each participant, the readings in the order
the device recorded them, and for each reading:

| Column | Example | Required |
|---|---|---|
| Participant | `patient_id` | yes |
| Timestamp, as a date-time | `timestamp` | yes |
| Order in which the device recorded the readings, unique within a participant | `source_record_index`, or the row number if the file is in recording order | yes |
| Transmitter clock, in seconds | Dexcom `transmitterTime` | for the clock comparison |
| Transmitter identifier | Dexcom `transmitterId` | for the clock comparison |
| Glucose | `glucose` | no; used to tell ties with the same value from ties with different values |
| Time zone label, data stream | | no |

Without the two transmitter columns, the function still reports timestamps
that go back and readings that share a timestamp, but it compares no clocks,
so it cannot find a shift.

**What it does.** Between each reading and the one recorded just before it,
when both come from the same transmitter, it compares the change in the
timestamp with the change in the transmitter clock. It never changes the
data.

- `material_clock_discrepancy`: the two changes differ by more than 1
  second.
- `one_hour_clock_discrepancy`: they differ by 3,600 seconds, within 1
  second.
- `timestamp_reversal`: the timestamp is earlier than that of the reading
  recorded just before it.
- `dst_associated_signature`: a one-hour difference on the date of a U.S.
  daylight-saving change. This is a calendar association; it does not prove
  that daylight saving caused the shift.

**Where the code is.** `audit_cgm_time_semantics_data_frame()` in
`analysis/R/cgm_time_semantics.R`. Only its test,
`analysis/tests/time_semantics_test.R`, calls this function. The paper's
AI-READI sensitivity script (`run_aireadi_priority_sensitivities.R`) makes
the same comparison with its own code, using the AI-READI transmitter
columns.

**How to run it.** In R, from the repository folder (change the column
names to yours):

```r
library(arrow); library(dplyr)
source("analysis/R/cgm_quality_handlers.R")
source("analysis/R/cgm_time_semantics.R")
cgm <- as.data.frame(read_parquet("~/Projects/my_cgm_audit/cgm.parquet"))
cgm$recording_order <- seq_len(nrow(cgm))   # only if the file is in recording order
result <- audit_cgm_time_semantics_data_frame(
  cgm,
  patient_col = "patient_id",
  timestamp_col = "timestamp",
  source_order_col = "recording_order",
  glucose_col = "glucose",
  transmitter_time_col = "transmitter_time",
  transmitter_id_col = "transmitter_id"
)
result$dataset_summary        # counts for the whole file
result$participant_summary    # one row per participant
result$flagged_transitions    # the pairs of readings that disagree
```

If the order column has the same value twice for one participant, the
function stops with an error rather than guess an order. Keep the results
in protected storage: `participant_summary` and `flagged_transitions` name
participants and times.

### ANALYSIS-004: raw and cleaned metrics computed over different windows

**What the audit reports.** Always not applicable and not executed: one
audit sees one version of the data, and this entry is about comparing two.

**What the check needs.** Two versions of the same data: the file you
audited (raw) and the cleaned copy from step 5
(`observations_cleaned.parquet`).

**What it does.** For each participant, it sets one window that starts at
the participant's first raw reading and lasts `analysis.window.days` days
(180 in `analysis_config.yaml`). It computes the CGM metrics (mean glucose,
time in range, and others) in the raw and in the cleaned version over that
same window, then the change between them. Because both versions use the
same window, a difference reflects cleaning, not a different window. If you
compare raw and cleaned metrics with your own code instead, do the same:
start both windows at the participant's first raw reading.

**Where the code is.** `run_patient_impact_analysis()` in
`analysis/R/cgm_workflow.R`. Only the smoke test
(`analysis/tests/smoke_test.R`) calls it.

**How to run it.** Write a local settings file next to
`analysis_config.yaml` (files ending in `.local.yaml` there are never
committed), then run the function. In R, from the repository folder:

```r
x <- yaml::read_yaml("analysis/config/analysis_config.yaml")
x$datasets$comparison$raw$path <- path.expand("~/Projects/my_cgm_audit/cgm.parquet")
x$datasets$comparison$raw$columns <- list(
  patient_id = "patient_id", timestamp = "timestamp", glucose = "glucose")
x$datasets$comparison$cleaned$path <- path.expand(
  "~/Projects/my_cgm_audit/results/cgm-cleaning-RUN/observations_cleaned.parquet")
x$datasets$comparison$cleaned$columns <- list(
  patient_id = "patient_id", timestamp = "timestamp", glucose = "glucose_mg_dl")
x$outputs$patient_impact_dir <- path.expand("~/Projects/my_cgm_audit/results/patient_impact")
yaml::write_yaml(x, "analysis/config/my_cgm_audit.local.yaml")

source("analysis/R/cgm_clinical_metrics.R")
source("analysis/R/cgm_workflow.R")
run_patient_impact_analysis("analysis/config/my_cgm_audit.local.yaml")
```

The raw timestamp column must be stored as a date-time, and raw glucose as
numbers in mg/dL. A text value such as `Low` counts as missing in the raw
version, while the cleaned copy holds it as 39 (VALUE-003), so such
readings change the comparison. The function writes a folder
`patient-impact-<time>` (see step 9).

## 9. What each output file is

Every run writes a new folder named after the step and the time (UTC), so
earlier results are not overwritten. Files marked "names participants" hold
one row per participant or per record; the others can still hold file paths,
times or counts. Keep all of them in protected storage, and run step 7
before sharing any of them.

**In the output folder itself** (`results/`):

| File | Written by | What it holds |
|---|---|---|
| `latest_run.yaml` | each audit | The folder of the latest audit (`output_directory`) |
| `latest_preflight.yaml` | each check before a large-data audit | The folder and status (`ready` or `blocked`) of the latest check |
| `latest_cleaning_run.yaml` | each cleaning run | The folder of the latest cleaning run |

**The check before a large-data audit** (`cgm-quality-preflight-<time>-<id>/`;
only with `engine: partitioned_hash`). It reads only the file footers,
never glucose values or identifiers.

| File | What it holds |
|---|---|
| `preflight_report.md` | The result in words: ready or blocked, and why |
| `preflight_summary.yaml` | The same, for programs: status, blockers, advisories |
| `input_file_footer_summary.csv` | One row per input file: rows, size, time last changed, its column layout, missing required columns, and any error reading the footer |
| `schema_variants.csv` | The different column layouts found across the input files |

**The audit** (`cgm-quality-audit-<time>-<id>/`, or
`cgm-quality-audit-partitioned-<time>-<id>/` for large data):

| File | When | What it holds |
|---|---|---|
| `quality_report.md` | always | The result in words. Start here |
| `quality_summary.csv` | always | One row per dictionary entry: whether it was checked in full, in part or not at all (`execution_coverage`), the result (`result_status`) and why (`status_reason`), and the numbers of findings, records and participants |
| `quality_issues.parquet` | always | One row per finding: entry, participant, scope, records affected, the value as the source wrote it, and the dictionary's default action, marked as not applied. Names participants |
| `unexecuted_rules.csv` | always | The rows of `quality_summary.csv` whose result is `skipped` or `not_applicable` |
| `scope_limited_rules.csv` | always | The rows of `quality_summary.csv` whose coverage is not full |
| `dataset_summary.csv` | always | One row: rows, participants, first and last valid time, the declared unit, time zone and device, and the overall status |
| `participant_interval_profile.parquet` | always | One row per participant: readings with a valid time, and the intervals between readings (median, 95th percentile, maximum, share within the device's expected range). Names participants |
| `input_file_manifest.csv` | always | One row per input file: path, size, time last changed, and md5 fingerprint. Cleaning later uses it to confirm the input has not changed |
| `run_manifest.yaml` | always | How the run was made: input, device, versions and checksums of every setting file, counts by result and coverage |
| `file_errors.csv` | only when a file cannot be read | The file and the error (FILE-001); the audit stops |
| `schema_errors.csv` | only when a required column is missing | The file and the missing columns (FILE-002); the audit stops |
| `partition_execution_summary.csv` | large data only | One row per hash bucket: rows staged and the limit per bucket |
| `oversized_buckets.csv` | large data, only when a bucket is too large | The buckets over the limit; the audit stops |
| `scan_error.csv` | large data, only when a file scan fails | The error; the audit stops |

**The cleaning decision** (written into the audit folder):

| File | When | What it holds |
|---|---|---|
| `cleaning_decision.md` | always | The review packet: the verdict, what would be cleaned, and every item a person must decide. Read it before step 5 |
| `cleaning_decision.yaml` | always | The same decision, for programs: verdict, plan, items for review, blockers, policy and versions. Before it writes anything, cleaning recounts each planned entry and stops if a count differs from this plan |
| `cleaning_decision_participant_burden.csv` | when the plan would remove readings | One row per participant: estimated readings removed and their share. An upper bound, because one reading can match several entries. Names participants |
| `pipeline_summary.yaml` | each run of `audit_decide_clean.R` | Where the pipeline stopped and why: exit status, outcome, and the audit and cleaning folders. Written in the output folder itself if the audit did not finish |

**Cleaning** (`cgm-cleaning-<time>-<id>/`; only after approval):

| File | When | What it holds |
|---|---|---|
| `observations_cleaned.parquet` | after cleaning | The cleaned copy: participant, timestamp, glucose in mg/dL, the original time and value, Low or High status, the record's source id, whether it was standardized and by which entry, the cleaning run id and version, and `system_time` when the input had a second clock |
| `cleaning_log.parquet` | after cleaning | One row per excluded or standardized record: entry, action, reason, original and standardized values. Unchanged records have no row |
| `cleaning_report.md` | after cleaning | The result in words: approver, rows in, retained, standardized and excluded, and the readings excluded under each entry |
| `cleaning_manifest.yaml` | after cleaning, or when cleaning stopped at the participant limit | Approver, counts (rows in = retained + excluded), findings left for review, and versions; if cleaning stopped, the reason |
| `participant_burden.csv` | after cleaning | One row per participant: readings with a valid time, readings excluded, and their share. Names participants |
| `participant_burden_at_stop.csv` | only when cleaning stopped | The same table, written instead of a cleaned copy when cleaning runs without a designated reviewer's approval and a participant would lose more than the policy allows. Names participants |
| `verification_profile.yaml` | after cleaning | The settings for the re-audit of the cleaned copy |
| `verification/` | after cleaning | The re-audit: a full audit folder, as above |

**The comparison of raw and cleaned metrics** (`patient-impact-<time>/`;
step 8, ANALYSIS-004):

| File | What it holds |
|---|---|
| `patient_metrics_raw.parquet`, `patient_metrics_cleaned.parquet` | One row per participant: the metrics in each version, and the window used |
| `patient_metric_changes.parquet` | The change in each metric, per participant |
| `patient_clinical_impact.parquet` | Per participant, whether a change crosses a clinical threshold |
| `cohort_metric_summary.csv` | The changes summarized over participants, with confidence intervals |
| `clinical_threshold_summary.csv` | How many participants had a clinically relevant change |
| `cohort_flow_summary.csv` | How many participants entered each stage of the comparison |
| `issue_burden_relationships.csv` | Only when an issue table is given in the settings |
| `run_manifest.yaml` | Settings and versions |

The summaries in `cohort_metric_summary.csv`, `clinical_threshold_summary.csv`
and `cohort_flow_summary.csv` hold counts and averages only, but run step 7
on them before sharing all the same.

## Limits to know

- Two-clock entries (DUP-002, DUP-003) run only when the intake names the
  device's second clock (`system_time_column`); otherwise they are reported
  as not checked, and DUP-001 and VALUE-001 compare the display time only.
  If the second clock is a counter that restarts (for example a transmitter
  counter), add `system_time_anchors_bins: false` under `time:` in the
  dataset profile: DUP-002 still uses the clock, and DUP-003 is not run.
- Four entries have no code yet (ID-002, SIGNAL-001 to SIGNAL-003) and four
  are checked outside the audit (step 6). Some others need columns or
  settings your file may lack. For example, COMPLETE-002 needs an
  `analysis_window` block (`days`, and `anchor: first_reading`) added by hand
  to `dataset_profile.generated.yaml`, because the intake does not ask for
  it. Each is reported as not checked, and
  `quality_summary.csv` says why.
- A flagged record matches the pattern of an error; it is not proven wrong.
- For help reading the results, the optional assistant in `.claude/agents/`
  (Claude Code) or `.codex/agents/` (Codex) can explain each finding in the
  dictionary's words. It cannot change a decision or approve cleaning.
