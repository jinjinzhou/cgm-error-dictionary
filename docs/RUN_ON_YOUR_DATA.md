# Running the audit on your own data

This guide takes a CGM dataset from a file to an audit report and, if you
approve, a cleaned copy. Nothing in this repository ever changes your input
file. Allow about 30 minutes the first time.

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
not checked is never counted as passed.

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

Only definite errors inside the policy's limits are removed. Everything else
stays and is listed for review. The cleaning step writes a new folder with:

- `observations_cleaned.parquet`, the cleaned copy
- `cleaning_log.parquet`, one row per excluded or standardized record, with
  the rule, the action and why (unchanged records have no row)
- `cleaning_manifest.yaml`, the approver, the counts (rows in = retained +
  excluded), and the versions used
- `verification/`, the re-audit of the cleaned copy

## 6. Checks that run outside the audit

Steps 2 to 5 are all an ordinary run needs: the main program checks every
entry it can and reports every finding. Four dictionary entries are not
about one dataset at one moment, so the audit lists them as "Checked outside
the audit" and names the tool. Run them only in the situations below.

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
