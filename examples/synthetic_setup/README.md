# Synthetic CGM setup

This example lets an analyst experience the complete YAML-driven audit without
credentials or protected data.

The analyst edits only the answer column in `analyst_intake.csv`. R inspects
Parquet schemas and footers, generates the dataset-profile YAML, automatically
selects safe execution settings, creates a small synthetic Parquet dataset
containing known problems, runs the existing audit engine, verifies the
expected findings, and renders a report.

## One-command run

From the project root:

```bash
Rscript examples/synthetic_setup/run_all.R
```

Then render `synthetic_walkthrough.Rmd` in RStudio.

## Files the analyst should read

1. `analyst_intake.csv`: plain-language answers supplied by the analyst.
2. `intake_review.generated.yaml`: separates human answers, observed metadata,
   and automatically selected settings.
3. `dataset_profile.generated.yaml`: machine-generated configuration; review
   it, but do not create it manually.
4. `results/latest_run.yaml`: points to the most recent audit results.
5. `synthetic_walkthrough.Rmd`: explains what happened and why.

## Safety

Every participant, timestamp, glucose value, and artifact in this example is
synthetic. The audit is read-only: it never changes the source Parquet file and
does not produce a cleaned dataset.
