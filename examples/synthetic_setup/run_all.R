#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1]]))
example_dir <- dirname(script_path)
steps <- c(
  "01_make_synthetic_data.R",
  "02_generate_profile_from_intake.R",
  "03_run_and_verify_audit.R"
)

for (step in steps) {
  cat("\nRunning", step, "\n")
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    file.path(example_dir, step)
  )
  if (!identical(status, 0L)) {
    stop("Setup stopped at ", step, call. = FALSE)
  }
}

cat("\nSynthetic CGM setup completed and verified.\n")
