#!/usr/bin/env Rscript

# Step 2 of the synthetic example: intake answers -> dataset profile.
# Runs the general generator, analysis/scripts/generate_profile_from_intake.R,
# on this folder's analyst_intake.csv (or on the intake given as an argument),
# writing the profile, review sheet and schema inventory next to the intake.
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
example_dir <- dirname(normalizePath(sub("^--file=", "", script_argument[[1]])))
arguments <- commandArgs(trailingOnly = TRUE)
intake <- if (length(arguments)) arguments[[1]] else file.path(example_dir, "analyst_intake.csv")
generator <- file.path(example_dir, "..", "..", "analysis", "scripts", "generate_profile_from_intake.R")
status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(c(normalizePath(generator), intake)))
quit(save = "no", status = status)
