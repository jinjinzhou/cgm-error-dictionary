#!/usr/bin/env Rscript

# Idempotent environment setup for the CGM data-quality framework.
# Verifies that every required R package is installed and installs the
# missing ones into the user library. Safe to run repeatedly; exits fast
# when the environment is already complete. Works on Windows, macOS, and
# Linux; no absolute paths are assumed.
#
# Usage:
#   Rscript setup.R              verify and install what is missing
#   Rscript setup.R --check-only verify only; exit 1 if anything is missing

# ggplot2 draws the paper's Figure S2.
required_packages <- c(
  "arrow", "data.table", "digest", "dplyr", "tidyr", "rlang",
  "yaml", "jsonlite", "tzdb", "ggplot2"
)

arguments <- commandArgs(trailingOnly = TRUE)
check_only <- "--check-only" %in% arguments

# Make sure a writable user library exists and is first on the path, so no
# administrator rights are needed.
user_library <- Sys.getenv("R_LIBS_USER")
if (nzchar(user_library)) {
  dir.create(user_library, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(user_library, .libPaths()))
}

is_installed <- function(package_name) {
  requireNamespace(package_name, quietly = TRUE)
}
missing_packages <- required_packages[
  !vapply(required_packages, is_installed, logical(1))
]

if (!length(missing_packages)) {
  cat("R environment ready:", R.version.string, "\n")
  quit(save = "no", status = 0L)
}
if (check_only) {
  cat("Missing R packages:", paste(missing_packages, collapse = ", "), "\n")
  quit(save = "no", status = 1L)
}

cat(
  "Installing missing R packages into the user library:\n  ",
  paste(missing_packages, collapse = ", "), "\n", sep = ""
)
options(repos = c(CRAN = "https://cloud.r-project.org"))
install_library <- if (nzchar(user_library)) user_library else .libPaths()[[1]]
install.packages(missing_packages, lib = install_library, quiet = TRUE)

still_missing <- required_packages[
  !vapply(required_packages, is_installed, logical(1))
]
if (length(still_missing)) {
  cat(
    "FAILED to install:", paste(still_missing, collapse = ", "), "\n",
    "Try installing them manually in R with install.packages(), then rerun.\n"
  )
  quit(save = "no", status = 1L)
}
cat("R environment ready:", R.version.string, "\n")
