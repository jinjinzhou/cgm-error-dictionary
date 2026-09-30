#!/usr/bin/env Rscript

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
analysis_root <- normalizePath(file.path(dirname(script_path), ".."))
source(file.path(analysis_root, "R", "privacy_release_preflight.R"))

arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) < 2L || length(arguments) > 4L) {
  stop(
    paste(
      "Usage: preflight_release_privacy.R RELEASE_MANIFEST",
      "RELEASE_PRIVACY_DECLARATION [PRIVACY_POLICY] [OUTPUT_DIRECTORY]"
    ),
    call. = FALSE
  )
}
manifest_path <- arguments[[1]]
declaration_path <- arguments[[2]]
policy_path <- if (length(arguments) >= 3L) {
  arguments[[3]]
} else {
  file.path(analysis_root, "config", "privacy_release_policy.yaml")
}
output_directory <- if (length(arguments) >= 4L) {
  arguments[[4]]
} else {
  file.path(
    analysis_root,
    "results",
    "privacy_release_preflight",
    paste0("privacy-release-preflight-", format(
      Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"
    ))
  )
}

result <- run_privacy_release_preflight(
  manifest_path,
  declaration_path,
  policy_path,
  output_directory
)
cat("CGM privacy release preflight\n")
cat("Status:", result$summary$preflight$status, "\n")
cat("Enumerated files:", result$summary$candidate$enumerated_files, "\n")
cat("Findings:", result$summary$findings$total, "\n")
cat("Output:", normalizePath(output_directory), "\n")
if (identical(result$summary$preflight$status, "blocked")) {
  quit(save = "no", status = 2L)
}

