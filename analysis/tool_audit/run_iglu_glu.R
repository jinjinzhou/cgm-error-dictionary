#!/usr/bin/env Rscript
# Tool audit, R tools: runs every synthetic test file through iglu and GLU
# under fixed, pre-specified settings.
# Usage: Rscript analysis/tool_audit/run_iglu_glu.R
# Captures all output verbatim; never stops on a tool error.

script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
if (!file.exists(script_path)) script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
audit_root <- normalizePath(dirname(script_path))
fixture_dir <- file.path(audit_root, "fixtures")
files <- sort(list.files(fixture_dir, pattern = "^(R0|F[0-9]).*[.]csv$"))

# Run an expression; keep printed output, messages, warnings, and any error.
observe <- function(expr) {
  notes <- character(); value <- NULL; failed <- NA_character_
  printed <- utils::capture.output(
    value <- withCallingHandlers(
      tryCatch(expr, error = function(e) { failed <<- conditionMessage(e); NULL }),
      warning = function(w) { notes <<- c(notes, paste("WARNING:", conditionMessage(w))); invokeRestart("muffleWarning") },
      message = function(m) { notes <<- c(notes, paste("MESSAGE:", trimws(conditionMessage(m)))); invokeRestart("muffleMessage") }
    )
  )
  list(value = value, log = c(if (length(printed)) paste("PRINTED:", printed), notes), error = failed)
}
save_log <- function(tool, file, log, error) {
  dir.create(file.path(audit_root, "results", tool), recursive = TRUE, showWarnings = FALSE)
  writeLines(c(log, if (!is.na(error)) paste("ERROR:", error)),
             file.path(audit_root, "results", tool, sub("[.]csv$", ".log.txt", file)))
}

# ---- iglu -------------------------------------------------------------------
suppressMessages(library(iglu))
iglu_rows <- lapply(files, function(file) {
  path <- file.path(fixture_dir, file)
  read <- observe(read_raw_data(path, sensor = "dexcom", id = "filename"))
  d <- read$value; log <- read$log; error <- read$error
  metric <- c(mean = NA, tir = NA, below = NA, above = NA, cv = NA, gmi = NA, active = NA)
  if (is.na(error) && !is.null(d)) {
    calc <- observe({
      c(mean = mean_glu(d)[[2]], tir = in_range_percent(d, target_ranges = list(c(70, 180)))[[2]],
        below = below_percent(d, targets_below = 70)[[2]], above = above_percent(d, targets_above = 180)[[2]],
        cv = cv_glu(d)[[2]], gmi = gmi(d)[[2]])
    })
    log <- c(log, calc$log); error <- calc$error
    if (!is.null(calc$value)) metric[names(calc$value)] <- calc$value
    extra <- observe(active_percent(d)$active_percent[1])                # offered by iglu, not part of the default path
    if (!is.null(extra$value)) metric["active"] <- extra$value
  }
  save_log("iglu", file, log, error)
  data.frame(tool = "iglu", file = file, error = error, n_messages = length(log),
             rows_read = if (is.null(d)) NA else nrow(d),
             glucose_missing = if (is.null(d)) NA else sum(is.na(d$gl)),
             time_missing = if (is.null(d)) NA else sum(is.na(d$time)),
             mean_glucose = metric[["mean"]], tir_pct = metric[["tir"]], below_pct = metric[["below"]],
             above_pct = metric[["above"]], cv_pct = metric[["cv"]], gmi = metric[["gmi"]],
             active_percent_if_called = metric[["active"]], stringsAsFactors = FALSE)
})
iglu_table <- do.call(rbind, iglu_rows)
write.csv(iglu_table, file.path(audit_root, "results", "iglu_results.csv"), row.names = FALSE)

# ---- GLU --------------------------------------------------------------------
suppressMessages(library(GLU))
work <- file.path(tempdir(), "glu_runs")
glu_rows <- lapply(files, function(file) {
  indir <- file.path(work, file, "in"); outdir <- file.path(work, file, "out")
  dir.create(indir, recursive = TRUE); dir.create(outdir, recursive = TRUE)
  file.copy(file.path(fixture_dir, file), indir)
  run <- observe(runGLUForDirectory(indir = paste0(indir, "/"), outdir = paste0(outdir, "/"), device = 1, mgdl = TRUE))
  log <- run$log[!grepl("No (exercise|medication|meals)", run$log)]                 # event notes repeat once per day
  summary_file <- file.path(outdir, "cgmSummary.csv")
  s <- if (file.exists(summary_file)) utils::read.csv(summary_file) else NULL
  if (!is.null(s) && nrow(s) == 0) s <- NULL
  save_log("GLU", file, log, run$error)
  if (!is.null(s)) file.copy(summary_file, file.path(audit_root, "results", "GLU", sub("[.]csv$", ".cgmSummary.csv", file)), overwrite = TRUE)
  field <- function(name) if (is.null(s) || !name %in% names(s)) NA else s[[name]][1]
  data.frame(tool = "GLU", file = file, error = run$error, n_messages = length(log),
             num_valid_days = field("numValidDays"), has_invalid_deviations = as.character(field("hasInvalidDeviations")),
             mean_auc_per_day = field("meanAUCperDay"), normal_pct = 100 * field("meanProportionNormalPerDay"),
             low_pct = 100 * field("meanProportionLowPerDay"), high_pct = 100 * field("meanProportionHighPerDay"),
             mad_per_day = field("meanmadPerDay"), sgvp_per_day = field("meanSGVPPerDay"), stringsAsFactors = FALSE)
})
glu_table <- do.call(rbind, glu_rows)
write.csv(glu_table, file.path(audit_root, "results", "GLU_results.csv"), row.names = FALSE)

versions <- c(sprintf("iglu %s", packageVersion("iglu")), sprintf("GLU %s (commit adf79b1)", packageVersion("GLU")),
              R.version.string, sprintf("run %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
writeLines(versions, file.path(audit_root, "results", "versions_r_tools.txt"))
cat("iglu and GLU runs finished:", length(files), "files each\n")
