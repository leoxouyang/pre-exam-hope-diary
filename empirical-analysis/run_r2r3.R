# run_r2r3.R — R2/R3 revision analyses
#
# Usage (from empirical-analysis/):
#   R2R3_WORK_ROOT=/path/to/authorized/workspace Rscript run_r2r3.R
#   R2R3_WORK_ROOT=/path/to/authorized/workspace R2R3_STEPS=22,23 Rscript run_r2r3.R
#
# Requires the locked empirical analysis outputs in the authorized workspace
# (output/private/final/model_data_*.rds and output/final/data/final_analysis_long.rds).
# Aggregate tables are written to output/r2r3/tables; model objects and imputations
# (participant-level) are written to output/private/r2r3 and must stay private.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (!length(file_arg)) stop("Run this file with Rscript.")
rebuild_root <- normalizePath(dirname(sub("^--file=", "", file_arg[1])), mustWork = TRUE)

source(file.path(rebuild_root, "R", "21_r2r3_setup.R"), local = globalenv())

all_steps <- c(
  "22" = "22_A1_brms_multilevel_path.R",
  "23" = "23_A2_ar1_classday.R",
  "24" = "24_A3_need_measurement.R",
  "25" = "25_A4_missingness_threshold.R",
  "26" = "26_A5_weekend_setting.R",
  "27" = "27_A6_lag_simulation_reverse.R",
  "28" = "28_A7_equivalence_gender.R",
  "29" = "29_r2r3_summary.R"
)
selected <- Sys.getenv("R2R3_STEPS", unset = "")
steps <- if (nzchar(selected)) {
  keys <- trimws(strsplit(selected, ",")[[1]])
  unknown <- setdiff(keys, names(all_steps))
  if (length(unknown)) stop("Unknown step(s): ", paste(unknown, collapse = ", "))
  all_steps[keys]
} else {
  all_steps
}

status <- list()
for (key in names(steps)) {
  step <- steps[[key]]
  message("\n==== Running ", step, " (", format(Sys.time()), ")")
  started <- Sys.time()
  result <- tryCatch({
    source(file.path(rebuild_root, "R", step), local = new.env(parent = globalenv()))
    "ok"
  }, error = function(e) {
    message("!! ", step, " failed: ", conditionMessage(e))
    paste("error:", conditionMessage(e))
  })
  status[[key]] <- data.frame(
    step = step, status = result,
    minutes = round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1)
  )
}
status_table <- do.call(rbind, status)
write_r2r3_table(status_table, "00_run_status.csv")
writeLines(capture.output(sessionInfo()), file.path(r2r3_dir, "sessionInfo_r2r3.txt"))
print(status_table)
if (any(status_table$status != "ok")) {
  stop("Some steps failed; see ", file.path(r2r3_table_dir, "00_run_status.csv"), call. = FALSE)
} else {
  message("\nAll requested steps completed.")
}
