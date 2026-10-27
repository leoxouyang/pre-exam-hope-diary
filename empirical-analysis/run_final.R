args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (!length(file_arg)) stop("Run this file with Rscript.")
rebuild_root <- normalizePath(dirname(sub("^--file=", "", file_arg[1])), mustWork = TRUE)

final_workbook <- Sys.getenv("HOPE_DIARY_FINAL_WORKBOOK")
if (!nzchar(final_workbook) || !file.exists(final_workbook)) {
  stop("Set HOPE_DIARY_FINAL_WORKBOOK to 希望日记法_原始数据整理_核对版.xlsx.")
}

final_output_dir <- file.path(rebuild_root, "output", "final")
final_data_dir <- file.path(final_output_dir, "data")
final_table_dir <- file.path(final_output_dir, "tables")
final_figure_dir <- file.path(final_output_dir, "figures")
final_private_dir <- file.path(rebuild_root, "output", "private", "final")
dir.create(final_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_private_dir, recursive = TRUE, showWarnings = FALSE)

analysis_seed <- 20260924L
bootstrap_reps <- as.integer(Sys.getenv("HOPE_DIARY_BOOTSTRAP_REPS", unset = "5000"))

steps <- c(
  "10_lock_final_sample.R",
  "11_final_descriptives.R",
  "12_final_models.R",
  "13_final_figures.R",
  "15_additional_revision_analyses.R",
  "15b_cluster_jackknife_inference.R",
  "16_supplementary_analyses_and_tables.R"
)
for (step in steps) {
  message("Running ", step)
  source(file.path(rebuild_root, "R", step), local = new.env(parent = globalenv()))
}

message("Final pipeline completed: ", final_output_dir)
