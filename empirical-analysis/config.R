rebuild_root <- normalizePath(
  Sys.getenv("HOPE_DIARY_REBUILD_ROOT", unset = getwd()),
  mustWork = TRUE
)

raw_xlsx <- Sys.getenv("HOPE_DIARY_RAW_XLSX")
legacy_rdata <- Sys.getenv("HOPE_DIARY_LEGACY_RDATA")

if (!nzchar(raw_xlsx) || !file.exists(raw_xlsx)) {
  stop("Set HOPE_DIARY_RAW_XLSX to the item-level source workbook.")
}
if (!nzchar(legacy_rdata) || !file.exists(legacy_rdata)) {
  stop("Set HOPE_DIARY_LEGACY_RDATA to the legacy R workspace used for the submission.")
}

output_dir <- file.path(rebuild_root, "output")
private_dir <- file.path(output_dir, "private")
table_dir <- file.path(output_dir, "tables")
figure_dir <- file.path(output_dir, "figures")
dir.create(private_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

analysis_seed <- 20260923L
bootstrap_reps <- as.integer(Sys.getenv("HOPE_DIARY_BOOTSTRAP_REPS", unset = "1000"))
