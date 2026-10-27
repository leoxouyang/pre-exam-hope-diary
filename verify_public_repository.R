args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (!length(file_arg)) stop("Run this file with Rscript.")
repo_root <- normalizePath(dirname(sub("^--file=", "", file_arg[1])), mustWork = TRUE)

required <- c(
  "README.md", "CITATION.cff", "LICENSE.md", "DATA_AVAILABILITY.md",
  "SECURITY_AND_PRIVACY.md", "docs/DATA_DICTIONARY.md",
  "data/synthetic/hope_diary_synthetic.csv", "R/generate_synthetic_data.R",
  "R/analyze_synthetic_data.R", "run_public_analysis.R", "MANIFEST.sha256",
  "empirical-analysis/R/15b_cluster_jackknife_inference.R",
  "empirical-analysis/R/16_supplementary_analyses_and_tables.R",
  "empirical-analysis/R/18_journal_tables.R",
  "empirical-analysis/R/19_publication_figures.R",
  "empirical-analysis/R/20_analytical_framework_figure.R",
  "scripts/verify_submission_consistency.py",
  "results/published-aggregate/main_tables/Table_01_sample_characteristics_completeness.csv",
  "results/published-aggregate/main_tables/Table_02_descriptives_reliability.csv",
  "results/published-aggregate/main_tables/Table_03_time_trends.csv",
  "results/published-aggregate/main_tables/Table_04_primary_within_person_effects.csv",
  "results/published-aggregate/supplement_tables/Table_S01_sample_flow.csv",
  "results/published-aggregate/supplement_tables/Table_S02_descriptives_icc_reliability.csv",
  "results/published-aggregate/supplement_tables/Table_S03_time_trends.csv",
  "results/published-aggregate/supplement_tables/Table_S03b_adjacent_day_contrasts.csv",
  "results/published-aggregate/supplement_tables/Table_S04_primary_models.csv",
  "results/published-aggregate/supplement_tables/Table_S05_effect_sizes_r2_random_effects.csv",
  "results/published-aggregate/supplement_tables/Table_S06_primary_model_robustness.csv",
  "results/published-aggregate/supplement_tables/Table_S06b_cluster_jackknife_inference.csv",
  "results/published-aggregate/supplement_tables/Table_S07_missingness.csv",
  "results/published-aggregate/supplement_tables/Table_S08_indirect_associations.csv",
  "results/published-aggregate/supplement_tables/Table_S09_exploratory_gender_buffer_lagged.csv",
  "results/published-aggregate/supplement_tables/Table_S10_three_way_full_model.csv",
  "results/published-aggregate/supplement_tables/Table_S11_three_way_conditional_effects.csv",
  "results/published-aggregate/supplement_tables/Table_S12_three_way_robustness_and_support.csv",
  "results/published-aggregate/supplement_tables/Table_S13_within_between_correlations.csv"
)
missing <- required[!file.exists(file.path(repo_root, required))]
if (length(missing)) stop("Missing required files: ", paste(missing, collapse = ", "))

all_files <- list.files(repo_root, recursive = TRUE, all.files = TRUE, no.. = TRUE)
all_files <- all_files[!grepl("^\\.git(/|$)|^output/runtime(/|$)", all_files)]

forbidden_extensions <- "\\.(xlsx?|xlsb|sav|rds|RData|zip|docm)$"
forbidden_names <- "identity|reidentification|participant_summary|influence_ranked|private|raw_data|hope-diary-public-analysis|package_build"
bad_extension <- all_files[grepl(forbidden_extensions, all_files, ignore.case = TRUE)]
bad_name <- all_files[grepl(forbidden_names, all_files, ignore.case = TRUE)]
if (length(bad_extension)) stop("Forbidden file type found: ", paste(bad_extension, collapse = ", "))
if (length(bad_name)) stop("Potentially sensitive filename found: ", paste(bad_name, collapse = ", "))

csv_files <- all_files[grepl("\\.csv$", all_files, ignore.case = TRUE)]
allowed_csv <- grepl("^data/synthetic/|^results/published-aggregate/", csv_files)
if (any(!allowed_csv)) {
  stop("CSV outside synthetic/aggregate release areas: ", paste(csv_files[!allowed_csv], collapse = ", "))
}

text_files <- all_files[grepl("\\.(R|py|md|sh|yml|yaml|cff|txt)$", all_files, ignore.case = TRUE)]
local_path_markers <- c(
  paste0("/", "Users", "/"),
  paste0("Desktop", "/", "psy"),
  paste0("file", ":", "///")
)
local_path_hits <- text_files[vapply(text_files, function(rel) {
  lines <- tolower(readLines(file.path(repo_root, rel), warn = FALSE, encoding = "UTF-8"))
  any(vapply(local_path_markers, function(marker) {
    any(grepl(tolower(marker), lines, fixed = TRUE))
  }, logical(1)))
}, logical(1))]
if (length(local_path_hits)) {
  stop("Local filesystem path found in release text: ", paste(local_path_hits, collapse = ", "))
}

synthetic <- utils::read.csv(file.path(repo_root, "data/synthetic/hope_diary_synthetic.csv"))
if (!all(grepl("^SYN[0-9]{4}$", synthetic$synthetic_id))) {
  stop("Synthetic identifiers do not match the required SYN#### pattern.")
}
if (anyDuplicated(synthetic[c("synthetic_id", "day")])) {
  stop("Synthetic data contain duplicate person-day rows.")
}
if (!identical(sort(unique(synthetic$day)), 1:7)) {
  stop("Synthetic data must contain planned days 1 through 7.")
}

docx_files <- all_files[grepl("\\.docx$", all_files, ignore.case = TRUE)]
if (length(docx_files)) {
  python <- Sys.which("python3")
  if (!nzchar(python)) stop("python3 is required for the DOCX/CSV consistency check.")
  dir.create(file.path(repo_root, "output", "runtime"), recursive = TRUE, showWarnings = FALSE)
  consistency_status <- system2(
    python,
    c(
      file.path(repo_root, "scripts", "verify_submission_consistency.py"),
      "--report-json", file.path(repo_root, "output", "runtime", "submission_consistency.json"),
      "--report-md", file.path(repo_root, "output", "runtime", "submission_consistency.md")
    )
  )
  if (consistency_status != 0L) stop("Submission DOCX/CSV consistency check failed.")
} else {
  message("No manuscript DOCX files are distributed; DOCX/CSV consistency check skipped.")
}

manifest <- file.path(repo_root, "MANIFEST.sha256")
checker <- if (nzchar(Sys.which("shasum"))) "shasum" else if (nzchar(Sys.which("sha256sum"))) "sha256sum" else ""
if (!nzchar(checker)) stop("Neither shasum nor sha256sum is available for manifest verification.")
old <- setwd(repo_root)
on.exit(setwd(old), add = TRUE)
status <- if (checker == "shasum") {
  system2(checker, c("-a", "256", "-c", "MANIFEST.sha256"))
} else {
  system2(checker, c("-c", "MANIFEST.sha256"))
}
if (status != 0L) stop("SHA-256 manifest verification failed.")

message("Public repository checks passed: required files, privacy rules, synthetic schema, and SHA-256 manifest.")
