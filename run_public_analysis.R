args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (!length(file_arg)) stop("Run this file with Rscript.")
repo_root <- normalizePath(dirname(sub("^--file=", "", file_arg[1])), mustWork = TRUE)

source(file.path(repo_root, "R", "generate_synthetic_data.R"))
source(file.path(repo_root, "R", "analyze_synthetic_data.R"))

synthetic_path <- file.path(repo_root, "data", "synthetic", "hope_diary_synthetic.csv")
runtime_dir <- file.path(repo_root, "output", "runtime")

message("Generating deterministic synthetic example data.")
generate_synthetic_data(synthetic_path)
message("Running multilevel demonstration analyses on synthetic data.")
analyze_synthetic_data(synthetic_path, runtime_dir)
message("Completed. Synthetic demonstration outputs: ", runtime_dir)
