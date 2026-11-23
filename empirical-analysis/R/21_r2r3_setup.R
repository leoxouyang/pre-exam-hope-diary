# 21_r2r3_setup.R — shared setup for the R2/R3 revision analyses (the manuscript).
# Sourced by run_r2r3.R into the global environment; not run on its own.
# Status: current (added 2026-11-20). Does not modify any locked output.

source(file.path(rebuild_root, "R", "final_helpers.R"))

work_root <- normalizePath(Sys.getenv("R2R3_WORK_ROOT", unset = rebuild_root), mustWork = TRUE)
final_output_dir <- file.path(work_root, "output", "final")
final_data_dir <- file.path(final_output_dir, "data")
final_private_dir <- file.path(work_root, "output", "private", "final")

r2r3_dir <- file.path(work_root, "output", "r2r3")
r2r3_table_dir <- file.path(r2r3_dir, "tables")
r2r3_figure_dir <- file.path(r2r3_dir, "figures")
r2r3_private_dir <- file.path(work_root, "output", "private", "r2r3")
for (p in c(r2r3_table_dir, r2r3_figure_dir, r2r3_private_dir)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

r2r3_seed <- 20261120L

focal_terms <- c("hope_wp", "stress_wp", "need_wp")
outcome_labels <- c(pa_mean = "Positive affect", na_mean = "Negative affect")
term_labels <- c(
  hope_wp = "Hope (within person)",
  stress_wp = "Academic stress (within person)",
  need_wp = "Need satisfaction (within person)"
)

# Day 1 = Wednesday 3 July 2024; Days 4-5 = weekend, completed at home.
diary_calendar <- data.frame(
  day = 1:7,
  date = as.character(seq(as.Date("2024-07-03"), by = "day", length.out = 7)),
  weekday = c("Wed", "Thu", "Fri", "Sat", "Sun", "Mon", "Tue"),
  setting = c("classroom", "classroom", "classroom", "home", "home", "classroom", "classroom")
)

write_r2r3_table <- function(x, name) {
  utils::write.csv(x, file.path(r2r3_table_dir, name), row.names = FALSE, na = "")
}

add_r2r3_columns <- function(d) {
  d |>
    mutate(
      id = as.character(id),
      home_day = as.integer(day %in% c(4L, 5L)),
      class_day = if ("class_id" %in% names(d)) {
        interaction(class_id, day, drop = TRUE, sep = "_d")
      } else {
        factor(NA)
      }
    ) |>
    arrange(id, day)
}

read_model_data <- function(sample_name) {
  path <- file.path(final_private_dir, paste0("model_data_", sample_name, ".rds"))
  if (!file.exists(path)) {
    stop("Missing ", path, ". Run run_final_private.R first.")
  }
  d <- readRDS(path)
  if (!"class_id" %in% names(d)) {
    stop("class_id missing in ", path, "; the private identity key is required.")
  }
  add_r2r3_columns(d)
}

read_full_grid <- function() {
  long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
  key_path <- file.path(final_private_dir, "final_identity_key.csv")
  if (!file.exists(key_path)) stop("Missing private identity key: ", key_path)
  key <- read.csv(key_path, check.names = FALSE) |>
    select(id, class_id) |>
    mutate(id = as.character(id))
  long |>
    mutate(id = as.character(id)) |>
    left_join(key, by = "id")
}

primary_fixed <- function(outcome, day_term = "day_c", extra = NULL) {
  paste0(
    outcome, " ~ ", day_term,
    " + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp",
    if (length(extra)) paste0(" + ", paste(extra, collapse = " + ")) else ""
  )
}
primary_random <- "(1 + hope_wp + stress_wp + need_wp || id)"

fit_primary <- function(d, outcome, day_term = "day_c", extra = NULL,
                        random = primary_random) {
  fit_lmer(as.formula(paste(primary_fixed(outcome, day_term, extra), "+", random)), d)
}

focal_rows <- function(model, sample_name, family_name, model_name, outcome,
                       terms = focal_terms) {
  model_coefficients(model, sample_name, family_name, model_name, outcome) |>
    filter(term %in% terms)
}

# Reference estimates from the locked primary specification, refitted here so that
# percent changes are computed against exactly the same data object.
primary_reference <- function(d, sample_name = "primary_ge3") {
  bind_rows(lapply(names(outcome_labels), function(y) {
    focal_rows(fit_primary(d, y), sample_name, "reference", "primary", y)
  })) |>
    select(outcome, term, reference_estimate = estimate)
}

add_percent_change <- function(x, reference) {
  x |>
    left_join(reference, by = c("outcome", "term")) |>
    mutate(percent_change = 100 * abs(estimate - reference_estimate) / abs(reference_estimate))
}

format_ci <- function(est, low, high, digits = 3) {
  sprintf(paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]"), est, low, high)
}
