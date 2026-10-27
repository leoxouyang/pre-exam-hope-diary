#!/usr/bin/env Rscript

# Create concise main-text tables from the frozen final outputs. Supplementary
# Tables S1-S13 remain the complete reporting layer.

suppressPackageStartupMessages({
  library(dplyr)
})

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
if (length(script_arg) != 1L) stop("Run this file with Rscript.")
script_path <- normalizePath(sub("^--file=", "", script_arg))
rebuild_root <- dirname(dirname(script_path))
final_root <- file.path(rebuild_root, "output", "final")
data_dir <- file.path(final_root, "data")
supplement_dir <- file.path(final_root, "supplement_tables")
main_dir <- file.path(final_root, "main_tables")
dir.create(main_dir, recursive = TRUE, showWarnings = FALSE)

write_table <- function(x, filename) {
  write.csv(x, file.path(main_dir, filename), row.names = FALSE, na = "")
}

normalize_academic_stress <- function(x) {
  normalize_text <- function(value) {
    value <- gsub(
      "\\b(?:academic\\s+)+stress\\b",
      "ACADEMIC_STRESS_TOKEN",
      value,
      ignore.case = TRUE,
      perl = TRUE
    )
    value <- gsub("\\bStress\\b", "Academic Stress", value, perl = TRUE)
    value <- gsub("\\bstress\\b", "academic stress", value, perl = TRUE)
    gsub("ACADEMIC_STRESS_TOKEN", "Academic Stress", value, fixed = TRUE)
  }
  names(x) <- normalize_text(names(x))
  x |>
    mutate(across(where(is.character), normalize_text))
}

# Standardize publication-facing construct labels without renaming the
# underlying analysis variable `stress` or changing any estimates.
supplement_files <- list.files(
  supplement_dir,
  pattern = "^Table_S(0[1-9]|1[0-3])_.*\\.csv$",
  full.names = TRUE
)
for (supplement_file in supplement_files) {
  supplement_table <- read.csv(supplement_file, check.names = FALSE) |>
    normalize_academic_stress()
  write.csv(supplement_table, supplement_file, row.names = FALSE, na = "")
}

long <- readRDS(file.path(data_dir, "final_analysis_long.rds")) |>
  filter(eligible_primary_ge3)
participants <- long |>
  distinct(id, age, sex)

sample_flow <- read.csv(
  file.path(data_dir, "final_sample_flow.csv"),
  check.names = FALSE
)
sample_demographics <- read.csv(
  file.path(final_root, "tables", "sample_demographics.csv"),
  check.names = FALSE
)

participant_n <- nrow(participants)
female_n <- sum(participants$sex == "female", na.rm = TRUE)
male_n <- sum(participants$sex == "male", na.rm = TRUE)
age_n <- sum(!is.na(participants$age))
age_mean <- mean(participants$age, na.rm = TRUE)
age_sd <- sd(participants$age, na.rm = TRUE)
age_min <- min(participants$age, na.rm = TRUE)
age_max <- max(participants$age, na.rm = TRUE)

s2 <- read.csv(
  file.path(supplement_dir, "Table_S02_descriptives_icc_reliability.csv"),
  check.names = FALSE
)
variable_order <- c(
  "Positive affect", "Negative affect", "Hope", "Academic Stress", "Need satisfaction"
)

locked_flow <- sample_flow |> filter(sample == "locked_all")
primary_flow <- sample_flow |> filter(sample == "primary_ge3")
complete7_flow <- sample_flow |> filter(sample == "sensitivity_complete7")
primary_demo <- sample_demographics |> filter(sample == "primary_ge3")

table1 <- bind_rows(
  tibble(
    Panel = "A. Sample flow",
    Characteristic = c(
      "Participants in the locked sample",
      "Participants not meeting the primary inclusion criterion",
      "Participants in the primary analysis sample",
      "Participants with seven core-complete days",
      "Classes represented"
    ),
    Value = c(
      sprintf("%d", locked_flow$participants),
      sprintf("%d", locked_flow$participants - primary_flow$participants),
      sprintf("%d", primary_flow$participants),
      sprintf("%d (%.1f%% of primary sample)", complete7_flow$participants,
              100 * complete7_flow$participants / primary_flow$participants),
      sprintf("%d", primary_demo$classes)
    )
  ),
  tibble(
    Panel = "B. Primary-sample demographics",
    Characteristic = c("Age, years", "Female", "Male"),
    Value = c(
      sprintf("M = %.2f, SD = %.2f, range = %d-%d", age_mean, age_sd, age_min, age_max),
      sprintf("%d (%.1f%%)", female_n, 100 * female_n / participant_n),
      sprintf("%d (%.1f%%)", male_n, 100 * male_n / participant_n)
    )
  ),
  tibble(
    Panel = "C. Diary data completeness",
    Characteristic = c(
      "Locked sample: planned participant-days",
      "Locked sample: observed participant-days",
      "Locked sample: core-complete participant-days",
      "Primary sample: planned participant-days",
      "Primary sample: observed participant-days",
      "Primary sample: core-complete participant-days"
    ),
    Value = c(
      sprintf("%d", locked_flow$planned_person_days),
      sprintf("%d (%.1f%% of planned)", locked_flow$observed_person_days,
              100 * locked_flow$observed_person_days / locked_flow$planned_person_days),
      sprintf("%d (%.1f%% of planned)", locked_flow$complete_core_person_days,
              100 * locked_flow$complete_core_person_days / locked_flow$planned_person_days),
      sprintf("%d", primary_flow$planned_person_days),
      sprintf("%d (%.1f%% of planned)", primary_flow$observed_person_days,
              100 * primary_flow$observed_person_days / primary_flow$planned_person_days),
      sprintf("%d (%.1f%% of planned)", primary_flow$complete_core_person_days,
              100 * primary_flow$complete_core_person_days / primary_flow$planned_person_days)
    )
  )
)
write_table(table1, "Table_01_sample_characteristics_completeness.csv")

measurement_specs <- tibble(
  Variable = variable_order,
  Items = c(4, 4, 6, 1, 3),
  `Theoretical range` = c("1-6", "1-6", "1-8", "1-10", "1-6")
)

table2 <- s2 |>
  left_join(measurement_specs, by = "Variable") |>
  mutate(Variable = factor(Variable, levels = variable_order)) |>
  arrange(Variable) |>
  transmute(
    Variable = as.character(Variable),
    `N persons` = N,
    `N days` = Observations,
    Items,
    Range = `Theoretical range`,
    M = Mean, SD, ICC,
    `α range` = if_else(
      Variable == "Academic Stress", "--", as.character(`Daily alpha range`)
    ),
    `ωW` = if_else(Variable == "Academic Stress", "--", as.character(`Omega within`)),
    `ωB` = if_else(Variable == "Academic Stress", "--", as.character(`Omega between`))
  )
write_table(table2, "Table_02_descriptives_reliability.csv")

s3 <- read.csv(
  file.path(supplement_dir, "Table_S03_time_trends.csv"),
  check.names = FALSE
) |>
  mutate(Variable = factor(Variable, levels = variable_order)) |>
  arrange(Variable) |>
  transmute(
    Variable = as.character(Variable), B, SE, df, `95% CI`, p,
    `FDR p` = `FDR p (five trends)`,
    `LR chi-square` = `LR chi-square`, `Delta df` = `Delta df`,
    `Nonlinearity p` = `Nonlinearity p`
  )
write_table(s3, "Table_03_time_trends.csv")

s4 <- read.csv(
  file.path(supplement_dir, "Table_S04_primary_models.csv"),
  check.names = FALSE
) |>
  filter(grepl("\\(within person\\)", Term, fixed = FALSE))
s5 <- read.csv(
  file.path(supplement_dir, "Table_S05_effect_sizes_r2_random_effects.csv"),
  check.names = FALSE
) |>
  filter(Panel == "A. Standardized within-person effects") |>
  select(Outcome, Term, `Standardized beta`, `Beta 95% CI`)

term_order <- c(
  "Hope (within person)", "Academic Stress (within person)",
  "Need satisfaction (within person)"
)
outcome_order <- c("Positive affect", "Negative affect")
table3 <- s4 |>
  left_join(s5, by = c("Outcome", "Term")) |>
  mutate(
    Outcome = factor(Outcome, levels = outcome_order),
    Term = factor(Term, levels = term_order)
  ) |>
  arrange(Outcome, Term) |>
  transmute(
    Outcome = as.character(Outcome),
    Predictor = sub(" \\(within person\\)$", "", as.character(Term)),
    B, SE, df, `95% CI`, p,
    `FDR p` = `FDR p (six focal effects)`,
    `β` = `Standardized beta`, `β 95% CI` = `Beta 95% CI`
  )
write_table(table3, "Table_04_primary_within_person_effects.csv")

# Descriptive two-level correlation matrix. Lower-triangle values use
# repeated-measures correlations based on pair-specific person-mean centering;
# upper-triangle values are Pearson correlations among participant means.
# Pairwise-complete data are used at each level.
correlation_vars <- c("pa_mean", "na_mean", "hope_mean", "stress", "need_mean")
correlation_labels <- c(
  "1. Positive affect", "2. Negative affect", "3. Hope",
  "4. Academic Stress", "5. Need satisfaction"
)

between_data <- long |>
  group_by(id) |>
  summarise(
    across(
      all_of(correlation_vars),
      ~ if (all(is.na(.x))) NA_real_ else mean(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  ) |>
  select(all_of(correlation_vars))

significance_marker <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < .001 ~ "***",
    p < .01 ~ "**",
    p < .05 ~ "*",
    TRUE ~ ""
  )
}

within_correlation_test <- function(data, x_name, y_name) {
  pair <- tibble(
    id = data$id,
    x = data[[x_name]],
    y = data[[y_name]]
  ) |>
    filter(complete.cases(x, y)) |>
    group_by(id) |>
    filter(n() >= 2L) |>
    mutate(x_centered = x - mean(x), y_centered = y - mean(y)) |>
    ungroup()
  r <- cor(pair$x_centered, pair$y_centered)
  n_observations <- nrow(pair)
  n_participants <- n_distinct(pair$id)
  df <- n_observations - n_participants - 1L
  t_value <- r * sqrt(df / (1 - r^2))
  p <- 2 * pt(-abs(t_value), df = df)
  tibble(
    level = "Within person", x = x_name, y = y_name, r = r,
    observations = n_observations, participants = n_participants,
    df = df, p = p
  )
}

between_correlation_test <- function(data, x_name, y_name) {
  pair <- tibble(x = data[[x_name]], y = data[[y_name]]) |>
    filter(complete.cases(x, y))
  test <- cor.test(pair$x, pair$y, method = "pearson")
  tibble(
    level = "Between person", x = x_name, y = y_name,
    r = unname(test$estimate), observations = NA_integer_,
    participants = nrow(pair), df = unname(test$parameter), p = test$p.value
  )
}

correlation_tests <- bind_rows(lapply(seq_len(length(correlation_vars) - 1L), function(i) {
  bind_rows(lapply((i + 1L):length(correlation_vars), function(j) {
    bind_rows(
      within_correlation_test(long, correlation_vars[i], correlation_vars[j]),
      between_correlation_test(between_data, correlation_vars[i], correlation_vars[j])
    )
  }))
})) |>
  mutate(
    variable_1 = recode(x, !!!setNames(correlation_labels, correlation_vars)),
    variable_2 = recode(y, !!!setNames(correlation_labels, correlation_vars)),
    p_bh_20_correlations = p.adjust(p, method = "BH"),
    marker = significance_marker(p_bh_20_correlations)
  ) |>
  select(
    level, variable_1, variable_2, r, observations, participants, df, p,
    p_bh_20_correlations, marker
  )

write.csv(
  correlation_tests,
  file.path(final_root, "tables", "within_between_correlation_tests.csv"),
  row.names = FALSE,
  na = ""
)

correlation_matrix <- matrix("", nrow = 5, ncol = 5)
for (i in seq_len(5)) {
  for (j in seq_len(5)) {
    correlation_matrix[i, j] <- if (i == j) {
      "--"
    } else if (i > j) {
      result <- correlation_tests |>
        filter(
          level == "Within person",
          variable_1 == correlation_labels[j],
          variable_2 == correlation_labels[i]
        )
      paste0(sprintf("%.3f", result$r), result$marker)
    } else {
      result <- correlation_tests |>
        filter(
          level == "Between person",
          variable_1 == correlation_labels[i],
          variable_2 == correlation_labels[j]
        )
      paste0(sprintf("%.3f", result$r), result$marker)
    }
  }
}
correlation_table <- as.data.frame(correlation_matrix, stringsAsFactors = FALSE)
names(correlation_table) <- as.character(seq_len(5))
correlation_table <- bind_cols(Variable = correlation_labels, correlation_table)
write.csv(
  correlation_table,
  file.path(supplement_dir, "Table_S13_within_between_correlations.csv"),
  row.names = FALSE,
  na = ""
)

notes <- c(
  "Table 1|Sample characteristics and data completeness.|The primary sample required at least three days with all five core scores valid. Observed participant-days include any submitted diary; core-complete participant-days contain valid PA, NA, Hope, Academic Stress, and Need Satisfaction scores.",
  "Table 2|Descriptive statistics and reliability of daily study variables.|Means and SDs pool valid participant-day scores for descriptive purposes. Daily alpha is the range across seven diary days. Omega estimates are from two-level CFA; the need-satisfaction model is just-identified and Academic Stress is a single item.",
  "Table 3|Linear time trends and categorical-Day comparisons.|B is the unstandardized change per diary day from the linear random-intercept model. FDR p values use one BH adjustment across the five linear time trends. LR chi-square compares linear Day with categorical Day using maximum likelihood. Negative B indicates a decrease over time.",
  "Table 4|Primary within-person associations with positive and negative affect.|B values are unstandardized coefficients from models including linear Day, person-mean-centered Hope, Academic Stress, and Need Satisfaction, their participant means, and mutually uncorrelated random slopes. FDR adjustment covers the six focal within-person tests. Standardized beta uses within-person predictor and outcome SDs. Full coefficients and robustness analyses appear in Tables S4-S6."
)
writeLines(notes, file.path(main_dir, "table_titles_and_notes.txt"))

for (main_file in list.files(main_dir, pattern = "\\.csv$", full.names = TRUE)) {
  main_table <- read.csv(main_file, check.names = FALSE) |>
    normalize_academic_stress()
  write.csv(main_table, main_file, row.names = FALSE, na = "")
}

message("Main-text Tables 1-4 and Supplementary Table S13 written.")
