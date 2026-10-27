source(file.path(rebuild_root, "R", "final_helpers.R"))

expected_sha256 <- "2e4058701123ec69f90e8d6a76be0c21da0844adb497ce97fcfe8a35d60184b0"
actual_sha256 <- digest::digest(file = final_workbook, algo = "sha256")
if (!identical(actual_sha256, expected_sha256)) {
  stop(
    "The final workbook hash changed. Expected ", expected_sha256,
    ", found ", actual_sha256,
    ". Review the workbook and intentionally update the lock before rerunning."
  )
}

grid <- read_excel(final_workbook, sheet = "学生日长表", .name_repair = "unique_quiet")
roster_source <- read_excel(final_workbook, sheet = "学生完成情况", .name_repair = "unique_quiet")

if (nrow(grid) != 2513L || n_distinct(grid$participant_id) != 359L) {
  stop("Locked workbook no longer has the verified 359 x 7 grid.")
}
if (anyDuplicated(grid[c("participant_id", "day")])) {
  stop("Locked workbook has duplicate participant-day keys.")
}
if (!all(table(grid$participant_id) == 7L)) {
  stop("Each participant must have exactly seven grid rows.")
}

items <- c(paste0("swb", 1:11), "stress", paste0("hope", 1:6))
minimums <- setNames(c(rep(1, 11), 1, rep(1, 6)), items)
maximums <- setNames(c(rep(6, 11), 10, rep(8, 6)), items)

for (v in items) {
  bad <- !is.na(grid[[v]]) & (grid[[v]] < minimums[[v]] | grid[[v]] > maximums[[v]])
  grid[[v]][bad] <- NA_real_
}

complete_mean <- function(data, variables, reverse = character()) {
  x <- data[, variables, drop = FALSE]
  for (v in reverse) x[[v]] <- 7 - x[[v]]
  ok <- complete.cases(x)
  out <- rep(NA_real_, nrow(data))
  out[ok] <- rowMeans(x[ok, , drop = FALSE])
  out
}

grid <- grid |>
  mutate(
    pa_mean = complete_mean(pick(everything()), paste0("swb", 1:4)),
    na_mean = complete_mean(pick(everything()), paste0("swb", 5:8)),
    swb_mean = complete_mean(
      pick(everything()), paste0("swb", 1:8), reverse = paste0("swb", 5:8)
    ),
    need_mean = complete_mean(pick(everything()), paste0("swb", 9:11)),
    hope_mean = complete_mean(pick(everything()), paste0("hope", 1:6)),
    hope_pathways_mean = complete_mean(pick(everything()), paste0("hope", c(1, 3, 5))),
    hope_agency_mean = complete_mean(pick(everything()), paste0("hope", c(2, 4, 6))),
    complete_core = complete.cases(pa_mean, na_mean, need_mean, hope_mean, stress)
  )

participant_order <- sort(unique(grid$participant_id))
identity_key <- tibble(
  participant_private_id = participant_order,
  id = sprintf("P%03d", seq_along(participant_order))
) |>
  left_join(
    roster_source |>
      select(
        participant_id, code, class, age, sex,
        class_values, age_values, sex_values,
        class_conflict, age_conflict, sex_conflict
      ),
    by = c("participant_private_id" = "participant_id")
  )

class_key <- identity_key |>
  distinct(class) |>
  filter(!is.na(class), class != "") |>
  arrange(class) |>
  mutate(class_id = sprintf("C%02d", row_number()))

private_key <- identity_key |>
  left_join(class_key, by = "class") |>
  select(
    id, participant_private_id, code, class, class_id, age, sex,
    class_values, age_values, sex_values,
    class_conflict, age_conflict, sex_conflict
  )

analysis_long <- grid |>
  left_join(identity_key |> select(participant_private_id, id),
            by = c("participant_id" = "participant_private_id")) |>
  left_join(class_key, by = "class") |>
  mutate(
    sex_binary = case_when(
      sex == "female" ~ 1,
      sex == "male" ~ 0,
      TRUE ~ NA_real_
    )
  ) |>
  group_by(id) |>
  mutate(
    observed_days = sum(day_status != "missing_day"),
    valid_core_days = sum(complete_core),
    eligible_primary_ge3 = valid_core_days >= 3L,
    eligible_sensitivity_complete7 = valid_core_days == 7L
  ) |>
  ungroup() |>
  select(
    id, age, sex, sex_binary, day, day_status,
    record_origin, observed_days, valid_core_days,
    eligible_primary_ge3, eligible_sensitivity_complete7,
    all_of(items), pa_mean, na_mean, swb_mean, need_mean, hope_mean,
    hope_pathways_mean, hope_agency_mean, complete_core
  ) |>
  arrange(id, day)

participant_summary <- analysis_long |>
  group_by(id, age, sex, sex_binary) |>
  summarise(
    observed_days = first(observed_days),
    valid_core_days = first(valid_core_days),
    eligible_locked_all = TRUE,
    eligible_primary_ge3 = first(eligible_primary_ge3),
    eligible_sensitivity_complete7 = first(eligible_sensitivity_complete7),
    supplement_days = sum(record_origin == "supplement", na.rm = TRUE),
    .groups = "drop"
  )

sample_flow <- bind_rows(
  tibble(
    sample = "locked_all",
    rule = paste0(
      "All ", nrow(participant_summary),
      " participants in the locked workbook; model-specific rows require observed valid variables"
    ),
    participants = nrow(participant_summary),
    planned_person_days = nrow(analysis_long),
    observed_person_days = sum(analysis_long$day_status != "missing_day"),
    complete_core_person_days = sum(analysis_long$complete_core)
  ),
  tibble(
    sample = "primary_ge3",
    rule = "At least 3 days with PA, NA, need satisfaction, hope, and stress all valid",
    participants = sum(participant_summary$eligible_primary_ge3),
    planned_person_days = sum(participant_summary$eligible_primary_ge3) * 7L,
    observed_person_days = sum(
      analysis_long$day_status != "missing_day" & analysis_long$eligible_primary_ge3
    ),
    complete_core_person_days = sum(
      analysis_long$complete_core & analysis_long$eligible_primary_ge3
    )
  ),
  tibble(
    sample = "sensitivity_complete7",
    rule = "All 7 days have valid PA, NA, need satisfaction, hope, and stress",
    participants = sum(participant_summary$eligible_sensitivity_complete7),
    planned_person_days = sum(participant_summary$eligible_sensitivity_complete7) * 7L,
    observed_person_days = sum(
      analysis_long$day_status != "missing_day" & analysis_long$eligible_sensitivity_complete7
    ),
    complete_core_person_days = sum(
      analysis_long$complete_core & analysis_long$eligible_sensitivity_complete7
    )
  )
)

inclusion_rules <- tribble(
  ~rule_order, ~scope, ~rule, ~rationale,
  1, "locked source", "Workbook SHA-256 must equal the recorded lock hash", "Prevents silent source drift",
  2, "master sample", "Retain all 359 participants and all 7 planned rows", "Preserves incomplete diaries and missing days",
  3, "invalid values", "Set out-of-range item values to missing in analysis data; retain originals only in the private audit", "Avoids guessed corrections or truncation",
  4, "primary sample", "Require at least 3 complete-core days", "Matches the stated study rule and supports within-person estimation",
  5, "model rows", "Use complete cases only for variables required by each model", "Avoids deleting usable observations from other analyses",
  6, "missing data", "No item or day imputation", "Missing observations remain explicit",
  7, "sensitivity", "Repeat core conclusions in locked-all and complete-7 samples", "Shows dependence on participant-level inclusion",
  8, "identity", "Use P001-P359 in non-private outputs; retain original code and class only in the private key", "Separates analysis data from the re-identification key"
)

data_dictionary <- tribble(
  ~variable, ~level, ~description, ~range_or_values,
  "id", "participant", "Anonymous stable participant ID", "P001-P359",
  "age", "participant", "Age in years", "observed numeric",
  "sex", "participant", "Reported sex", "female/male/missing",
  "sex_binary", "participant", "Binary coding used in legacy moderation models", "female=1, male=0",
  "day", "day", "Diary day", "1-7",
  "day_status", "day", "Observed or missing day status", "observed_complete/observed_incomplete_items/missing_day",
  "swb1-swb4", "day", "Positive-affect items", "1-6",
  "swb5-swb8", "day", "Negative-affect items", "1-6",
  "swb9-swb11", "day", "Brief need-satisfaction items", "1-6",
  "stress", "day", "Single academic-stress item", "1-10",
  "hope1-hope6", "day", "State Hope Scale items", "1-8",
  "pa_mean", "day", "Mean of swb1-swb4", "1-6",
  "na_mean", "day", "Mean of swb5-swb8; not reversed", "1-6",
  "swb_mean", "day", "Mean of swb1-swb4 and reverse-scored swb5-swb8", "1-6",
  "need_mean", "day", "Mean of swb9-swb11", "1-6",
  "hope_mean", "day", "Mean of hope1-hope6", "1-8",
  "complete_core", "day", "All PA, NA, need, hope, and stress scores valid", "TRUE/FALSE"
)

dir.create(final_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_private_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(analysis_long, file.path(final_data_dir, "final_analysis_long.csv"), row.names = FALSE, na = "")
write.csv(
  analysis_long |> filter(day_status != "missing_day"),
  file.path(final_data_dir, "final_analysis_observed.csv"), row.names = FALSE, na = ""
)
write.csv(participant_summary, file.path(final_data_dir, "final_participant_summary.csv"), row.names = FALSE, na = "")
write.csv(sample_flow, file.path(final_data_dir, "final_sample_flow.csv"), row.names = FALSE, na = "")
write.csv(inclusion_rules, file.path(final_data_dir, "final_inclusion_rules.csv"), row.names = FALSE, na = "")
write.csv(data_dictionary, file.path(final_data_dir, "final_data_dictionary.csv"), row.names = FALSE, na = "")
saveRDS(analysis_long, file.path(final_data_dir, "final_analysis_long.rds"))
saveRDS(participant_summary, file.path(final_data_dir, "final_participant_summary.rds"))
write.csv(private_key, file.path(final_private_dir, "final_identity_key.csv"), row.names = FALSE, na = "")
saveRDS(grid, file.path(final_private_dir, "locked_source_grid_private.rds"))

direct_id_columns <- c(
  "participant_id", "participant_private_id", "code", "name", "姓名",
  "学号", "class", "class_id", "source_sheet"
)
public_objects <- list(
  final_analysis_long = analysis_long,
  final_participant_summary = participant_summary
)
deidentification_audit <- imap_dfr(public_objects, function(x, object_name) {
  tibble(
    object = object_name,
    direct_identifier_columns_present = paste(intersect(names(x), direct_id_columns), collapse = ";"),
    direct_identifier_column_count = length(intersect(names(x), direct_id_columns)),
    rows = nrow(x),
    passed = direct_identifier_column_count == 0L
  )
})
if (!all(deidentification_audit$passed)) {
  stop("A direct or unnecessary quasi-identifier remains in a public analysis object.")
}
write.csv(
  deidentification_audit,
  file.path(final_data_dir, "final_deidentification_audit.csv"),
  row.names = FALSE, na = ""
)

file_hashes <- tibble(
  file = c(
    "final_analysis_long.csv", "final_analysis_observed.csv",
    "final_participant_summary.csv", "final_sample_flow.csv",
    "final_inclusion_rules.csv", "final_data_dictionary.csv",
    "final_deidentification_audit.csv",
    "final_analysis_long.rds", "final_participant_summary.rds"
  )
) |>
  mutate(
    sha256 = map_chr(file, ~ digest(file = file.path(final_data_dir, .x), algo = "sha256"))
  )

write_json(
  list(
    status = "locked",
    generated_at = format(Sys.time(), tz = "Asia/Shanghai", usetz = TRUE),
    source_workbook = basename(final_workbook),
    source_sha256 = actual_sha256,
    locked_master_participants = nrow(participant_summary),
    primary_ge3_participants = sum(participant_summary$eligible_primary_ge3),
    complete7_participants = sum(participant_summary$eligible_sensitivity_complete7),
    planned_person_days = nrow(analysis_long),
    observed_person_days = sum(analysis_long$day_status != "missing_day"),
    complete_core_person_days = sum(analysis_long$complete_core),
    missing_policy = "No imputation; out-of-range items set to missing in analysis package",
    files = file_hashes
  ),
  file.path(final_data_dir, "FINAL_DATA_MANIFEST.json"),
  pretty = TRUE, auto_unbox = TRUE, dataframe = "rows"
)

cat("Final sample locked.\n")
print(sample_flow)
