source(file.path(rebuild_root, "R", "final_helpers.R"))

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
participant_summary <- readRDS(file.path(final_data_dir, "final_participant_summary.rds"))
private_key_path <- file.path(final_private_dir, "final_identity_key.csv")
private_demographics <- if (file.exists(private_key_path)) {
  read.csv(private_key_path, check.names = FALSE)
} else {
  tibble(id = character(), class_id = character())
}

datasets <- list(
  locked_all = long,
  primary_ge3 = long |> filter(eligible_primary_ge3),
  sensitivity_complete7 = long |> filter(eligible_sensitivity_complete7)
)

descriptives <- imap_dfr(datasets, function(d, sample_name) {
  map_dfr(c("pa_mean", "na_mean", "swb_mean", "need_mean", "hope_mean", "stress"), function(v) {
    x <- d[[v]]
    tibble(
      sample = sample_name, variable = v,
      participants = n_distinct(d$id[!is.na(x)]),
      observations = sum(!is.na(x)),
      mean = mean(x, na.rm = TRUE),
      sd = sd(x, na.rm = TRUE),
      minimum = min(x, na.rm = TRUE),
      maximum = max(x, na.rm = TRUE)
    )
  })
})

icc_results <- imap_dfr(datasets, function(d, sample_name) {
  map_dfr(c("pa_mean", "na_mean", "swb_mean", "need_mean", "hope_mean", "stress"), function(v) {
    m <- fit_lmer(as.formula(paste0(v, " ~ 1 + (1 | id)")), d)
    ic <- performance::icc(m)
    tibble(
      sample = sample_name, variable = v,
      observations = nobs(m), participants = n_distinct(m@frame$id),
      icc_adjusted = ic$ICC_adjusted,
      icc_unadjusted = ic$ICC_unadjusted
    )
  })
})

reliability <- imap_dfr(datasets, function(d, sample_name) {
  bind_rows(
    scale_reliability_final(d, paste0("swb", 1:4), "positive_affect", sample_name),
    scale_reliability_final(d, paste0("swb", 5:8), "negative_affect", sample_name),
    scale_reliability_final(d, paste0("swb", 9:11), "need_satisfaction_brief", sample_name),
    scale_reliability_final(d, paste0("hope", 1:6), "state_hope", sample_name)
  )
})

missing_by_day <- imap_dfr(datasets, function(d, sample_name) {
  d |>
    group_by(day) |>
    summarise(
      sample = sample_name,
      planned = n(),
      observed = sum(day_status != "missing_day"),
      complete_core = sum(complete_core),
      missing_core = planned - complete_core,
      core_completion_rate = complete_core / planned,
      .groups = "drop"
    ) |>
    select(sample, everything())
})

sample_demographics <- imap_dfr(datasets, function(d, sample_name) {
  p <- d |> distinct(id, age, sex)
  p_private <- private_demographics |> filter(id %in% p$id)
  tibble(
    sample = sample_name,
    participants = nrow(p),
    female = sum(p$sex == "female", na.rm = TRUE),
    male = sum(p$sex == "male", na.rm = TRUE),
    sex_missing = sum(is.na(p$sex)),
    age_n = sum(!is.na(p$age)),
    age_mean = mean(p$age, na.rm = TRUE),
    age_sd = sd(p$age, na.rm = TRUE),
    classes = if (nrow(p_private)) n_distinct(p_private$class_id, na.rm = TRUE) else NA_integer_
  )
})

write_final_table(descriptives, "descriptives.csv")
write_final_table(icc_results, "icc.csv")
write_final_table(reliability, "reliability.csv")
write_final_table(missing_by_day, "missing_by_day.csv")
write_final_table(sample_demographics, "sample_demographics.csv")
