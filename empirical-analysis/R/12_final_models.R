source(file.path(rebuild_root, "R", "final_helpers.R"))

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
datasets <- list(
  locked_all = long,
  primary_ge3 = long |> filter(eligible_primary_ge3),
  sensitivity_complete7 = long |> filter(eligible_sensitivity_complete7)
)
datasets <- map(datasets, prepare_final_model_data)

coefficients <- list()
fits <- list()
variances <- list()
indirect <- list()
standardized <- list()
missingness <- list()
class_sensitivity <- list()
model_objects <- list()
time_nonlinearity <- list()

private_key_path <- file.path(final_private_dir, "final_identity_key.csv")
has_private_class_key <- file.exists(private_key_path)
private_class_key <- if (has_private_class_key) {
  read.csv(private_key_path, check.names = FALSE) |>
    select(id, class_id)
} else {
  tibble(id = character(), class_id = character())
}

store_model <- function(model, sample_name, family_name, model_name, outcome) {
  key <- paste(sample_name, family_name, model_name, outcome, sep = "__")
  coefficients[[key]] <<- model_coefficients(model, sample_name, family_name, model_name, outcome)
  fits[[key]] <<- model_fit_row(model, sample_name, family_name, model_name, outcome)
  variances[[key]] <<- variance_components(model, sample_name, family_name, model_name, outcome)
  model_objects[[key]] <<- model
}

standardized_within_rows <- function(model, sample_name, model_name, outcome) {
  mf <- model@frame
  outcome_wp <- mf[[outcome]] - ave(mf[[outcome]], mf$id, FUN = mean)
  sd_y <- sd(outcome_wp)
  fixed_effects <- broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE)
  model_n <- nobs(model)
  participant_n <- n_distinct(mf$id)
  map_dfr(c("hope_wp", "stress_wp", "need_wp"), function(term) {
    coefficient <- fixed_effects |> filter(.data$term == !!term)
    estimate <- coefficient$estimate
    sd_x <- sd(mf[[term]])
    multiplier <- sd_x / sd_y
    tibble(
      sample = sample_name,
      model = model_name,
      outcome = outcome,
      term = term,
      estimate_unstandardized = estimate,
      conf_low_unstandardized = coefficient$conf.low,
      conf_high_unstandardized = coefficient$conf.high,
      predictor_within_sd = sd_x,
      outcome_within_sd = sd_y,
      standardization_multiplier = multiplier,
      beta_within_standardized = estimate * multiplier,
      beta_conf_low = coefficient$conf.low * multiplier,
      beta_conf_high = coefficient$conf.high * multiplier,
      n_obs = model_n,
      n_participants = participant_n,
      standardization = "B multiplied by predictor within-person SD and divided by outcome within-person SD"
    )
  })
}

missingness_rows <- function(data, sample_name) {
  d <- data |>
    arrange(id, day) |>
    group_by(id) |>
    mutate(
      missing_core = as.integer(!complete_core),
      day_factor = factor(day),
      prior_pa = lag(pa_mean),
      prior_na = lag(na_mean),
      prior_hope = lag(hope_mean),
      prior_stress = lag(stress)
    ) |>
    ungroup()

  basic <- glmer(
    missing_core ~ day_factor + sex_binary + age + (1 | id),
    data = d, family = binomial,
    control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 200000)),
    na.action = na.omit
  )
  prior <- glmer(
    missing_core ~ day_c + sex_binary + age + prior_pa + prior_na + prior_hope + prior_stress + (1 | id),
    data = d |> filter(day > 1), family = binomial,
    control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 200000)),
    na.action = na.omit
  )

  bind_rows(
    broom.mixed::tidy(basic, effects = "fixed", conf.int = TRUE) |>
      mutate(model = "day_categorical", .before = 1),
    broom.mixed::tidy(prior, effects = "fixed", conf.int = TRUE) |>
      mutate(model = "prior_state_adjusted", .before = 1)
  ) |>
    mutate(
      sample = sample_name,
      odds_ratio = exp(estimate),
      or_conf_low = exp(conf.low),
      or_conf_high = exp(conf.high),
      n_obs = c(rep(nobs(basic), length(fixef(basic))), rep(nobs(prior), length(fixef(prior)))),
      n_participants = c(
        rep(n_distinct(basic@frame$id), length(fixef(basic))),
        rep(n_distinct(prior@frame$id), length(fixef(prior)))
      ),
      singular = c(
        rep(isSingular(basic, tol = 1e-4), length(fixef(basic))),
        rep(isSingular(prior, tol = 1e-4), length(fixef(prior)))
      ),
      .before = 1
    )
}

for (sample_name in names(datasets)) {
  d <- datasets[[sample_name]]
  if (has_private_class_key) d <- d |> left_join(private_class_key, by = "id")
  saveRDS(d, file.path(final_private_dir, paste0("model_data_", sample_name, ".rds")))

  if (sample_name != "sensitivity_complete7") {
    missingness[[sample_name]] <- missingness_rows(d, sample_name)
  }

  for (variable in c("hope_mean", "stress", "need_mean")) {
    secondary_time <- fit_lmer(
      as.formula(paste0(variable, " ~ day_c + (1 | id)")), d
    )
    store_model(
      secondary_time, sample_name, "time_trend_secondary",
      "linear_day", variable
    )
  }

  for (variable in c("pa_mean", "na_mean", "hope_mean", "stress", "need_mean")) {
    linear_ml <- lmer(
      as.formula(paste0(variable, " ~ day_c + (1 | id)")),
      data = d, REML = FALSE, na.action = na.omit,
      control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 200000))
    )
    categorical_ml <- lmer(
      as.formula(paste0(variable, " ~ factor(day) + (1 | id)")),
      data = d, REML = FALSE, na.action = na.omit,
      control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 200000))
    )
    comparison <- anova(linear_ml, categorical_ml)
    time_nonlinearity[[paste(sample_name, variable, sep = "__")]] <- tibble(
      sample = sample_name,
      outcome = variable,
      linear_AIC = AIC(linear_ml),
      categorical_AIC = AIC(categorical_ml),
      linear_BIC = BIC(linear_ml),
      categorical_BIC = BIC(categorical_ml),
      likelihood_ratio_chisq = comparison$Chisq[2],
      df_difference = 5L,
      p_nonlinearity = comparison$`Pr(>Chisq)`[2],
      interpretation = "Likelihood-ratio comparison of linear Day versus categorical Day using ML"
    )
  }

  for (outcome in c("pa_mean", "na_mean")) {
    # Time trend establishes whether common movement across the exam week must be controlled.
    time_model <- fit_lmer(
      as.formula(paste0(outcome, " ~ day_c + (1 | id)")), d
    )
    store_model(time_model, sample_name, "time_trend", "linear_day", outcome)

    fixed <- paste0(
      outcome,
      " ~ day_c + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp"
    )
    primary <- fit_lmer(
      as.formula(paste(fixed, "+ (1 + hope_wp + stress_wp + need_wp || id)")), d
    )
    store_model(primary, sample_name, "same_day_main", "primary_uncorrelated_all_slopes", outcome)
    standardized[[paste(sample_name, outcome, sep = "__")]] <-
      standardized_within_rows(
        primary, sample_name, "primary_uncorrelated_all_slopes", outcome
      )

    intercept_only <- fit_lmer(as.formula(paste(fixed, "+ (1 | id)")), d)
    store_model(intercept_only, sample_name, "same_day_main", "sensitivity_intercept_only", outcome)

    hope_slope <- fit_lmer(as.formula(paste(fixed, "+ (1 + hope_wp | id)")), d)
    store_model(hope_slope, sample_name, "same_day_main", "sensitivity_hope_random_slope", outcome)

    if (sample_name == "primary_ge3" && has_private_class_key) {
      class_model <- fit_lmer(
        as.formula(paste(
          fixed,
          "+ factor(class_id) + (1 + hope_wp + stress_wp + need_wp || id)"
        )), d
      )
      class_sensitivity[[outcome]] <- model_coefficients(
        class_model, sample_name, "class_sensitivity",
        "class_fixed_effects", outcome
      ) |>
        filter(term %in% c("day_c", "hope_wp", "stress_wp", "need_wp"))
    }

    buffer <- fit_lmer(
      as.formula(paste0(
        outcome,
        " ~ day_c + hope_wp * stress_wp + need_wp + hope_bp + stress_bp + need_bp + (1 + hope_wp | id)"
      )), d
    )
    store_model(buffer, sample_name, "hope_stress_interaction", "exploratory_buffer", outcome)

    if (all(c(0, 1) %in% na.omit(unique(d$sex_binary)))) {
      gender <- fit_lmer(
        as.formula(paste0(
          outcome,
          " ~ day_c + hope_wp * sex_binary + stress_wp + need_wp + hope_bp + stress_bp + need_bp + (1 + hope_wp | id)"
        )), d
      )
      store_model(gender, sample_name, "gender_moderation", "exploratory_gender", outcome)
    }

    three_way <- fit_lmer(
      as.formula(paste0(
        outcome,
        " ~ day_c + hope_wp * stress_wp * need_wp + hope_bp + stress_bp + need_bp + (1 + hope_wp | id)"
      )), d
    )
    store_model(three_way, sample_name, "three_way_interaction", "exploratory_three_way", outcome)

    outcome_lag <- if (outcome == "pa_mean") "pa_lag" else "na_lag"
    lag_minimal <- fit_lmer(
      as.formula(paste0(
        outcome,
        " ~ day_c + hope_lag_wp + stress_lag_wp + ", outcome_lag,
        " + hope_bp + stress_bp + (1 | id)"
      )), d
    )
    store_model(lag_minimal, sample_name, "lagged", "temporal_minimal", outcome)

    lag_adjusted <- fit_lmer(
      as.formula(paste0(
        outcome,
        " ~ day_c + hope_lag_wp + stress_lag_wp + ", outcome_lag,
        " + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp + (1 | id)"
      )), d
    )
    store_model(lag_adjusted, sample_name, "lagged", "current_day_adjusted", outcome)
  }

  for (x in c("hope_wp", "stress_wp")) {
    for (outcome in c("pa_mean", "na_mean")) {
      key <- paste(sample_name, x, outcome, sep = "__")
      indirect[[key]] <- cluster_boot_indirect_final(
        d, x = x, outcome = outcome,
        reps = bootstrap_reps,
        seed = analysis_seed + match(sample_name, names(datasets)) * 100L +
          match(x, c("hope_wp", "stress_wp")) * 10L +
          match(outcome, c("pa_mean", "na_mean"))
      ) |>
        mutate(sample = sample_name, .before = 1)
    }
  }
}

all_coefficients <- bind_rows(coefficients) |>
  group_by(sample, family, model, outcome) |>
  mutate(p_bh_within_model = p.adjust(p.value, method = "BH")) |>
  ungroup() |>
  mutate(
    focal_family = case_when(
      family == "time_trend" & term == "day_c" ~ "time_trends",
      family == "time_trend_secondary" & term == "day_c" ~ "time_trends",
      family == "same_day_main" & model == "primary_uncorrelated_all_slopes" &
        term %in% c("hope_wp", "stress_wp", "need_wp") ~ "same_day_primary",
      family == "hope_stress_interaction" & term == "hope_wp:stress_wp" ~ "hope_stress_interactions",
      family == "gender_moderation" & term == "hope_wp:sex_binary" ~ "gender_interactions",
      family == "three_way_interaction" & term == "hope_wp:stress_wp:need_wp" ~ "three_way_interactions",
      family == "lagged" & term %in% c("hope_lag_wp", "stress_lag_wp") ~ paste0("lagged_", model),
      TRUE ~ NA_character_
    ),
    p_bh_focal_family = NA_real_
  ) |>
  group_by(sample, focal_family) |>
  mutate(
    p_bh_focal_family = if_else(
      !is.na(focal_family), p.adjust(p.value, method = "BH"), NA_real_
    )
  ) |>
  ungroup()
all_fits <- bind_rows(fits)
all_variances <- bind_rows(variances)
all_indirect <- bind_rows(indirect)
all_indirect <- all_indirect |>
  group_by(sample) |>
  mutate(p_bh_focal_family = p.adjust(p_bootstrap_two_sided, method = "BH")) |>
  ungroup()
all_standardized <- bind_rows(standardized)
all_missingness <- bind_rows(missingness)
all_class_sensitivity <- bind_rows(class_sensitivity)
all_time_nonlinearity <- bind_rows(time_nonlinearity)

random_structure_comparison <- all_fits |>
  filter(family == "same_day_main") |>
  left_join(
    all_coefficients |>
      filter(
        family == "same_day_main",
        term %in% c("hope_wp", "stress_wp", "need_wp")
      ) |>
      select(
        sample, family, model, outcome, term, estimate,
        conf.low, conf.high, p.value
      ) |>
      pivot_wider(
        names_from = term,
        values_from = c(estimate, conf.low, conf.high, p.value)
      ),
    by = c("sample", "family", "model", "outcome")
  )

write_final_table(all_coefficients, "all_model_coefficients.csv")
write_final_table(all_fits, "model_fit.csv")
write_final_table(all_variances, "variance_components.csv")
write_final_table(
  all_coefficients |>
    filter(family %in% c("time_trend", "time_trend_secondary")),
  "time_trends.csv"
)
write_final_table(
  all_coefficients |> filter(family == "same_day_main"),
  "same_day_main_models.csv"
)
write_final_table(
  all_coefficients |> filter(family == "hope_stress_interaction"),
  "hope_stress_interaction.csv"
)
write_final_table(
  all_coefficients |> filter(family == "gender_moderation"),
  "gender_moderation.csv"
)
write_final_table(
  all_coefficients |> filter(family == "three_way_interaction"),
  "three_way_interaction.csv"
)
write_final_table(
  all_coefficients |> filter(family == "lagged"),
  "lagged_models.csv"
)
write_final_table(all_indirect, "same_day_indirect_cluster_bootstrap.csv")
write_final_table(all_standardized, "standardized_within_effects.csv")
write_final_table(all_missingness, "missingness_diagnostics.csv")
if (nrow(all_class_sensitivity)) {
  write_final_table(all_class_sensitivity, "class_fixed_effect_sensitivity.csv")
}
write_final_table(random_structure_comparison, "random_structure_comparison.csv")
write_final_table(all_time_nonlinearity, "time_trend_nonlinearity.csv")

saveRDS(
  list(coefficients = all_coefficients, fit = all_fits,
       variance = all_variances, indirect = all_indirect,
       standardized = all_standardized, missingness = all_missingness,
       class_sensitivity = all_class_sensitivity,
       random_structure_comparison = random_structure_comparison,
       time_nonlinearity = all_time_nonlinearity),
  file.path(final_private_dir, "final_model_results.rds")
)
