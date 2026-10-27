source(file.path(rebuild_root, "R", "final_helpers.R"))

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
d <- long |>
  filter(eligible_primary_ge3) |>
  prepare_final_model_data()

focal_terms <- c("hope_wp", "stress_wp", "need_wp")
main_formula <- function(outcome, categorical_day = FALSE) {
  day_term <- if (categorical_day) "factor(day)" else "day_c"
  as.formula(paste0(
    outcome, " ~ ", day_term,
    " + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp",
    " + (1 + hope_wp + stress_wp + need_wp || id)"
  ))
}

linear_models <- setNames(
  lapply(c("pa_mean", "na_mean"), function(y) fit_lmer(main_formula(y), d)),
  c("pa_mean", "na_mean")
)
categorical_models <- setNames(
  lapply(c("pa_mean", "na_mean"), function(y) fit_lmer(main_formula(y, TRUE), d)),
  c("pa_mean", "na_mean")
)

categorical_day_coefficients <- bind_rows(lapply(names(categorical_models), function(y) {
  model_coefficients(
    categorical_models[[y]], "primary_ge3", "same_day_main_day_sensitivity",
    "categorical_day_uncorrelated_all_slopes", y
  )
}))
categorical_day_fit <- bind_rows(lapply(names(categorical_models), function(y) {
  model_fit_row(
    categorical_models[[y]], "primary_ge3", "same_day_main_day_sensitivity",
    "categorical_day_uncorrelated_all_slopes", y
  )
}))

categorical_day_comparison <- bind_rows(lapply(names(linear_models), function(y) {
  linear <- broom.mixed::tidy(linear_models[[y]], effects = "fixed", conf.int = TRUE) |>
    filter(term %in% focal_terms) |>
    select(term, linear_estimate = estimate, linear_conf_low = conf.low,
           linear_conf_high = conf.high, linear_p = p.value)
  categorical <- categorical_day_coefficients |>
    filter(outcome == y, term %in% focal_terms) |>
    select(term, categorical_estimate = estimate,
           categorical_conf_low = conf.low, categorical_conf_high = conf.high,
           categorical_p = p.value)
  left_join(linear, categorical, by = "term") |>
    mutate(
      outcome = y,
      absolute_change = categorical_estimate - linear_estimate,
      percent_change_abs = 100 * abs(absolute_change) / abs(linear_estimate),
      direction_stable = sign(categorical_estimate) == sign(linear_estimate),
      ci_excludes_zero_linear = linear_conf_low * linear_conf_high > 0,
      ci_excludes_zero_categorical = categorical_conf_low * categorical_conf_high > 0,
      .before = 1
    )
}))

write_final_table(categorical_day_coefficients, "categorical_day_core_coefficients.csv")
write_final_table(categorical_day_fit, "categorical_day_core_model_fit.csv")
write_final_table(categorical_day_comparison, "categorical_day_core_sensitivity.csv")

# Residual, random-effect, and participant-deletion diagnostics.
residual_diagnostics <- list()
residual_plot_data <- list()
random_effect_plot_data <- list()
influence_rows <- list()
influence_sensitivity <- list()

for (y in names(linear_models)) {
  model <- linear_models[[y]]
  mf <- model@frame
  fitted_values <- fitted(model)
  standardized_residual <- residuals(model) / sigma(model)
  hetero_test <- suppressWarnings(cor.test(
    abs(standardized_residual), fitted_values,
    method = "spearman", exact = FALSE
  ))
  residual_diagnostics[[y]] <- tibble(
    outcome = y,
    n_obs = length(standardized_residual),
    n_participants = n_distinct(mf$id),
    residual_mean = mean(standardized_residual),
    residual_sd = sd(standardized_residual),
    residual_skewness = psych::skew(standardized_residual),
    residual_kurtosis = psych::kurtosi(standardized_residual),
    residual_q01 = quantile(standardized_residual, .01),
    residual_q99 = quantile(standardized_residual, .99),
    max_abs_standardized_residual = max(abs(standardized_residual)),
    n_abs_residual_gt3 = sum(abs(standardized_residual) > 3),
    spearman_abs_residual_fitted = unname(hetero_test$estimate),
    spearman_p = hetero_test$p.value,
    diagnostic_note = "Spearman association between absolute standardized residual and fitted value is a diagnostic, not a formal variance model."
  )
  residual_plot_data[[y]] <- tibble(
    outcome = y,
    fitted = fitted_values,
    residual = standardized_residual,
    theoretical_quantile = qnorm(ppoints(length(standardized_residual))),
    ordered_residual = sort(standardized_residual)
  )

  re <- ranef(model)$id |>
    as.data.frame()
  random_effect_plot_data[[y]] <- bind_rows(lapply(names(re), function(term) {
    values <- sort(re[[term]])
    tibble(
      outcome = y, term = term,
      theoretical_quantile = qnorm(ppoints(length(values))),
      random_effect = values
    )
  }))

  full_beta <- fixef(model)[focal_terms]
  full_se <- sqrt(diag(vcov(model)))[focal_terms]
  ids <- unique(as.character(mf$id))
  deleted <- lapply(ids, function(removed_id) {
    refit <- tryCatch(
      fit_lmer(formula(model), droplevels(mf[as.character(mf$id) != removed_id, ])),
      error = function(e) NULL
    )
    if (is.null(refit)) {
      return(tibble(
        removed_id = removed_id, successful = FALSE,
        term = focal_terms, estimate_deleted = NA_real_,
        delta = NA_real_, dfbeta = NA_real_, singular = NA
      ))
    }
    deleted_beta <- fixef(refit)[focal_terms]
    tibble(
      removed_id = removed_id, successful = TRUE,
      term = focal_terms,
      estimate_deleted = unname(deleted_beta),
      delta = unname(deleted_beta - full_beta),
      dfbeta = unname((deleted_beta - full_beta) / full_se),
      singular = isSingular(refit, tol = 1e-4)
    )
  }) |>
    bind_rows()

  ranked <- deleted |>
    group_by(removed_id) |>
    summarise(
      successful = all(successful),
      singular = any(singular %in% TRUE),
      max_abs_dfbeta = if (all(is.na(dfbeta))) NA_real_ else max(abs(dfbeta), na.rm = TRUE),
      max_abs_delta = if (all(is.na(delta))) NA_real_ else max(abs(delta), na.rm = TRUE),
      .groups = "drop"
    ) |>
    arrange(desc(max_abs_dfbeta)) |>
    mutate(
      influence_rank = row_number(),
      threshold_2_sqrt_n = 2 / sqrt(length(ids)),
      exceeds_threshold = max_abs_dfbeta > threshold_2_sqrt_n
    )
  influence_rows[[y]] <- ranked |>
    select(-removed_id) |>
    mutate(outcome = y, .before = 1)

  top_ids <- head(ranked$removed_id[ranked$successful], 5)
  top_refit <- fit_lmer(
    formula(model),
    droplevels(mf[!as.character(mf$id) %in% top_ids, ])
  )
  top_coef <- broom.mixed::tidy(top_refit, effects = "fixed", conf.int = TRUE) |>
    filter(term %in% focal_terms)
  influence_sensitivity[[y]] <- tibble(
    outcome = y,
    term = focal_terms,
    full_estimate = unname(full_beta),
    deleted_top5_estimate = top_coef$estimate[match(focal_terms, top_coef$term)],
    deleted_top5_conf_low = top_coef$conf.low[match(focal_terms, top_coef$term)],
    deleted_top5_conf_high = top_coef$conf.high[match(focal_terms, top_coef$term)],
    absolute_change = deleted_top5_estimate - full_estimate,
    percent_change_abs = 100 * abs(absolute_change) / abs(full_estimate),
    participants_deleted = length(top_ids),
    deletion_rule = "Five participants with the largest maximum absolute cluster-deletion DFBETA for the outcome; identifiers are not exported."
  )
}

write_final_table(bind_rows(residual_diagnostics), "mixed_model_residual_diagnostics.csv")
write_final_table(bind_rows(influence_rows), "participant_influence_ranked.csv")
write_final_table(bind_rows(influence_sensitivity), "influential_participant_sensitivity.csv")

residual_plot <- bind_rows(residual_plot_data) |>
  ggplot(aes(fitted, residual)) +
  geom_point(alpha = .25, size = .7) +
  geom_smooth(method = "loess", se = FALSE, color = "#B13A3A", linewidth = .7) +
  geom_hline(yintercept = 0, linetype = 2, color = "grey45") +
  facet_wrap(
    ~ outcome, scales = "free_x",
    labeller = as_labeller(c(pa_mean = "Positive affect", na_mean = "Negative affect"))
  ) +
  labs(x = "Fitted value", y = "Standardized level-1 residual") +
  theme_minimal(base_size = 11)

residual_qq_plot <- bind_rows(residual_plot_data) |>
  ggplot(aes(theoretical_quantile, ordered_residual)) +
  geom_point(alpha = .45, size = .8) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "#B13A3A") +
  facet_wrap(
    ~ outcome,
    labeller = as_labeller(c(pa_mean = "Positive affect", na_mean = "Negative affect"))
  ) +
  labs(x = "Theoretical normal quantile", y = "Ordered standardized residual") +
  theme_minimal(base_size = 11)

random_qq_plot <- bind_rows(random_effect_plot_data) |>
  ggplot(aes(theoretical_quantile, random_effect)) +
  geom_point(alpha = .55, size = .9) +
  geom_smooth(method = "lm", se = FALSE, linetype = 2, color = "#B13A3A") +
  facet_grid(
    outcome ~ term, scales = "free",
    labeller = labeller(
      outcome = c(pa_mean = "Positive affect", na_mean = "Negative affect"),
      term = c(
        `(Intercept)` = "Random intercept", hope_wp = "Hope slope",
        stress_wp = "Stress slope", need_wp = "Need-satisfaction slope"
      )
    )
  ) +
  labs(x = "Theoretical normal quantile", y = "Estimated random effect") +
  theme_minimal(base_size = 10)

ggsave(file.path(final_figure_dir, "core_model_residual_fitted.png"), residual_plot,
       width = 8, height = 4.5, dpi = 300)
ggsave(file.path(final_figure_dir, "core_model_residual_fitted.pdf"), residual_plot,
       width = 8, height = 4.5)
ggsave(file.path(final_figure_dir, "core_model_residual_qq.png"), residual_qq_plot,
       width = 8, height = 4.5, dpi = 300)
ggsave(file.path(final_figure_dir, "core_model_residual_qq.pdf"), residual_qq_plot,
       width = 8, height = 4.5)
ggsave(file.path(final_figure_dir, "core_model_random_effect_qq.png"), random_qq_plot,
       width = 10, height = 6, dpi = 300)
ggsave(file.path(final_figure_dir, "core_model_random_effect_qq.pdf"), random_qq_plot,
       width = 10, height = 6)

# Exploratory three-way interaction: model-implied conditional hope slopes.
three_way_formula <- na_mean ~ day_c + hope_wp * stress_wp * need_wp +
  hope_bp + stress_bp + need_bp +
  (1 + hope_wp + stress_wp + need_wp || id)
three_way_model <- fit_lmer(three_way_formula, d)
three_beta <- fixef(three_way_model)
three_vcov <- vcov(three_way_model)
stress_sd <- sd(three_way_model@frame$stress_wp)
need_sd <- sd(three_way_model@frame$need_wp)
condition_grid <- tidyr::crossing(
  stress_level = c("low_-1SD", "mean", "high_+1SD"),
  need_level = c("low_-1SD", "mean", "high_+1SD")
) |>
  mutate(
    stress_wp = c(-stress_sd, 0, stress_sd)[match(stress_level, c("low_-1SD", "mean", "high_+1SD"))],
    need_wp = c(-need_sd, 0, need_sd)[match(need_level, c("low_-1SD", "mean", "high_+1SD"))]
  )

conditional_effects <- condition_grid |>
  rowwise() |>
  mutate(
    contrast = list(setNames(
      c(1, stress_wp, need_wp, stress_wp * need_wp),
      c("hope_wp", "hope_wp:stress_wp", "hope_wp:need_wp",
        "hope_wp:stress_wp:need_wp")
    )),
    estimate = sum(contrast * three_beta[names(contrast)]),
    std.error = sqrt(as.numeric(t(contrast) %*%
      three_vcov[names(contrast), names(contrast)] %*% contrast)),
    statistic = estimate / std.error,
    p.value = 2 * pnorm(abs(statistic), lower.tail = FALSE),
    conf.low = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error
  ) |>
  ungroup() |>
  select(-contrast) |>
  mutate(
    outcome = "na_mean",
    focal_effect = "simple slope of hope_wp",
    model_status = "exploratory; not preregistered; requires independent replication",
    conditioning_method = "Low/mean/high values at -1 SD, 0, and +1 SD; used instead of a two-moderator Johnson-Neyman surface.",
    .before = 1
  )

hope_sequence <- seq(
  quantile(three_way_model@frame$hope_wp, .10),
  quantile(three_way_model@frame$hope_wp, .90), length.out = 60
)
prediction_grid <- tidyr::crossing(
  hope_wp = hope_sequence,
  stress_level = c("low_-1SD", "high_+1SD"),
  need_level = c("low_-1SD", "high_+1SD")
) |>
  mutate(
    stress_wp = if_else(stress_level == "low_-1SD", -stress_sd, stress_sd),
    need_wp = if_else(need_level == "low_-1SD", -need_sd, need_sd),
    day_c = 0,
    hope_bp = mean(three_way_model@frame$hope_bp),
    stress_bp = mean(three_way_model@frame$stress_bp),
    need_bp = mean(three_way_model@frame$need_bp)
  )
fixed_terms <- delete.response(terms(lme4::nobars(formula(three_way_model))))
prediction_matrix <- model.matrix(fixed_terms, prediction_grid)
prediction_grid$predicted_na <- as.numeric(prediction_matrix %*% three_beta)
prediction_grid$std.error <- sqrt(rowSums((prediction_matrix %*% three_vcov) * prediction_matrix))
prediction_grid <- prediction_grid |>
  mutate(
    conf.low = predicted_na - 1.96 * std.error,
    conf.high = predicted_na + 1.96 * std.error,
    model_status = "exploratory; population-level fixed-effect prediction"
  )

three_way_plot <- ggplot(
  prediction_grid,
  aes(hope_wp, predicted_na, color = stress_level, fill = stress_level)
) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = .14, color = NA) +
  geom_line(linewidth = .9) +
  facet_wrap(
    ~ need_level,
    labeller = as_labeller(c(
      `high_+1SD` = "Need satisfaction: high (+1 SD)",
      `low_-1SD` = "Need satisfaction: low (-1 SD)"
    ))
  ) +
  scale_color_discrete(labels = c(
    `high_+1SD` = "High (+1 SD)", `low_-1SD` = "Low (-1 SD)"
  )) +
  scale_fill_discrete(labels = c(
    `high_+1SD` = "High (+1 SD)", `low_-1SD` = "Low (-1 SD)"
  )) +
  labs(
    x = "Within-person hope deviation",
    y = "Predicted negative affect",
    color = "Stress condition", fill = "Stress condition"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

write_final_table(
  model_coefficients(
    three_way_model, "primary_ge3", "three_way_followup",
    "exploratory_all_uncorrelated_slopes", "na_mean"
  ),
  "three_way_followup_model.csv"
)
write_final_table(conditional_effects, "three_way_conditional_effects.csv")
write_final_table(prediction_grid, "three_way_prediction_grid.csv")
ggsave(file.path(final_figure_dir, "three_way_exploratory_predictions.png"),
       three_way_plot, width = 8, height = 4.8, dpi = 300)
ggsave(file.path(final_figure_dir, "three_way_exploratory_predictions.pdf"),
       three_way_plot, width = 8, height = 4.8)

# Gender moderation: simulation-based sensitivity at the observed interaction.
gender_formula <- na_mean ~ day_c + hope_wp * sex_binary + stress_wp + need_wp +
  hope_bp + stress_bp + need_bp + (1 + hope_wp | id)
gender_model <- fit_lmer(gender_formula, d)
gender_term <- "hope_wp:sex_binary"
gender_coef <- broom.mixed::tidy(gender_model, effects = "fixed", conf.int = TRUE) |>
  filter(term == gender_term)
gender_sim_reps <- as.integer(Sys.getenv("HOPE_DIARY_GENDER_SIM_REPS", unset = "500"))
set.seed(analysis_seed + 1500L)
simulated_outcomes <- simulate(
  gender_model, nsim = gender_sim_reps, use.u = FALSE,
  seed = analysis_seed + 1500L
)
gender_frame <- gender_model@frame
gender_formula_refit <- formula(gender_model)
gender_simulation <- lapply(seq_len(gender_sim_reps), function(i) {
  gender_frame$na_mean <- simulated_outcomes[[i]]
  refit <- tryCatch(
    fit_lmer(gender_formula_refit, gender_frame),
    error = function(e) NULL
  )
  if (is.null(refit)) return(c(estimate = NA, p = NA, singular = NA))
  row <- broom.mixed::tidy(refit, effects = "fixed") |>
    filter(term == gender_term)
  c(
    estimate = row$estimate,
    p = row$p.value,
    singular = as.numeric(isSingular(refit, tol = 1e-4))
  )
}) |>
  do.call(what = rbind) |>
  as.data.frame()
successful_gender_sims <- sum(is.finite(gender_simulation$p))
detected_gender_sims <- sum(gender_simulation$p < .05, na.rm = TRUE)
power_ci <- if (successful_gender_sims) {
  binom.test(detected_gender_sims, successful_gender_sims)$conf.int
} else c(NA_real_, NA_real_)
gender_power <- tibble(
  outcome = "na_mean",
  term = gender_term,
  observed_estimate = gender_coef$estimate,
  observed_std_error = gender_coef$std.error,
  observed_conf_low = gender_coef$conf.low,
  observed_conf_high = gender_coef$conf.high,
  observed_p = gender_coef$p.value,
  requested_simulations = gender_sim_reps,
  successful_simulations = successful_gender_sims,
  failed_simulations = gender_sim_reps - successful_gender_sims,
  singular_simulations = sum(gender_simulation$singular == 1, na.rm = TRUE),
  detections_p_lt_05 = detected_gender_sims,
  simulated_power_at_observed_effect = detected_gender_sims / successful_gender_sims,
  power_conf_low = power_ci[1],
  power_conf_high = power_ci[2],
  approximate_effect_for_80_percent_power = qnorm(.975) * gender_coef$std.error +
    qnorm(.80) * gender_coef$std.error,
  simulation_design = "Parametric simulation from the fitted mixed model, preserving the observed participants, days, missing-data pattern, sex imbalance, and fitted variance parameters.",
  interpretation = "Exploratory sensitivity analysis, not retrospective validation of the observed interaction."
)
write_final_table(gender_power, "gender_interaction_simulation_power.csv")

# Two-level CFA composite reliability. Complete item rows are required because
# rows with all scale items missing prevented stable multilevel estimation.
multilevel_reliability <- function(data, items, scale_name, interpretation_note) {
  complete_data <- data[complete.cases(data[, items, drop = FALSE]), c("id", items)]
  within_factor <- paste0("within_", tolower(scale_name))
  between_factor <- paste0("between_", tolower(scale_name))
  syntax <- paste0(
    "level: 1\n", within_factor, " =~ ", paste(items, collapse = " + "),
    "\nlevel: 2\n", between_factor, " =~ ", paste(items, collapse = " + ")
  )
  warning_count <- 0L
  fit <- tryCatch(
    withCallingHandlers(
      lavaan::sem(
        syntax, data = complete_data, cluster = "id",
        estimator = "MLR"
      ),
      warning = function(w) {
        warning_count <<- warning_count + 1L
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )
  if (is.null(fit) || !isTRUE(lavaan::lavInspect(fit, "converged"))) {
    return(tibble(
      scale = scale_name, level = c("within", "between"), omega = NA_real_,
      converged = FALSE, n_rows = nrow(complete_data),
      n_participants = n_distinct(complete_data$id), warning_count = warning_count,
      cfi = NA_real_, tli = NA_real_, rmsea = NA_real_,
      srmr_within = NA_real_, srmr_between = NA_real_,
      model_df = NA_real_,
      estimator = "two-level CFA, MLR; complete item rows",
      interpretation_note = interpretation_note
    ))
  }
  reliability <- semTools::compRelSEM(fit, return.df = TRUE)
  reliability_values <- c(
    within = unname(reliability$within[[within_factor]]),
    between = unname(reliability$id[[between_factor]])
  )
  fit_values <- lavaan::fitMeasures(
    fit, c("cfi", "tli", "rmsea", "srmr_within", "srmr_between", "df")
  )
  tibble(
    scale = scale_name, level = c("within", "between"),
    omega = unname(reliability_values), converged = TRUE,
    n_rows = nrow(complete_data), n_participants = n_distinct(complete_data$id),
    warning_count = warning_count,
    cfi = unname(fit_values["cfi"]), tli = unname(fit_values["tli"]),
    rmsea = unname(fit_values["rmsea"]),
    srmr_within = unname(fit_values["srmr_within"]),
    srmr_between = unname(fit_values["srmr_between"]),
    model_df = unname(fit_values["df"]),
    estimator = "two-level CFA, MLR; complete item rows",
    interpretation_note = interpretation_note
  )
}

# lavaan 0.6-20 queries detectCores() while initializing options. In this
# restricted execution environment detectCores() returns NA, so temporarily
# provide the conservative value 2 and restore the original function below.
parallel_namespace <- asNamespace("parallel")
original_detect_cores <- get("detectCores", envir = parallel_namespace)
unlockBinding("detectCores", parallel_namespace)
assign("detectCores", function(all.tests = FALSE, logical = TRUE) 2L,
       envir = parallel_namespace)
lockBinding("detectCores", parallel_namespace)

reliability_results <- bind_rows(
  multilevel_reliability(d, paste0("swb", 1:4), "PA",
                         "Four-item positive affect scale."),
  multilevel_reliability(d, paste0("swb", 5:8), "NegativeAffect",
                         "Four-item negative affect scale."),
  multilevel_reliability(d, paste0("hope", 1:6), "Hope",
                         "Six-item daily hope scale."),
  multilevel_reliability(d, paste0("swb", 9:11), "Need",
                         "Three heterogeneous need facets; the two-level one-factor model is just-identified, so omega is descriptive and does not establish complete construct validity.")
)

unlockBinding("detectCores", parallel_namespace)
assign("detectCores", original_detect_cores, envir = parallel_namespace)
lockBinding("detectCores", parallel_namespace)

write_final_table(reliability_results, "multilevel_reliability.csv")

saveRDS(
  list(
    categorical_day_coefficients = categorical_day_coefficients,
    categorical_day_fit = categorical_day_fit,
    categorical_day_comparison = categorical_day_comparison,
    residual_diagnostics = bind_rows(residual_diagnostics),
    influence_ranked = bind_rows(influence_rows),
    influence_sensitivity = bind_rows(influence_sensitivity),
    three_way_model = three_way_model,
    three_way_conditional_effects = conditional_effects,
    gender_power = gender_power,
    multilevel_reliability = reliability_results
  ),
  file.path(final_private_dir, "additional_revision_analyses.rds")
)
