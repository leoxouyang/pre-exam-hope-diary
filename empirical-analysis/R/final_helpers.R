suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(readxl)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(performance)
  library(psych)
  library(ggplot2)
  library(jsonlite)
  library(digest)
})

`%||%` <- function(x, y) if (is.null(x)) y else x

write_final_table <- function(x, name) {
  utils::write.csv(x, file.path(final_table_dir, name), row.names = FALSE, na = "")
}

model_coefficients <- function(model, sample_name, family_name, model_name, outcome) {
  convergence <- paste(model@optinfo$conv$lme4$messages %||% "", collapse = "; ")
  model_n <- nobs(model)
  participant_n <- n_distinct(model@frame$id)
  model_singular <- isSingular(model, tol = 1e-4)
  broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE) |>
    mutate(
      sample = sample_name,
      family = family_name,
      model = model_name,
      outcome = outcome,
      n_obs = model_n,
      n_participants = participant_n,
      singular = model_singular,
      convergence_message = convergence
    ) |>
    select(
      sample, family, model, outcome, term, estimate, std.error,
      conf.low, conf.high, statistic, df, p.value,
      n_obs, n_participants, singular, convergence_message
    )
}

model_fit_row <- function(model, sample_name, family_name, model_name, outcome) {
  model_n <- nobs(model)
  participant_n <- n_distinct(model@frame$id)
  model_singular <- isSingular(model, tol = 1e-4)
  model_aic <- AIC(model)
  model_bic <- BIC(model)
  model_loglik <- as.numeric(logLik(model))
  convergence <- paste(model@optinfo$conv$lme4$messages %||% "", collapse = "; ")
  model_r2 <- suppressWarnings(performance::r2_nakagawa(model))
  r2_marginal <- as.numeric(model_r2$R2_marginal %||% NA_real_)
  r2_conditional <- as.numeric(model_r2$R2_conditional %||% NA_real_)
  tibble(
    sample = sample_name,
    family = family_name,
    model = model_name,
    outcome = outcome,
    n_obs = model_n,
    n_participants = participant_n,
    AIC = model_aic,
    BIC = model_bic,
    logLik = model_loglik,
    R2_marginal = r2_marginal,
    R2_conditional = r2_conditional,
    singular = model_singular,
    convergence_message = convergence
  )
}

variance_components <- function(model, sample_name, family_name, model_name, outcome) {
  broom.mixed::tidy(model, effects = "ran_pars", conf.int = FALSE) |>
    mutate(
      sample = sample_name,
      family = family_name,
      model = model_name,
      outcome = outcome
    ) |>
    select(sample, family, model, outcome, group, term, estimate)
}

fit_lmer <- function(formula, data) {
  lmer(
    formula, data = data, REML = TRUE, na.action = na.omit,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 200000)
    )
  )
}

safe_alpha_final <- function(x) {
  x <- as.data.frame(x)
  if (ncol(x) < 2L || sum(complete.cases(x)) < 20L) return(NA_real_)
  suppressWarnings(
    suppressMessages(psych::alpha(x, warnings = FALSE, check.keys = FALSE)$total$raw_alpha)
  )
}

scale_reliability_final <- function(data, variables, scale_name, sample_name) {
  daily <- map_dfr(1:7, function(d) {
    x <- data[data$day == d, variables, drop = FALSE]
    tibble(
      sample = sample_name, level = "day", day = d, scale = scale_name,
      alpha = safe_alpha_final(x), n_complete = sum(complete.cases(x))
    )
  })

  between <- data |>
    group_by(id) |>
    summarise(across(all_of(variables), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
  between_values <- as.data.frame(between[, variables, drop = FALSE])
  between_values[!is.finite(as.matrix(between_values))] <- NA_real_

  within <- data |>
    group_by(id) |>
    mutate(across(all_of(variables), ~ .x - mean(.x, na.rm = TRUE))) |>
    ungroup()
  within_values <- as.data.frame(within[, variables, drop = FALSE])
  within_values[!is.finite(as.matrix(within_values))] <- NA_real_

  bind_rows(
    daily,
    tibble(
      sample = sample_name, level = "between_person_approx", day = NA_integer_,
      scale = scale_name, alpha = safe_alpha_final(between_values),
      n_complete = sum(complete.cases(between_values))
    ),
    tibble(
      sample = sample_name, level = "within_person_centered_approx", day = NA_integer_,
      scale = scale_name, alpha = safe_alpha_final(within_values),
      n_complete = sum(complete.cases(within_values))
    )
  )
}

prepare_final_model_data <- function(data) {
  data |>
    arrange(id, day) |>
    group_by(id) |>
    mutate(
      hope_bp = if_else(all(is.na(hope_mean)), NA_real_, mean(hope_mean, na.rm = TRUE)),
      stress_bp = if_else(all(is.na(stress)), NA_real_, mean(stress, na.rm = TRUE)),
      need_bp = if_else(all(is.na(need_mean)), NA_real_, mean(need_mean, na.rm = TRUE)),
      pa_bp = if_else(all(is.na(pa_mean)), NA_real_, mean(pa_mean, na.rm = TRUE)),
      na_bp = if_else(all(is.na(na_mean)), NA_real_, mean(na_mean, na.rm = TRUE)),
      hope_wp = hope_mean - hope_bp,
      stress_wp = stress - stress_bp,
      need_wp = need_mean - need_bp,
      prior_day = lag(day),
      pa_lag = if_else(day - prior_day == 1L, lag(pa_mean), NA_real_),
      na_lag = if_else(day - prior_day == 1L, lag(na_mean), NA_real_),
      hope_lag_raw = if_else(day - prior_day == 1L, lag(hope_mean), NA_real_),
      stress_lag_raw = if_else(day - prior_day == 1L, lag(stress), NA_real_),
      hope_lag_wp = hope_lag_raw - hope_bp,
      stress_lag_wp = stress_lag_raw - stress_bp
    ) |>
    ungroup() |>
    mutate(day_c = day - 4)
}

cluster_boot_indirect_final <- function(data, x, outcome, reps, seed) {
  other_x <- if (x == "hope_wp") "stress_wp" else "hope_wp"
  needed <- unique(c(
    "id", "need_wp", outcome, x, other_x, "day_c",
    "hope_bp", "stress_bp", "need_bp"
  ))
  d <- data[complete.cases(data[, needed, drop = FALSE]), needed, drop = FALSE]
  ids <- unique(d$id)

  fit_once <- function(z, weights = NULL) {
    a_formula <- reformulate(
      c(x, other_x, "day_c", "hope_bp", "stress_bp"),
      response = "need_wp"
    )
    b_formula <- reformulate(
      c(x, "need_wp", other_x, "day_c", "hope_bp", "stress_bp", "need_bp"),
      response = outcome
    )
    a <- unname(coef(lm(a_formula, data = z, weights = weights))[x])
    b <- unname(coef(lm(b_formula, data = z, weights = weights))["need_wp"])
    c(a = a, b = b, indirect = a * b)
  }

  observed <- fit_once(d)
  set.seed(seed)
  draws <- replicate(reps, {
    sampled <- sample(ids, length(ids), replace = TRUE)
    cluster_weights <- table(sampled)
    boot_weights <- as.numeric(cluster_weights[match(d$id, names(cluster_weights))])
    boot_weights[is.na(boot_weights)] <- 0
    tryCatch(
      fit_once(d, weights = boot_weights),
      error = function(e) c(a = NA, b = NA, indirect = NA)
    )
  })
  draws <- t(draws)
  successful <- is.finite(draws[, "indirect"])
  ci <- quantile(draws[successful, "indirect"], c(.025, .5, .975), na.rm = TRUE)
  successful_draws <- draws[successful, "indirect"]
  p_bootstrap_two_sided <- min(
    1,
    2 * min(
      (sum(successful_draws <= 0) + 1) / (length(successful_draws) + 1),
      (sum(successful_draws >= 0) + 1) / (length(successful_draws) + 1)
    )
  )

  tibble(
    predictor = x,
    mediator = "need_wp",
    outcome = outcome,
    a = observed["a"],
    b = observed["b"],
    indirect = observed["indirect"],
    ci_low = ci[1],
    ci_median = ci[2],
    ci_high = ci[3],
    p_bootstrap_two_sided = p_bootstrap_two_sided,
    participants = length(ids),
    observations = nrow(d),
    bootstrap_reps_requested = reps,
    bootstrap_reps_successful = sum(successful),
    bootstrap_reps_failed = sum(!successful),
    ci_type = "percentile",
    resampling_unit = "participant",
    method = "participant-cluster percentile bootstrap of person-mean-centered OLS paths; cluster multiplicities implemented as OLS weights"
  )
}
