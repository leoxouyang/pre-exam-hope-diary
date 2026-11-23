# 27_A6_lag_simulation_reverse.R — Reviewer 2, comment 7; Reviewer 3 (Figure 1).
# (1) Null-calibrated simulation: data are generated from the observed same-day model with
#     NO prior-day effects of hope or stress, using the observed between- and within-person
#     covariance of the predictors, the primary-model variance components, and the observed
#     person-level completion patterns (T = 7). The submitted lagged specifications are then
#     fitted to each simulated data set. If the simulated prior-day coefficients reproduce the
#     sign and approximate size of the observed estimates, the reversals are consistent with a
#     specification artefact (person-mean centering with a lagged outcome in short series);
#     otherwise the artefact explanation is dropped from the manuscript.
#     Scenario A: no autocorrelation in predictors or outcome residuals.
#     Scenario B: AR(1) in predictors and outcome residuals at values estimated with nlme.
# (2) Reverse prior-day models: prior-day PA/NA (within person) -> today's hope, stress, need.
# Status: current (added 2026-11-20). Exploratory.

suppressPackageStartupMessages(library(nlme))

n_sims <- as.integer(Sys.getenv("R2R3_SIM_REPS", unset = "500"))
d <- read_model_data("primary_ge3")

lag_formula <- function(y, adjusted) {
  ylag <- if (y == "pa_mean") "pa_lag" else "na_lag"
  rhs <- paste0("day_c + hope_lag_wp + stress_lag_wp + ", ylag, " + hope_bp + stress_bp")
  if (adjusted) rhs <- paste0(rhs, " + hope_wp + stress_wp + need_wp + need_bp")
  as.formula(paste0(y, " ~ ", rhs, " + (1 | id)"))
}
lag_terms <- c("hope_lag_wp", "stress_lag_wp")
lag_specs <- c(temporal_minimal = FALSE, current_day_adjusted = TRUE)

observed <- bind_rows(lapply(names(outcome_labels), function(y) {
  bind_rows(lapply(names(lag_specs), function(s) {
    m <- fit_lmer(lag_formula(y, lag_specs[[s]]), d)
    model_coefficients(m, "primary_ge3", "A6", s, y) |> filter(term %in% lag_terms)
  }))
}))

# ---- calibration ----------------------------------------------------------------------
x_vars <- c("hope_mean", "stress", "need_mean")
wp_vars <- c("hope_wp", "stress_wp", "need_wp")
bp_vars <- c("hope_bp", "stress_bp", "need_bp")

persons <- d |> distinct(across(all_of(c("id", bp_vars)))) |> filter(if_all(all_of(bp_vars), ~ !is.na(.x)))
mu_b <- colMeans(persons[, bp_vars])
sigma_b <- cov(persons[, bp_vars])

core_rows <- d |> filter(complete_core)
t_i <- core_rows |> count(id) |> pull(n)
inflation <- mean(t_i / (t_i - 1))
sigma_w <- cov(core_rows[, wp_vars]) * inflation

pattern_matrix <- d |>
  select(id, day, complete_core) |>
  tidyr::pivot_wider(names_from = day, values_from = complete_core, names_sort = TRUE) |>
  select(-id) |>
  as.matrix()
pattern_matrix[is.na(pattern_matrix)] <- FALSE
n_people <- nrow(pattern_matrix)

estimate_phi <- function(formula, data) {
  dd <- data[stats::complete.cases(data[, all.vars(formula)]), ]
  dd$id <- factor(dd$id)
  m <- tryCatch(
    lme(formula, random = ~ 1 | id, correlation = corAR1(form = ~ day | id),
        data = dd[order(dd$id, dd$day), ], method = "REML",
        control = lmeControl(opt = "nlminb")),
    error = function(e) stop("AR(1) calibration failed: ", conditionMessage(e))
  )
  as.numeric(coef(m$modelStruct$corStruct, unconstrained = FALSE))
}
phi_x <- mean(sapply(x_vars, function(v) estimate_phi(as.formula(paste(v, "~ day_c")), d)))
phi_y <- sapply(names(outcome_labels), function(y) {
  estimate_phi(as.formula(primary_fixed(y)), d)
})

outcome_params <- lapply(names(outcome_labels), function(y) {
  m <- fit_primary(d, y)
  vc <- as.data.frame(VarCorr(m))
  sd_of <- function(v) {
    hit <- vc$sdcor[grepl("^id", vc$grp) & vc$var1 == v & is.na(vc$var2)]
    if (length(hit)) hit[1] else 0
  }
  list(
    fixed = fixef(m),
    sd_int = sd_of("(Intercept)"),
    sd_slopes = c(hope_wp = sd_of("hope_wp"), stress_wp = sd_of("stress_wp"), need_wp = sd_of("need_wp")),
    sigma = sigma(m)
  )
})
names(outcome_params) <- names(outcome_labels)

ar_series <- function(n, days, sigma, phi) {
  # n independent stationary AR(1) multivariate series of length `days`; returns array n x days x k
  k <- ncol(sigma)
  out <- array(0, dim = c(n, days, k))
  out[, 1, ] <- MASS::mvrnorm(n, rep(0, k), sigma)
  if (days > 1) for (t in 2:days) {
    out[, t, ] <- phi * out[, t - 1, ] + MASS::mvrnorm(n, rep(0, k), sigma * (1 - phi^2))
  }
  out
}

simulate_once <- function(y, phi_pred, phi_res) {
  p <- outcome_params[[y]]
  xb <- MASS::mvrnorm(n_people, mu_b, sigma_b)
  xw <- ar_series(n_people, 7, sigma_w, phi_pred)
  e <- ar_series(n_people, 7, matrix(p$sigma^2), phi_res)[, , 1]
  u0 <- rnorm(n_people, 0, p$sd_int)
  us <- sapply(p$sd_slopes, function(s) rnorm(n_people, 0, s))
  pat <- pattern_matrix[sample.int(n_people, n_people, replace = TRUE), , drop = FALSE]
  f <- p$fixed
  rows <- vector("list", 7)
  for (t in 1:7) {
    w <- xw[, t, ]
    yv <- f[["(Intercept)"]] + f[["day_c"]] * (t - 4) +
      rowSums(sweep(w, 2, f[wp_vars], `*`)) +
      rowSums(sweep(xb, 2, f[bp_vars], `*`)) +
      u0 + rowSums(us * w) + e[, t]
    obs <- pat[, t]
    rows[[t]] <- data.frame(
      id = sprintf("S%03d", seq_len(n_people)), day = t,
      y = ifelse(obs, yv, NA),
      hope_mean = ifelse(obs, xb[, 1] + w[, 1], NA),
      stress = ifelse(obs, xb[, 2] + w[, 2], NA),
      need_mean = ifelse(obs, xb[, 3] + w[, 3], NA)
    )
  }
  sim <- bind_rows(rows) |>
    arrange(id, day) |>
    group_by(id) |>
    mutate(
      hope_bp = mean(hope_mean, na.rm = TRUE), stress_bp = mean(stress, na.rm = TRUE),
      need_bp = mean(need_mean, na.rm = TRUE),
      hope_wp = hope_mean - hope_bp, stress_wp = stress - stress_bp, need_wp = need_mean - need_bp,
      y_lag = lag(y),
      hope_lag_wp = lag(hope_mean) - hope_bp,
      stress_lag_wp = lag(stress) - stress_bp
    ) |>
    ungroup() |>
    mutate(day_c = day - 4)
  sim <- sim[is.finite(sim$hope_bp), ]
  names(sim)[names(sim) == "y"] <- y
  names(sim)[names(sim) == "y_lag"] <- if (y == "pa_mean") "pa_lag" else "na_lag"
  bind_rows(lapply(names(lag_specs), function(s) {
    m <- tryCatch(suppressMessages(suppressWarnings(fit_lmer(lag_formula(y, lag_specs[[s]]), sim))),
                  error = function(e) NULL)
    if (is.null(m)) return(NULL)
    fe <- fixef(m)
    data.frame(spec = s, term = lag_terms, estimate = unname(fe[lag_terms]))
  }))
}

scenarios <- list(
  A_no_autocorrelation = list(phi_pred = 0, phi_res = c(pa_mean = 0, na_mean = 0)),
  B_estimated_ar1 = list(phi_pred = phi_x, phi_res = phi_y)
)
write_r2r3_table(
  data.frame(scenario = names(scenarios),
             phi_predictors = sapply(scenarios, `[[`, "phi_pred"),
             phi_residual_pa = sapply(scenarios, function(s) s$phi_res[["pa_mean"]]),
             phi_residual_na = sapply(scenarios, function(s) s$phi_res[["na_mean"]]),
             within_cov_inflation = inflation, n_sims = n_sims),
  "A6_simulation_settings.csv"
)

set.seed(r2r3_seed)
sim_draws <- list()
for (sc in names(scenarios)) {
  for (y in names(outcome_labels)) {
    message("A6 simulation: ", sc, " / ", y)
    draws <- lapply(seq_len(n_sims), function(i) {
      simulate_once(y, scenarios[[sc]]$phi_pred, scenarios[[sc]]$phi_res[[y]])
    })
    sim_draws[[paste(sc, y)]] <- bind_rows(draws) |> mutate(scenario = sc, outcome = y)
  }
}
sim_all <- bind_rows(sim_draws)
saveRDS(sim_all, file.path(r2r3_private_dir, "A6_simulation_draws.rds"))

sim_summary <- sim_all |>
  group_by(scenario, outcome, spec, term) |>
  summarise(
    n_successful = sum(is.finite(estimate)),
    null_mean = mean(estimate, na.rm = TRUE),
    null_sd = sd(estimate, na.rm = TRUE),
    null_q025 = quantile(estimate, .025, na.rm = TRUE),
    null_q975 = quantile(estimate, .975, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(observed |> select(outcome, spec = model, term, observed = estimate,
                               observed_low = conf.low, observed_high = conf.high),
            by = c("outcome", "spec", "term")) |>
  left_join(
    sim_all |>
      left_join(observed |> select(outcome, spec = model, term, obs = estimate),
                by = c("outcome", "spec", "term")) |>
      group_by(scenario, outcome, spec, term) |>
      summarise(empirical_p_two_sided = min(1, 2 * min(mean(estimate <= obs, na.rm = TRUE),
                                                       mean(estimate >= obs, na.rm = TRUE))),
                .groups = "drop"),
    by = c("scenario", "outcome", "spec", "term")
  ) |>
  mutate(
    same_sign_as_observed = sign(null_mean) == sign(observed),
    observed_minus_null_mean = observed - null_mean,
    observed_inside_null_95 = observed >= null_q025 & observed <= null_q975
  )
write_r2r3_table(sim_summary, "A6_lag_null_simulation.csv")
write_r2r3_table(observed, "A6_observed_lagged_reference.csv")

# ---- (2) Reverse prior-day models ------------------------------------------------------
reverse_rows <- list()
for (s in c("primary_ge3", "locked_all", "sensitivity_complete7")) {
  dr <- read_model_data(s) |>
    group_by(id) |>
    arrange(day, .by_group = TRUE) |>
    mutate(
      need_lag_raw = if_else(day - lag(day) == 1L, lag(need_mean), NA_real_),
      pa_lag_wp = pa_lag - pa_bp,
      na_lag_wp = na_lag - na_bp
    ) |>
    ungroup()
  targets <- c(hope_mean = "hope_lag_raw", stress = "stress_lag_raw", need_mean = "need_lag_raw")
  rows <- bind_rows(lapply(names(targets), function(v) {
    fixed <- paste0(v, " ~ day_c + pa_lag_wp + na_lag_wp + ", targets[[v]], " + pa_bp + na_bp")
    m <- fit_lmer(as.formula(paste(fixed, "+ (1 | id)")), dr)
    focal <- c("pa_lag_wp", "na_lag_wp")
    dd <- dr[complete.cases(dr[all.vars(as.formula(fixed))]), ]
    # Participant-clustered inference when a random intercept is weakly identified.
    ols <- lm(as.formula(fixed), data = dd)
    robust <- lmtest::coeftest(ols, vcov. = sandwich::vcovCL(ols, cluster = dd$id, type = "HC1"),
                               df = n_distinct(dd$id) - 1L)
    df_robust <- n_distinct(dd$id) - 1L
    cluster_rows <- data.frame(
      term = focal, cluster_estimate = robust[focal, 1L], cluster_se = robust[focal, 2L],
      cluster_p = robust[focal, 4L]
    ) |>
      mutate(cluster_low = cluster_estimate - qt(.975, df_robust) * cluster_se,
             cluster_high = cluster_estimate + qt(.975, df_robust) * cluster_se)
    model_coefficients(m, s, "A6", "reverse_prior_day", v) |>
      filter(term %in% focal) |>
      left_join(cluster_rows, by = "term")
  }))
  reverse_rows[[s]] <- rows |>
    mutate(p_fdr = p.adjust(p.value, method = "BH"),
           cluster_p_fdr = p.adjust(cluster_p, method = "BH"))
}
write_r2r3_table(bind_rows(reverse_rows), "A6_reverse_prior_day.csv")
