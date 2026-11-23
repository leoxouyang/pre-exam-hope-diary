# 22_A1_brms_multilevel_path.R — Reviewer 2, comment 3.
# Multilevel 1-1-1 path model with random a and b slopes (Bauer, Preacher, & Gil, 2006).
# The average same-day statistical indirect association is a*b + cov(a_j, b_j)
# (Kenny, Korchmaros, & Bolger, 2003). Both equations are fitted jointly in brms so that
# the person-specific a and b slopes are allowed to correlate (shared |p| ID).
# The covariance block contains the two a slopes and the b slope. Intercepts
# and direct-path slopes are modeled separately, as in the primary affect models.
# Status: current. Bayesian estimation; report posterior medians,
# 95% equal-tailed credible intervals, and posterior probabilities of direction.

suppressPackageStartupMessages({
  library(brms)
  library(posterior)
})

chains <- as.integer(Sys.getenv("R2R3_BRMS_CHAINS", unset = "4"))
iter <- as.integer(Sys.getenv("R2R3_BRMS_ITER", unset = "4000"))
warmup <- iter %/% 2
available_cores <- parallel::detectCores()
cores <- if (is.na(available_cores)) min(chains, 2L) else min(chains, available_cores)
run_sensitivity_samples <- identical(Sys.getenv("R2R3_BRMS_SENSITIVITY", unset = "0"), "1")

has_cmdstan <- requireNamespace("cmdstanr", quietly = TRUE) &&
  !is.null(tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL))
backend <- if (has_cmdstan) "cmdstanr" else "rstan"
message("brms backend: ", backend, "; chains = ", chains, "; iter = ", iter)

resp_name <- function(x) gsub("[^[:alnum:]]", "", x)

pick_column <- function(draws, candidates) {
  hit <- candidates[candidates %in% names(draws)]
  if (!length(hit)) {
    stop("None of these parameters found in the posterior: ",
         paste(candidates, collapse = ", "))
  }
  hit[1]
}

summarise_draw_vector <- function(x) {
  data.frame(
    median = stats::median(x),
    mean = mean(x),
    ci_low = unname(stats::quantile(x, .025)),
    ci_high = unname(stats::quantile(x, .975)),
    prob_positive = mean(x > 0),
    prob_negative = mean(x < 0)
  )
}

fit_path_model <- function(d, outcome, sample_name) {
  needed <- c(
    "id", "day_c", outcome, "need_mean", "hope_wp", "stress_wp", "need_wp",
    "hope_bp", "stress_bp", "need_bp"
  )
  dd <- d[stats::complete.cases(d[, needed]), needed]
  y <- resp_name(outcome)

  f_need <- bf(
    need_mean ~ day_c + hope_wp + stress_wp + hope_bp + stress_bp +
      (1 | needintercept | id) + (0 + hope_wp + stress_wp | p | id)
  )
  f_out <- bf(as.formula(paste0(
    outcome,
    " ~ day_c + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp",
    " + (1 | affectintercept | id) + (0 + hope_wp + stress_wp || id) + (0 + need_wp | p | id)"
  )))

  priors <- c(
    set_prior("normal(0, 1)", class = "b", resp = "needmean"),
    set_prior("normal(0, 1)", class = "b", resp = y),
    set_prior("student_t(3, 0, 1)", class = "sd", resp = "needmean"),
    set_prior("student_t(3, 0, 1)", class = "sd", resp = y),
    set_prior("student_t(3, 0, 1)", class = "sigma", resp = "needmean"),
    set_prior("student_t(3, 0, 1)", class = "sigma", resp = y),
    set_prior("lkj(2)", class = "cor")
  )

  fit <- brm(
    f_need + f_out + set_rescor(FALSE),
    data = dd, prior = priors,
    chains = chains, iter = iter, warmup = warmup,
    cores = cores,
    seed = r2r3_seed, backend = backend,
    control = list(adapt_delta = 0.95, max_treedepth = 12),
    file = file.path(r2r3_private_dir, paste0("A1_brms_path_covariance_", sample_name, "_", outcome)),
    file_refit = "on_change"
  )

  draws <- as_draws_df(fit)
  rows <- lapply(c("hope_wp", "stress_wp"), function(x) {
    a_col <- pick_column(draws, paste0("b_needmean_", x))
    b_col <- pick_column(draws, paste0("b_", y, "_need_wp"))
    c_col <- pick_column(draws, paste0("b_", y, "_", x))
    sd_a_col <- pick_column(draws, paste0("sd_id__needmean_", x))
    sd_b_col <- pick_column(draws, paste0("sd_id__", y, "_need_wp"))
    cor_col <- pick_column(draws, c(
      paste0("cor_id__needmean_", x, "__", y, "_need_wp"),
      paste0("cor_id__", y, "_need_wp__needmean_", x)
    ))
    a <- draws[[a_col]]
    b <- draws[[b_col]]
    direct <- draws[[c_col]]
    cov_ab <- draws[[sd_a_col]] * draws[[sd_b_col]] * draws[[cor_col]]
    indirect <- a * b + cov_ab
    quantities <- list(
      a_path = a,
      b_path = b,
      cov_ab = cov_ab,
      cor_ab = draws[[cor_col]],
      indirect_ab_only = a * b,
      indirect_average = indirect,
      direct = direct,
      total = direct + indirect
    )
    do.call(rbind, lapply(names(quantities), function(q) {
      cbind(
        data.frame(sample = sample_name, predictor = x, mediator = "need",
                   outcome = outcome, quantity = q),
        summarise_draw_vector(quantities[[q]])
      )
    }))
  })

  diag_pars <- grep("^(b_|sd_|cor_|sigma_)", variables(fit), value = TRUE)
  diag <- summarise_draws(subset_draws(as_draws_array(fit), variable = diag_pars),
                          "rhat", "ess_bulk", "ess_tail")
  np <- nuts_params(fit)
  diagnostics <- data.frame(
    sample = sample_name,
    outcome = outcome,
    n_obs = nrow(dd),
    n_participants = dplyr::n_distinct(dd$id),
    backend = backend,
    chains = chains,
    iter = iter,
    max_rhat = max(diag$rhat, na.rm = TRUE),
    min_ess_bulk = min(diag$ess_bulk, na.rm = TRUE),
    min_ess_tail = min(diag$ess_tail, na.rm = TRUE),
    divergent_transitions = sum(np$Value[np$Parameter == "divergent__"]),
    max_treedepth_hits = sum(np$Value[np$Parameter == "treedepth__"] >= 12)
  )
  fixed <- as.data.frame(fixef(fit, probs = c(.025, .975)))
  fixed$parameter <- rownames(fixed)
  fixed <- cbind(data.frame(sample = sample_name, outcome = outcome), fixed)

  list(indirect = do.call(rbind, rows), diagnostics = diagnostics, fixed = fixed)
}

samples <- if (run_sensitivity_samples) {
  c("primary_ge3", "locked_all", "sensitivity_complete7")
} else {
  "primary_ge3"
}

results <- list()
for (s in samples) {
  d <- read_model_data(s)
  for (y in names(outcome_labels)) {
    message("A1: fitting ", s, " / ", y)
    results[[paste(s, y)]] <- fit_path_model(d, y, s)
  }
}

indirect_table <- do.call(rbind, lapply(results, `[[`, "indirect"))
diagnostic_table <- do.call(rbind, lapply(results, `[[`, "diagnostics"))
fixed_table <- do.call(rbind, lapply(results, `[[`, "fixed"))

# Comparison with the submitted OLS-product estimates (Supplementary Table S8).
old_path <- file.path(final_output_dir, "tables", "same_day_indirect_cluster_bootstrap.csv")
if (file.exists(old_path)) {
  old <- read.csv(old_path)
  if ("sample" %in% names(old)) old <- old[old$sample == "primary_ge3", , drop = FALSE]
  write_r2r3_table(old, "A1_reference_submitted_ols_indirect.csv")
}

write_r2r3_table(indirect_table, "A1_brms_indirect.csv")
write_r2r3_table(diagnostic_table, "A1_brms_diagnostics.csv")
write_r2r3_table(fixed_table, "A1_brms_fixed_effects.csv")

bad <- diagnostic_table$max_rhat > 1.01 | diagnostic_table$min_ess_bulk < 400 |
  diagnostic_table$divergent_transitions > 0 | diagnostic_table$max_treedepth_hits > 0
if (any(bad)) {
  stop("A1: convergence criteria not met for at least one model. Inspect diagnostics before reporting.")
}
