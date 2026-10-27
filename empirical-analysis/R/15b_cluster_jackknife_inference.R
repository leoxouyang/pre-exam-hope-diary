source(file.path(rebuild_root, "R", "final_helpers.R"))

# Participant-cluster jackknife inference for the six primary within-person
# coefficients. Each model is refitted after deleting one participant at a
# time. This provides a resampling-based uncertainty check that does not rely
# on homoscedastic level-1 residuals.
long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
d <- long |>
  filter(eligible_primary_ge3) |>
  prepare_final_model_data()

focal_terms <- c("hope_wp", "stress_wp", "need_wp")
outcomes <- c("pa_mean", "na_mean")

primary_formula <- function(outcome) {
  as.formula(paste0(
    outcome,
    " ~ day_c + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp",
    " + (1 + hope_wp + stress_wp + need_wp || id)"
  ))
}

cluster_jackknife_rows <- function(outcome) {
  model <- fit_lmer(primary_formula(outcome), d)
  model_frame <- model@frame
  participant_ids <- unique(as.character(model_frame$id))
  n_clusters <- length(participant_ids)
  full_tidy <- broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE) |>
    filter(term %in% focal_terms)

  deleted_estimates <- lapply(participant_ids, function(deleted_id) {
    refit <- tryCatch(
      fit_lmer(
        formula(model),
        droplevels(model_frame[as.character(model_frame$id) != deleted_id, ])
      ),
      error = function(e) NULL
    )
    if (is.null(refit)) {
      return(tibble(
        term = focal_terms,
        estimate = NA_real_,
        successful = FALSE,
        singular = NA
      ))
    }
    estimates <- fixef(refit)[focal_terms]
    tibble(
      term = focal_terms,
      estimate = unname(estimates),
      successful = is.finite(unname(estimates)),
      singular = isSingular(refit, tol = 1e-4)
    )
  }) |>
    bind_rows()

  bind_rows(lapply(focal_terms, function(focal_term) {
    deleted <- deleted_estimates |>
      filter(term == focal_term, successful, is.finite(estimate))
    successful_refits <- nrow(deleted)
    if (successful_refits < 3L) {
      stop("Too few successful cluster-jackknife refits for ", outcome, ": ", focal_term)
    }
    jackknife_mean <- mean(deleted$estimate)
    jackknife_se <- sqrt(
      (successful_refits - 1) / successful_refits *
        sum((deleted$estimate - jackknife_mean)^2)
    )
    full_row <- full_tidy |> filter(term == focal_term)
    critical_value <- qt(.975, df = successful_refits - 1L)
    robust_statistic <- full_row$estimate / jackknife_se
    robust_p <- 2 * pt(-abs(robust_statistic), df = successful_refits - 1L)

    tibble(
      outcome = outcome,
      term = focal_term,
      estimate = full_row$estimate,
      model_std_error = full_row$std.error,
      model_conf_low = full_row$conf.low,
      model_conf_high = full_row$conf.high,
      cluster_jackknife_std_error = jackknife_se,
      cluster_jackknife_conf_low = full_row$estimate - critical_value * jackknife_se,
      cluster_jackknife_conf_high = full_row$estimate + critical_value * jackknife_se,
      cluster_jackknife_statistic = robust_statistic,
      cluster_jackknife_df = successful_refits - 1L,
      cluster_jackknife_p = robust_p,
      requested_refits = n_clusters,
      successful_refits = successful_refits,
      failed_refits = n_clusters - successful_refits,
      singular_refits = sum(deleted$singular %in% TRUE),
      observations = nobs(model),
      participants = n_clusters,
      method = paste0(
        "Leave-one-participant-cluster-out jackknife; t-based 95% CI with df = ",
        successful_refits - 1L
      )
    )
  }))
}

cluster_jackknife <- bind_rows(lapply(outcomes, cluster_jackknife_rows)) |>
  mutate(
    cluster_jackknife_fdr_p = p.adjust(cluster_jackknife_p, method = "BH"),
    direction_stable = sign(cluster_jackknife_conf_low) == sign(cluster_jackknife_conf_high) &
      sign(cluster_jackknife_conf_low) == sign(estimate),
    .after = cluster_jackknife_p
  )

write_final_table(
  cluster_jackknife,
  "participant_cluster_jackknife_primary.csv"
)

message(
  "Participant-cluster jackknife completed: ",
  nrow(cluster_jackknife), " focal coefficients; ",
  sum(cluster_jackknife$failed_refits), " failed refits across coefficient summaries."
)
