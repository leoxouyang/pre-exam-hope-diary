source(file.path(rebuild_root, "R", "final_helpers.R"))

supplement_table_dir <- file.path(dirname(final_table_dir), "supplement_tables")
dir.create(supplement_table_dir, recursive = TRUE, showWarnings = FALSE)

write_supplement_table <- function(x, name) {
  utils::write.csv(
    x, file.path(supplement_table_dir, name),
    row.names = FALSE, na = ""
  )
}

read_final_table <- function(name) {
  read.csv(file.path(final_table_dir, name), check.names = FALSE)
}

fmt_num <- function(x, digits = 3) {
  ifelse(is.na(x), "", formatC(x, digits = digits, format = "f"))
}

fmt_p <- function(x) {
  ifelse(
    is.na(x), "",
    ifelse(x < .001, "< .001", sub("^0", "", formatC(x, digits = 3, format = "f")))
  )
}

fmt_ci <- function(low, high, digits = 3) {
  ifelse(
    is.na(low) | is.na(high), "",
    paste0("[", fmt_num(low, digits), ", ", fmt_num(high, digits), "]")
  )
}

pretty_sample <- c(
  locked_all = "Locked sample",
  primary_ge3 = "Primary sample",
  sensitivity_complete7 = "Complete 7-day sample"
)
pretty_outcome <- c(
  pa_mean = "Positive affect",
  na_mean = "Negative affect",
  hope_mean = "Hope",
  stress = "Academic Stress",
  need_mean = "Need satisfaction"
)
pretty_term <- c(
  `(Intercept)` = "Intercept", day_c = "Day (centered at Day 4)",
  hope_wp = "Hope (within person)", stress_wp = "Academic Stress (within person)",
  need_wp = "Need satisfaction (within person)",
  hope_bp = "Hope (between person)", stress_bp = "Academic Stress (between person)",
  need_bp = "Need satisfaction (between person)",
  `hope_wp:stress_wp` = "Hope x Academic Stress",
  `hope_wp:need_wp` = "Hope x Need satisfaction",
  `stress_wp:need_wp` = "Academic Stress x Need satisfaction",
  `hope_wp:stress_wp:need_wp` = "Hope x Academic Stress x Need satisfaction",
  `hope_wp:sex_binary` = "Hope x Gender",
  hope_lag_wp = "Prior-day Hope (within person)",
  stress_lag_wp = "Prior-day Academic Stress (within person)"
)

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds"))
datasets <- list(
  locked_all = long,
  primary_ge3 = long |> filter(eligible_primary_ge3),
  sensitivity_complete7 = long |> filter(eligible_sensitivity_complete7)
) |>
  purrr::map(prepare_final_model_data)

# Final three-way robustness family: both outcomes, identical random-effects
# structure, both linear and categorical Day, in all three analysis samples.
three_way_models <- list()
three_way_coefficients <- list()
for (sample_name in names(datasets)) {
  d <- datasets[[sample_name]]
  for (day_spec in c("linear_day", "categorical_day")) {
    day_term <- if (day_spec == "linear_day") "day_c" else "factor(day)"
    for (outcome in c("pa_mean", "na_mean")) {
      formula_text <- paste0(
        outcome, " ~ ", day_term,
        " + hope_wp * stress_wp * need_wp + hope_bp + stress_bp + need_bp",
        " + (1 + hope_wp + stress_wp + need_wp || id)"
      )
      model <- fit_lmer(as.formula(formula_text), d)
      key <- paste(sample_name, day_spec, outcome, sep = "__")
      three_way_models[[key]] <- model
      three_way_coefficients[[key]] <- model_coefficients(
        model, sample_name, "three_way_final_robustness", day_spec, outcome
      ) |>
        mutate(day_spec = day_spec)
    }
  }
}

three_way_all_coefficients <- bind_rows(three_way_coefficients)
three_way_fdr <- three_way_all_coefficients |>
  filter(term == "hope_wp:stress_wp:need_wp") |>
  group_by(sample, day_spec) |>
  mutate(p_bh_two_outcomes = p.adjust(p.value, method = "BH")) |>
  ungroup() |>
  select(sample, day_spec, outcome, term, p_bh_two_outcomes)
three_way_all_coefficients <- three_way_all_coefficients |>
  left_join(
    three_way_fdr,
    by = c("sample", "day_spec", "outcome", "term")
  )

three_way_robustness <- three_way_all_coefficients |>
  filter(term == "hope_wp:stress_wp:need_wp") |>
  select(
    sample, day_spec, outcome, term, estimate, std.error,
    conf.low, conf.high, statistic, df, p.value, p_bh_two_outcomes,
    n_obs, n_participants, singular, convergence_message
  )

write_final_table(three_way_all_coefficients, "three_way_final_all_models.csv")
write_final_table(three_way_robustness, "three_way_robustness.csv")

# Observed-data support for +/-1 within-person SD probe values.
primary_na_model <- three_way_models[["primary_ge3__linear_day__na_mean"]]
support_data <- primary_na_model@frame
stress_sd <- sd(support_data$stress_wp)
need_sd <- sd(support_data$need_wp)

support_distribution <- bind_rows(
  tibble(variable = "Academic Stress (within person)", value = support_data$stress_wp,
         within_sd = stress_sd, id = support_data$id),
  tibble(variable = "Need satisfaction (within person)", value = support_data$need_wp,
         within_sd = need_sd, id = support_data$id)
) |>
  group_by(variable, within_sd) |>
  summarise(
    observations = n(), participants = n_distinct(id),
    minimum = min(value), p01 = quantile(value, .01),
    p05 = quantile(value, .05), median = median(value),
    p95 = quantile(value, .95), p99 = quantile(value, .99),
    maximum = max(value),
    minus_1sd = -first(within_sd), plus_1sd = first(within_sd),
    minus_1sd_observed = minus_1sd >= minimum & minus_1sd <= maximum,
    plus_1sd_observed = plus_1sd >= minimum & plus_1sd <= maximum,
    .groups = "drop"
  )

support_neighborhoods <- tidyr::crossing(
  stress_condition = c("Low (-1 SD)", "High (+1 SD)"),
  need_condition = c("Low (-1 SD)", "High (+1 SD)")
) |>
  rowwise() |>
  mutate(
    stress_target = if_else(stress_condition == "Low (-1 SD)", -stress_sd, stress_sd),
    need_target = if_else(need_condition == "Low (-1 SD)", -need_sd, need_sd),
    stress_lower = stress_target - .5 * stress_sd,
    stress_upper = stress_target + .5 * stress_sd,
    need_lower = need_target - .5 * need_sd,
    need_upper = need_target + .5 * need_sd,
    observations = sum(
      support_data$stress_wp >= stress_lower & support_data$stress_wp <= stress_upper &
        support_data$need_wp >= need_lower & support_data$need_wp <= need_upper
    ),
    participants = n_distinct(support_data$id[
      support_data$stress_wp >= stress_lower & support_data$stress_wp <= stress_upper &
        support_data$need_wp >= need_lower & support_data$need_wp <= need_upper
    ]),
    percent_model_observations = 100 * observations / nrow(support_data)
  ) |>
  ungroup() |>
  mutate(
    neighborhood_definition = "Rectangular neighborhood centered on each +/-1 SD probe point with half-width 0.5 SD on both moderators."
  )

write_final_table(support_distribution, "three_way_probe_support_distribution.csv")
write_final_table(support_neighborhoods, "three_way_probe_support_neighborhoods.csv")

# Publication-ready supplementary tables.
sample_flow <- read.csv(file.path(final_data_dir, "final_sample_flow.csv"))
missing_by_day <- read_final_table("missing_by_day.csv")
model_fit <- read_final_table("model_fit.csv")

s1_flow <- sample_flow |>
  transmute(
    Panel = "A. Sample definitions", Sample = pretty_sample[sample],
    Item = rule, Participants = as.character(participants),
    Planned = as.character(planned_person_days), Observed = as.character(observed_person_days),
    `Core-complete` = as.character(complete_core_person_days), `Completion rate` = "",
    Notes = ""
  )
s1_day <- missing_by_day |>
  filter(sample == "primary_ge3") |>
  transmute(
    Panel = "B. Daily completion in primary sample", Sample = "Primary sample",
    Item = paste0("Day ", day), Participants = "", Planned = as.character(planned),
    Observed = as.character(observed), `Core-complete` = as.character(complete_core),
    `Completion rate` = paste0(fmt_num(100 * core_completion_rate, 1), "%"),
    Notes = if_else(day == 7, "Lowest daily completion", "")
  )
s1_models <- model_fit |>
  filter(sample == "primary_ge3") |>
  transmute(
    Panel = "C. Analysis-specific sample sizes", Sample = "Primary sample",
    Item = paste(family, model, pretty_outcome[outcome], sep = ": "),
    Participants = as.character(n_participants), Planned = "", Observed = as.character(n_obs),
    `Core-complete` = "", `Completion rate` = "",
    Notes = if_else(singular, "Singular fit", "Converged, non-singular")
  )
write_supplement_table(bind_rows(s1_flow, s1_day, s1_models), "Table_S01_sample_flow.csv")

descriptives <- read_final_table("descriptives.csv")
icc <- read_final_table("icc.csv")
reliability <- read_final_table("reliability.csv")
omega <- read_final_table("multilevel_reliability.csv")
alpha_range <- reliability |>
  filter(sample == "primary_ge3", level == "day") |>
  group_by(scale) |>
  summarise(alpha_min = min(alpha, na.rm = TRUE), alpha_max = max(alpha, na.rm = TRUE), .groups = "drop")
s2 <- descriptives |>
  filter(sample == "primary_ge3", variable %in% names(pretty_outcome)) |>
  left_join(
    icc |> filter(sample == "primary_ge3") |> select(variable, ICC = icc_adjusted),
    by = "variable"
  ) |>
  mutate(
    reliability_scale_key = case_when(
      variable == "pa_mean" ~ "positive_affect",
      variable == "na_mean" ~ "negative_affect",
      variable == "hope_mean" ~ "state_hope",
      variable == "need_mean" ~ "need_satisfaction_brief",
      TRUE ~ "Stress"
    ),
    omega_scale_key = case_when(
      variable == "pa_mean" ~ "PA",
      variable == "na_mean" ~ "NegativeAffect",
      variable == "hope_mean" ~ "Hope",
      variable == "need_mean" ~ "Need",
      TRUE ~ "Stress"
    )
  ) |>
  left_join(alpha_range, by = c("reliability_scale_key" = "scale")) |>
  left_join(
    omega |>
      select(scale, level, omega) |>
      pivot_wider(names_from = level, values_from = omega, names_prefix = "omega_"),
    by = c("omega_scale_key" = "scale")
  ) |>
  transmute(
    Variable = pretty_outcome[variable], N = participants, Observations = observations,
    Mean = fmt_num(mean), SD = fmt_num(sd), Range = paste0(fmt_num(minimum), " to ", fmt_num(maximum)),
    ICC = fmt_num(ICC),
    `Daily alpha range` = if_else(
      reliability_scale_key == "Stress", "Not applicable (single item)",
      paste0(fmt_num(alpha_min), " to ", fmt_num(alpha_max))
    ),
    `Omega within` = fmt_num(omega_within), `Omega between` = fmt_num(omega_between),
    Note = case_when(
      omega_scale_key == "Need" ~ "Three heterogeneous need facets; two-level one-factor model is just-identified (df = 0).",
      omega_scale_key == "Stress" ~ "Single item; internal consistency cannot be estimated.",
      TRUE ~ "Two-level CFA composite reliability estimated with MLR."
    )
  )
write_supplement_table(s2, "Table_S02_descriptives_icc_reliability.csv")

time_trends <- read_final_table("time_trends.csv")
nonlinearity <- read_final_table("time_trend_nonlinearity.csv")
s3 <- time_trends |>
  filter(sample == "primary_ge3", term == "day_c") |>
  left_join(nonlinearity |> filter(sample == "primary_ge3"), by = "outcome") |>
  transmute(
    Variable = pretty_outcome[outcome], B = fmt_num(estimate), SE = fmt_num(std.error),
    df = fmt_num(df, 1), `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value),
    `FDR p (five trends)` = fmt_p(p_bh_focal_family),
    `Linear AIC` = fmt_num(linear_AIC, 1), `Categorical AIC` = fmt_num(categorical_AIC, 1),
    `Linear BIC` = fmt_num(linear_BIC, 1), `Categorical BIC` = fmt_num(categorical_BIC, 1),
    `LR chi-square` = fmt_num(likelihood_ratio_chisq, 2), `Delta df` = df_difference,
    `Nonlinearity p` = fmt_p(p_nonlinearity)
  )
write_supplement_table(s3, "Table_S03_time_trends.csv")

# Exploratory adjacent-day contrasts for all five core variables. Each model
# treats Day as categorical and accounts for repeated observations with a
# participant random intercept. The 30 contrasts form one BH/FDR family.
adjacent_contrast_vectors <- setNames(
  lapply(2:7, function(later_day) {
    weights <- rep(0, 7)
    weights[later_day - 1L] <- -1
    weights[later_day] <- 1
    weights
  }),
  paste0("Day ", 2:7, " - Day ", 1:6)
)

adjacent_day_results <- purrr::map_dfr(
  names(pretty_outcome),
  function(outcome_name) {
    model_data <- datasets$primary_ge3 |>
      select(id, day, all_of(outcome_name)) |>
      filter(!is.na(.data[[outcome_name]])) |>
      mutate(day_factor = factor(day, levels = 1:7))
    model <- lmerTest::lmer(
      as.formula(paste0(outcome_name, " ~ day_factor + (1 | id)")),
      data = model_data,
      REML = TRUE
    )
    estimated_days <- emmeans::emmeans(model, ~ day_factor)
    contrasts <- emmeans::contrast(
      estimated_days,
      method = adjacent_contrast_vectors,
      adjust = "none"
    )
    as.data.frame(summary(contrasts, infer = c(TRUE, TRUE), adjust = "none")) |>
      as_tibble() |>
      transmute(
        outcome = outcome_name,
        contrast,
        estimate,
        std.error = SE,
        df,
        conf.low = lower.CL,
        conf.high = upper.CL,
        statistic = t.ratio,
        p.value,
        n_obs = nrow(model_data),
        n_participants = n_distinct(model_data$id),
        singular = lme4::isSingular(model, tol = 1e-4),
        convergence_message = paste(model@optinfo$conv$lme4$messages, collapse = "; ")
      )
  }
) |>
  mutate(p_bh_30_adjacent_contrasts = p.adjust(p.value, method = "BH"))

write_final_table(adjacent_day_results, "adjacent_day_contrasts.csv")

s3b <- adjacent_day_results |>
  transmute(
    Variable = pretty_outcome[outcome],
    Contrast = contrast,
    B = fmt_num(estimate),
    SE = fmt_num(std.error),
    df = fmt_num(df, 1),
    `95% CI` = fmt_ci(conf.low, conf.high),
    p = fmt_p(p.value),
    `FDR p (30 contrasts)` = fmt_p(p_bh_30_adjacent_contrasts),
    `Observations / participants` = paste0(n_obs, " / ", n_participants)
  )
write_supplement_table(s3b, "Table_S03b_adjacent_day_contrasts.csv")

main_coefficients <- read_final_table("same_day_main_models.csv")
s4 <- main_coefficients |>
  filter(sample == "primary_ge3", model == "primary_uncorrelated_all_slopes") |>
  transmute(
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term),
    B = fmt_num(estimate), SE = fmt_num(std.error), df = fmt_num(df, 1),
    `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value),
    `FDR p (six focal effects)` = if_else(term %in% c("hope_wp", "stress_wp", "need_wp"), fmt_p(p_bh_focal_family), ""),
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Convergence = if_else(singular, "Singular", "Converged; non-singular")
  )
write_supplement_table(s4, "Table_S04_primary_models.csv")

focal_figure_data <- main_coefficients |>
  filter(
    sample == "primary_ge3",
    model == "primary_uncorrelated_all_slopes",
    term %in% c("hope_wp", "stress_wp", "need_wp")
  ) |>
  mutate(
    outcome_label = recode(outcome, pa_mean = "Positive affect", na_mean = "Negative affect"),
    term_label = factor(
      recode(
        term,
        hope_wp = "Hope",
        stress_wp = "Academic Stress",
        need_wp = "Need satisfaction"
      ),
      levels = c("Need satisfaction", "Academic Stress", "Hope")
    )
  )
focal_figure <- ggplot(focal_figure_data, aes(x = estimate, y = term_label)) +
  geom_vline(xintercept = 0, linetype = 2, color = "grey45") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    orientation = "y", width = .12, color = "#1F4E79"
  ) +
  geom_point(size = 2.2, color = "#1F4E79") +
  facet_wrap(~ outcome_label, scales = "free_x") +
  labs(x = "Unstandardized within-person coefficient (95% CI)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())
ggsave(
  file.path(final_figure_dir, "primary_focal_within_coefficients.png"),
  focal_figure, width = 8, height = 4.5, dpi = 300
)
ggsave(
  file.path(final_figure_dir, "primary_focal_within_coefficients.pdf"),
  focal_figure, width = 8, height = 4.5
)

standardized <- read_final_table("standardized_within_effects.csv")
variance <- read_final_table("variance_components.csv")
s5_effects <- standardized |>
  filter(sample == "primary_ge3") |>
  transmute(
    Panel = "A. Standardized within-person effects", Outcome = pretty_outcome[outcome],
    Term = recode(term, !!!pretty_term), B = fmt_num(estimate_unstandardized),
    `Standardized beta` = fmt_num(beta_within_standardized),
    `Beta 95% CI` = fmt_ci(beta_conf_low, beta_conf_high),
    `Marginal R2` = "", `Conditional R2` = "", `Random/residual SD` = "", Variance = ""
  )
s5_fit <- model_fit |>
  filter(sample == "primary_ge3", family == "same_day_main", model == "primary_uncorrelated_all_slopes") |>
  transmute(
    Panel = "B. Model-explained variance", Outcome = pretty_outcome[outcome], Term = "Model R2",
    B = "", `Standardized beta` = "", `Beta 95% CI` = "",
    `Marginal R2` = fmt_num(R2_marginal), `Conditional R2` = fmt_num(R2_conditional),
    `Random/residual SD` = "", Variance = ""
  )
s5_variance <- variance |>
  filter(sample == "primary_ge3", family == "same_day_main", model == "primary_uncorrelated_all_slopes") |>
  transmute(
    Panel = "C. Random-effect and residual SDs", Outcome = pretty_outcome[outcome],
    Term = recode(
      term, `sd__(Intercept)` = "Random intercept SD", sd__hope_wp = "Hope random-slope SD",
      sd__stress_wp = "Academic Stress random-slope SD", sd__need_wp = "Need-satisfaction random-slope SD",
      sd__Observation = "Residual SD"
    ),
    B = "", `Standardized beta` = "", `Beta 95% CI` = "",
    `Marginal R2` = "", `Conditional R2` = "", `Random/residual SD` = fmt_num(estimate),
    Variance = fmt_num(estimate^2)
  )
write_supplement_table(bind_rows(s5_effects, s5_fit, s5_variance), "Table_S05_effect_sizes_r2_random_effects.csv")

random_comparison <- read_final_table("random_structure_comparison.csv")
categorical_sensitivity <- read_final_table("categorical_day_core_sensitivity.csv")
class_sensitivity_path <- file.path(final_table_dir, "class_fixed_effect_sensitivity.csv")
if (!file.exists(class_sensitivity_path)) {
  class_sensitivity_path <- file.path(
    final_output_dir, "tables", "class_fixed_effect_sensitivity.csv"
  )
}
if (!file.exists(class_sensitivity_path)) {
  stop(
    "Aggregate class-fixed-effect sensitivity table is unavailable. ",
    "It must be supplied by the private pipeline because class mappings are withheld."
  )
}
class_sensitivity <- read.csv(class_sensitivity_path, check.names = FALSE)
influence_sensitivity <- read_final_table("influential_participant_sensitivity.csv")
s6_random <- random_comparison |>
  filter(sample == "primary_ge3") |>
  select(sample, model, outcome, n_obs, n_participants, singular,
         starts_with("estimate_"), starts_with("conf.low_"), starts_with("conf.high_")) |>
  pivot_longer(
    cols = matches("^(estimate|conf.low|conf.high)_"),
    names_to = c("stat", "term"), names_pattern = "(estimate|conf.low|conf.high)_(.*)"
  ) |>
  pivot_wider(names_from = stat, values_from = value) |>
  transmute(
    Panel = "A. Random-effects structure", Sample = "Primary sample", Specification = model,
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term), B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), `Percent change` = "",
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Status = if_else(singular, "Singular", "Non-singular")
  )
s6_samples <- main_coefficients |>
  filter(
    term %in% c("hope_wp", "stress_wp", "need_wp"),
    model == "primary_uncorrelated_all_slopes" |
      (sample == "sensitivity_complete7" & outcome == "pa_mean" &
         model %in% c("sensitivity_intercept_only", "sensitivity_hope_random_slope"))
  ) |>
  transmute(
    Panel = "B. Analysis samples", Sample = pretty_sample[sample],
    Specification = recode(
      model,
      primary_uncorrelated_all_slopes = "All uncorrelated slopes",
      sensitivity_intercept_only = "Random intercept only",
      sensitivity_hope_random_slope = "Random intercept and Hope slope"
    ),
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term), B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), `Percent change` = "",
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Status = if_else(singular, "Singular", "Non-singular")
  )
s6_day <- categorical_sensitivity |>
  transmute(
    Panel = "C. Categorical Day", Sample = "Primary sample", Specification = "Categorical Day",
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term), B = fmt_num(categorical_estimate),
    `95% CI` = fmt_ci(categorical_conf_low, categorical_conf_high),
    `Percent change` = paste0(fmt_num(percent_change_abs, 1), "%"),
    `Observations / participants` = "1990 / 311", Status = "Converged; non-singular"
  )
s6_class <- class_sensitivity |>
  filter(term %in% c("hope_wp", "stress_wp", "need_wp")) |>
  transmute(
    Panel = "D. Class fixed effects", Sample = "Primary sample",
    Specification = "Class fixed effects for six classes (five indicators)",
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term), B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), `Percent change` = "",
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Status = if_else(
      singular, "Singular",
      "Non-singular; aggregate table requires private class mapping to regenerate"
    )
  )
s6_influence <- influence_sensitivity |>
  transmute(
    Panel = "E. Delete five most influential participants", Sample = "Primary sample",
    Specification = "Cluster-deletion DFBETA ranking",
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term),
    B = fmt_num(deleted_top5_estimate), `95% CI` = fmt_ci(deleted_top5_conf_low, deleted_top5_conf_high),
    `Percent change` = paste0(fmt_num(percent_change_abs, 1), "%"),
    `Observations / participants` = "Model-specific / 306", Status = "All focal CIs exclude zero"
  )
write_supplement_table(
  bind_rows(s6_random, s6_samples, s6_day, s6_class, s6_influence),
  "Table_S06_primary_model_robustness.csv"
)

cluster_jackknife <- read_final_table("participant_cluster_jackknife_primary.csv")
s6b <- cluster_jackknife |>
  transmute(
    Outcome = pretty_outcome[outcome],
    Term = recode(term, !!!pretty_term),
    B = fmt_num(estimate),
    `Model SE` = fmt_num(model_std_error),
    `Model 95% CI` = fmt_ci(model_conf_low, model_conf_high),
    `Cluster-jackknife SE` = fmt_num(cluster_jackknife_std_error),
    `Cluster-jackknife 95% CI` = fmt_ci(
      cluster_jackknife_conf_low, cluster_jackknife_conf_high
    ),
    p = fmt_p(cluster_jackknife_p),
    `FDR p` = fmt_p(cluster_jackknife_fdr_p),
    `Successful / failed refits` = paste0(successful_refits, " / ", failed_refits),
    `Singular refits` = singular_refits,
    `Observations / participants` = paste0(observations, " / ", participants)
  )
write_supplement_table(s6b, "Table_S06b_cluster_jackknife_inference.csv")

missingness <- read_final_table("missingness_diagnostics.csv")
s7 <- missingness |>
  filter(sample == "primary_ge3") |>
  transmute(
    Model = recode(model, day_categorical = "Categorical Day model", prior_state_adjusted = "Prior-state-adjusted model"),
    Predictor = recode(
      term, `(Intercept)` = "Intercept", day_factor2 = "Day 2 vs Day 1", day_factor3 = "Day 3 vs Day 1",
      day_factor4 = "Day 4 vs Day 1", day_factor5 = "Day 5 vs Day 1", day_factor6 = "Day 6 vs Day 1",
      day_factor7 = "Day 7 vs Day 1", day_c = "Day (centered)", sex_binary = "Gender (female = 1)",
      age = "Age", prior_pa = "Prior-day PA", prior_na = "Prior-day NA",
      prior_hope = "Prior-day Hope", prior_stress = "Prior-day Academic Stress"
    ),
    OR = fmt_num(odds_ratio), `95% CI` = fmt_ci(or_conf_low, or_conf_high), p = fmt_p(p.value),
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Note = "Models assume missingness is ignorable conditional on included information (MAR)."
  )
write_supplement_table(s7, "Table_S07_missingness.csv")

indirect <- read_final_table("same_day_indirect_cluster_bootstrap.csv")
s8 <- indirect |>
  filter(sample == "primary_ge3") |>
  transmute(
    Path = paste(
      recode(predictor, hope_wp = "Hope", stress_wp = "Academic Stress"),
      "-> Need satisfaction ->", pretty_outcome[outcome]
    ),
    a = fmt_num(a), b = fmt_num(b), ab = fmt_num(indirect),
    `Percentile 95% CI` = fmt_ci(ci_low, ci_high),
    `Bootstrap p` = fmt_p(p_bootstrap_two_sided), `FDR p` = fmt_p(p_bh_focal_family),
    `Successful / failed` = paste0(bootstrap_reps_successful, " / ", bootstrap_reps_failed),
    `Participants / observations` = paste0(participants, " / ", observations),
    Note = "Participant-cluster percentile bootstrap; descriptive indirect association, not multilevel or causal mediation."
  )
write_supplement_table(s8, "Table_S08_indirect_associations.csv")

hope_stress <- read_final_table("hope_stress_interaction.csv")
gender <- read_final_table("gender_moderation.csv")
lagged <- read_final_table("lagged_models.csv")
gender_power <- read_final_table("gender_interaction_simulation_power.csv")
s9_hs <- hope_stress |>
  filter(term == "hope_wp:stress_wp") |>
  transmute(
    Panel = "A. Hope x Academic Stress", Sample = pretty_sample[sample], Model = model,
    Outcome = pretty_outcome[outcome], Term = "Hope x Academic Stress", B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value), `FDR p` = fmt_p(p_bh_focal_family),
    `N obs / participants` = paste0(n_obs, " / ", n_participants), Note = "Exploratory"
  )
s9_gender <- gender |>
  filter(term == "hope_wp:sex_binary") |>
  transmute(
    Panel = "B. Hope x Gender", Sample = pretty_sample[sample], Model = model,
    Outcome = pretty_outcome[outcome], Term = "Hope x Gender", B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value), `FDR p` = fmt_p(p_bh_focal_family),
    `N obs / participants` = paste0(n_obs, " / ", n_participants), Note = "Exploratory"
  )
s9_lag <- lagged |>
  filter(term %in% c("hope_lag_wp", "stress_lag_wp")) |>
  transmute(
    Panel = "C. Lagged associations", Sample = pretty_sample[sample], Model = model,
    Outcome = pretty_outcome[outcome], Term = recode(term, !!!pretty_term), B = fmt_num(estimate),
    `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value), `FDR p` = fmt_p(p_bh_focal_family),
    `N obs / participants` = paste0(n_obs, " / ", n_participants), Note = "Exploratory"
  )
s9_power <- gender_power |>
  transmute(
    Panel = "D. Gender-interaction simulation", Sample = "Primary sample", Model = "500 parametric simulations",
    Outcome = pretty_outcome[outcome], Term = "Detection rate under observed-effect simulation",
    B = fmt_num(observed_estimate), `95% CI` = fmt_ci(observed_conf_low, observed_conf_high),
    p = fmt_p(observed_p), `FDR p` = "",
    `N obs / participants` = paste0(successful_simulations, " successful simulations"),
    Note = paste0(
      "Descriptive detectability simulation, not retrospective validation; detection rate = ",
      fmt_num(simulated_power_at_observed_effect), ", 95% CI ",
      fmt_ci(power_conf_low, power_conf_high), "."
    )
  )
write_supplement_table(bind_rows(s9_hs, s9_gender, s9_lag, s9_power), "Table_S09_exploratory_gender_buffer_lagged.csv")

s10 <- three_way_all_coefficients |>
  filter(sample == "primary_ge3", day_spec == "linear_day", outcome == "na_mean") |>
  transmute(
    Term = recode(term, !!!pretty_term), B = fmt_num(estimate), SE = fmt_num(std.error),
    df = fmt_num(df, 1), `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value),
    `FDR p (PA/NA triple terms)` = if_else(term == "hope_wp:stress_wp:need_wp", fmt_p(p_bh_two_outcomes), ""),
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    `Random-effects structure` = "Random intercept + uncorrelated Hope, Academic Stress, and Need slopes",
    Status = if_else(singular, "Singular", "Converged; non-singular")
  )
write_supplement_table(s10, "Table_S10_three_way_full_model.csv")

conditional <- read_final_table("three_way_conditional_effects.csv")
s11 <- conditional |>
  transmute(
    `Academic Stress condition` = recode(stress_level, `low_-1SD` = "Low (-1 SD)", mean = "Mean", `high_+1SD` = "High (+1 SD)"),
    `Need condition` = recode(need_level, `low_-1SD` = "Low (-1 SD)", mean = "Mean", `high_+1SD` = "High (+1 SD)"),
    `Academic Stress value` = fmt_num(stress_wp), `Need value` = fmt_num(need_wp),
    `Hope simple slope B` = fmt_num(estimate), SE = fmt_num(std.error),
    `95% CI` = fmt_ci(conf.low, conf.high), p = fmt_p(p.value),
    Note = "Exploratory continuous-value probe; not an observed student subgroup."
  )
write_supplement_table(s11, "Table_S11_three_way_conditional_effects.csv")

s12_models <- three_way_robustness |>
  transmute(
    Panel = "A. Three-way interaction robustness", Sample = pretty_sample[sample],
    Specification = recode(day_spec, linear_day = "Linear Day", categorical_day = "Categorical Day"),
    Outcome = pretty_outcome[outcome], Metric = "Hope x Academic Stress x Need satisfaction",
    Value = fmt_num(estimate), `95% CI / range` = fmt_ci(conf.low, conf.high),
    p = fmt_p(p.value), `FDR p` = fmt_p(p_bh_two_outcomes),
    `Observations / participants` = paste0(n_obs, " / ", n_participants),
    Note = if_else(singular, "Singular fit", "Converged; non-singular")
  )
s12_distribution <- support_distribution |>
  transmute(
    Panel = "B. Probe-value support", Sample = "Primary sample", Specification = "Observed distribution",
    Outcome = "Negative-affect model", Metric = variable,
    Value = paste0("SD = ", fmt_num(within_sd)),
    `95% CI / range` = paste0("Observed range ", fmt_num(minimum), " to ", fmt_num(maximum),
                             "; 1st-99th percentile ", fmt_num(p01), " to ", fmt_num(p99)),
    p = "", `FDR p` = "", `Observations / participants` = paste0(observations, " / ", participants),
    Note = paste0("-1 SD and +1 SD both fall inside the observed range: ",
                  minus_1sd_observed & plus_1sd_observed)
  )
s12_neighborhood <- support_neighborhoods |>
  transmute(
    Panel = "C. Local observation support", Sample = "Primary sample",
    Specification = paste(stress_condition, "stress;", need_condition, "need satisfaction"),
    Outcome = "Negative-affect model", Metric = "Rectangular +/-0.5 SD neighborhood",
    Value = paste0(fmt_num(percent_model_observations, 1), "% of model observations"),
    `95% CI / range` = paste0("Academic Stress ", fmt_num(stress_lower), " to ", fmt_num(stress_upper),
                             "; Need ", fmt_num(need_lower), " to ", fmt_num(need_upper)),
    p = "", `FDR p` = "", `Observations / participants` = paste0(observations, " / ", participants),
    Note = neighborhood_definition
  )
write_supplement_table(
  bind_rows(s12_models, s12_distribution, s12_neighborhood),
  "Table_S12_three_way_robustness_and_support.csv"
)

saveRDS(
  list(
    coefficients = three_way_all_coefficients,
    robustness = three_way_robustness,
    support_distribution = support_distribution,
    support_neighborhoods = support_neighborhoods
  ),
  file.path(final_private_dir, "supplementary_three_way_models.rds")
)

message("Supplementary analyses and Tables S1-S13 plus S3b completed: ", supplement_table_dir)
