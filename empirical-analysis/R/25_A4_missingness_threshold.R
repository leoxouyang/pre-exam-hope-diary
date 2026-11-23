# 25_A4_missingness_threshold.R — Reviewer 2, comment 6; Reviewer 3 (missing data, attrition).
# (1) Excluded (n = 48) vs. included (n = 311) participants.
# (2) Inclusion-threshold sensitivity: one through seven core days.
# (3) Pattern-mixture check: completion count x within-person predictors.
# (4) Multilevel multiple imputation under MAR (mitml::panImpute) on the full 7-day grid.
# (5) Delta-adjusted MNAR sensitivity: imputed outcome values shifted in the unfavourable
#     direction (PA lower, NA higher) by 0.25 and 0.50 within-person SD.
# Status: current (added 2026-11-20).

suppressPackageStartupMessages({
  library(mitml)
})

m_imputations <- as.integer(Sys.getenv("R2R3_MI_M", unset = "20"))
n_burn <- as.integer(Sys.getenv("R2R3_MI_BURN", unset = "10000"))
n_iter <- as.integer(Sys.getenv("R2R3_MI_ITER", unset = "500"))

grid <- read_full_grid()

# ---- (1) Excluded vs included -------------------------------------------------------
first_core <- grid |>
  filter(complete_core) |>
  arrange(id, day) |>
  group_by(id) |>
  slice(1) |>
  ungroup() |>
  select(id, first_core_day = day, first_pa = pa_mean, first_na = na_mean,
         first_hope = hope_mean, first_stress = stress, first_need = need_mean)

people <- grid |>
  group_by(id) |>
  summarise(
    age = first(age), sex = first(sex), sex_binary = first(sex_binary),
    class_id = first(class_id), valid_core_days = first(valid_core_days),
    included = first(eligible_primary_ge3), .groups = "drop"
  ) |>
  left_join(first_core, by = "id") |>
  mutate(group = if_else(included, "included", "excluded"))

write_r2r3_table(
  people |> count(group, valid_core_days, name = "participants"),
  "A4_core_day_distribution_by_group.csv"
)
write_r2r3_table(
  people |> mutate(sex = if_else(is.na(sex) | sex == "", "missing", sex)) |>
    count(group, sex, name = "participants"),
  "A4_sex_by_group.csv"
)

hedges_g <- function(x, g) {
  a <- x[g == "excluded" & !is.na(x)]
  b <- x[g == "included" & !is.na(x)]
  if (length(a) < 2 || length(b) < 2) return(NA_real_)
  sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))
  j <- 1 - 3 / (4 * (length(a) + length(b)) - 9)
  j * (mean(a) - mean(b)) / sp
}

continuous <- c("age", "first_pa", "first_na", "first_hope", "first_stress", "first_need")
cont_rows <- bind_rows(lapply(continuous, function(v) {
  x <- people[[v]]
  g <- people$group
  tt <- tryCatch(t.test(x ~ g), error = function(e) NULL)
  data.frame(
    variable = v,
    n_excluded = sum(g == "excluded" & !is.na(x)),
    n_included = sum(g == "included" & !is.na(x)),
    mean_excluded = mean(x[g == "excluded"], na.rm = TRUE),
    mean_included = mean(x[g == "included"], na.rm = TRUE),
    hedges_g_excluded_minus_included = hedges_g(x, g),
    welch_t = if (is.null(tt)) NA_real_ else unname(tt$statistic),
    welch_df = if (is.null(tt)) NA_real_ else unname(tt$parameter),
    p = if (is.null(tt)) NA_real_ else tt$p.value
  )
}))

sex_known <- people |> filter(!is.na(sex_binary))
sex_test <- fisher.test(table(sex_known$group, sex_known$sex_binary))
set.seed(r2r3_seed)
class_test <- fisher.test(table(people$group, people$class_id), simulate.p.value = TRUE, B = 1e5)
cat_rows <- data.frame(
  variable = c("odds of exclusion: male vs female (known sex only)", "class"),
  test = c("Fisher exact", "Fisher exact (simulated p, B = 100000)"),
  odds_ratio = c(unname(sex_test$estimate), NA_real_),
  p = c(sex_test$p.value, class_test$p.value)
)
write_r2r3_table(cont_rows, "A4_excluded_vs_included_continuous.csv")
write_r2r3_table(cat_rows, "A4_excluded_vs_included_categorical.csv")

logit_data <- people |>
  filter(!is.na(first_core_day)) |>
  mutate(excluded = as.integer(group == "excluded"))
logit <- tryCatch(
  glm(excluded ~ sex_binary + age + first_pa + first_na + first_hope + first_stress + first_need,
      data = logit_data, family = binomial()),
  error = function(e) NULL
)
if (!is.null(logit)) {
  lg <- broom::tidy(logit, conf.int = TRUE, exponentiate = TRUE)
  lg$n <- nobs(logit)
  write_r2r3_table(lg, "A4_exclusion_logistic.csv")
}

# ---- (2) Threshold sensitivity --------------------------------------------------------
locked <- read_model_data("locked_all")
reference <- primary_reference(read_model_data("primary_ge3"))
threshold_rows <- list()
for (k in 1:7) {
  dk <- if (k == 7L) filter(locked, valid_core_days == 7L) else filter(locked, valid_core_days >= k)
  label <- if (k == 7L) "7 core days" else paste0(">= ", k, " core days")
  for (y in names(outcome_labels)) {
    m <- fit_primary(dk, y)
    threshold_rows[[paste(k, y)]] <- focal_rows(m, label, "A4", "threshold", y)
  }
}
threshold_table <- bind_rows(threshold_rows) |>
  add_percent_change(reference) |>
  mutate(ci_excludes_zero = conf.low > 0 | conf.high < 0,
         direction_unchanged = sign(estimate) == sign(reference_estimate))
write_r2r3_table(threshold_table, "A4_threshold_sensitivity.csv")

# ---- (3) Pattern-mixture check ----------------------------------------------------------
primary <- read_model_data("primary_ge3")
completion_mean <- primary |> distinct(id, valid_core_days) |> pull(valid_core_days) |> mean()
primary <- primary |> mutate(completion_c = valid_core_days - completion_mean)
pm_rows <- bind_rows(lapply(names(outcome_labels), function(y) {
  m <- fit_primary(primary, y, extra = c(
    "completion_c", "completion_c:hope_wp", "completion_c:stress_wp", "completion_c:need_wp"
  ))
  model_coefficients(m, "primary_ge3", "A4", "pattern_mixture", y) |>
    filter(str_detect(term, "completion_c"))
})) |>
  group_by(is_interaction = str_detect(term, ":")) |>
  mutate(p_fdr = p.adjust(p.value, method = "BH")) |>
  ungroup()
write_r2r3_table(pm_rows, "A4_pattern_mixture.csv")

# ---- (4) Multilevel multiple imputation -------------------------------------------------
imp_vars <- c("pa_mean", "na_mean", "hope_mean", "stress", "need_mean")
mi_data <- grid |>
  filter(valid_core_days >= 1L) |>
  arrange(id, day) |>
  mutate(
    id_num = as.integer(factor(id)),
    sex_male = as.integer(sex %in% "male"),
    sex_unknown = as.integer(!(sex %in% c("male", "female")))
  )
for (k in 2:7) mi_data[[paste0("day", k)]] <- as.numeric(mi_data$day == k)
class_levels <- sort(unique(mi_data$class_id))
for (cl in class_levels[-1]) mi_data[[paste0("class_", cl)]] <- as.numeric(mi_data$class_id == cl)
predictors <- c(paste0("day", 2:7), paste0("class_", class_levels[-1]),
                "sex_male", "sex_unknown")
# A predictor may have no variation in an authorized alternative dataset.
predictors <- predictors[vapply(mi_data[predictors], function(x) length(unique(x)) > 1L, logical(1))]
mi_data$row_id <- seq_len(nrow(mi_data))
mi_input <- as.data.frame(mi_data[, c("row_id", "id_num", "day", imp_vars, predictors)])

missing_flags <- as.data.frame(lapply(mi_input[, imp_vars], is.na))
mi_formula <- as.formula(paste(
  paste(imp_vars, collapse = " + "), "~ 1 +", paste(predictors, collapse = " + "), "+ (1 | id_num)"
))
set.seed(r2r3_seed)
imp <- panImpute(mi_input, formula = mi_formula, n.burn = n_burn, n.iter = n_iter,
                 m = m_imputations, seed = r2r3_seed)
saveRDS(imp, file.path(r2r3_private_dir, "A4_panImpute.rds"))
conv_txt <- tryCatch(capture.output(summary(imp)), error = function(e) conditionMessage(e))
writeLines(conv_txt, file.path(r2r3_dir, "A4_mi_summary.txt"))
completed <- mitmlComplete(imp, print = "all")

# The imputation model is Gaussian. Document excursions beyond the scale boundaries.
scale_max <- c(pa_mean = 6, na_mean = 6, hope_mean = 8, stress = 10, need_mean = 6)
range_rows <- bind_rows(lapply(names(scale_max), function(v) {
  rows <- is.na(mi_input[[v]])
  values <- unlist(lapply(completed, function(z) z[[v]][match(mi_input$row_id[rows], z$row_id)]))
  data.frame(variable = v, imputed_draws = length(values),
             out_of_range = sum(values < 1 | values > scale_max[[v]]))
}))
write_r2r3_table(range_rows, "A4_imputed_range_diagnostics.csv")

within_sd <- sapply(c("pa_mean", "na_mean"), function(v) {
  x <- mi_input[[v]]
  dev <- x - ave(x, mi_input$id_num, FUN = function(z) mean(z, na.rm = TRUE))
  sd(dev, na.rm = TRUE)
})

prepare_imputed <- function(z, delta = 0) {
  z <- z[order(z$row_id), , drop = FALSE]
  stopifnot(nrow(z) == nrow(mi_input), all(as.integer(z$row_id) == mi_input$row_id))
  if (delta != 0) {
    z$pa_mean[missing_flags$pa_mean] <- z$pa_mean[missing_flags$pa_mean] - delta * within_sd[["pa_mean"]]
    z$na_mean[missing_flags$na_mean] <- z$na_mean[missing_flags$na_mean] + delta * within_sd[["na_mean"]]
  }
  z |>
    mutate(id = as.character(id_num)) |>
    group_by(id) |>
    mutate(
      hope_bp = mean(hope_mean), stress_bp = mean(stress), need_bp = mean(need_mean),
      hope_wp = hope_mean - hope_bp, stress_wp = stress - stress_bp, need_wp = need_mean - need_bp
    ) |>
    ungroup() |>
    mutate(day_c = day - 4)
}

pool_scenario <- function(delta) {
  bind_rows(lapply(names(outcome_labels), function(y) {
    fits <- lapply(completed, function(z) fit_primary(prepare_imputed(z, delta), y))
    pooled <- testEstimates(fits, extra.pars = FALSE)$estimates
    singular_fits <- sum(vapply(fits, lme4::isSingular, logical(1)))
    pooled <- as.data.frame(pooled)
    pooled$term <- rownames(pooled)
    pooled |>
      filter(term %in% focal_terms) |>
      transmute(
        scenario = if (delta == 0) "MI (MAR)" else paste0("MI + delta = ", delta, " within-person SD"),
        outcome = y, term,
        estimate = Estimate, std.error = Std.Error, df = df,
        conf.low = Estimate - qt(.975, df) * Std.Error,
        conf.high = Estimate + qt(.975, df) * Std.Error,
        p.value = `P(>|t|)`, RIV = RIV, FMI = FMI,
        m = length(completed), n_participants = n_distinct(mi_input$id_num),
        n_person_days = nrow(mi_input), singular_fits = singular_fits
      )
  }))
}

mi_table <- bind_rows(lapply(c(0, 0.25, 0.5), pool_scenario)) |>
  add_percent_change(reference) |>
  group_by(scenario) |>
  mutate(p_fdr = p.adjust(p.value, method = "BH")) |>
  ungroup() |>
  mutate(ci_excludes_zero = conf.low > 0 | conf.high < 0,
         direction_unchanged = sign(estimate) == sign(reference_estimate))
write_r2r3_table(mi_table, "A4_multiple_imputation_delta.csv")
write_r2r3_table(data.frame(outcome = names(within_sd), within_person_sd = unname(within_sd)),
                 "A4_delta_reference_sd.csv")
