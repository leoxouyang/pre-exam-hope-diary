# 24_A3_need_measurement.R — Reviewer 2, comment 2; Reviewer 3 (Measures).
# (1) Tau-equivalent two-level model for the three need items (gives df > 0).
# (2) Discriminant validity of state hope vs. need satisfaction: two-level CFA with
#     two factors at both levels vs. one factor at the within level or at the between level.
# (3) HTMT on within-person-centered items and on person means.
# (4) Robustness: total-association models without need; single need items in place of
#     the composite (autonomy = swb9, relatedness = swb10, competence = swb11).
# Status: current (added 2026-11-20).

suppressPackageStartupMessages({
  library(lavaan)
  library(semTools)
})

d <- read_model_data("primary_ge3")
need_items <- c("swb9", "swb10", "swb11")
hope_items <- paste0("hope", 1:6)
all_items <- c(hope_items, need_items)

di <- d |>
  filter(if_all(all_of(all_items), ~ !is.na(.x))) |>
  select(id, all_of(all_items)) |>
  as.data.frame()

hope_w <- paste("HOPEw =~", paste(hope_items, collapse = " + "))
hope_b <- paste("HOPEb =~", paste(hope_items, collapse = " + "))
need_w <- paste("NEEDw =~", paste(need_items, collapse = " + "))
need_b <- paste("NEEDb =~", paste(need_items, collapse = " + "))
all_w <- paste("ALLw =~", paste(all_items, collapse = " + "))
all_b <- paste("ALLb =~", paste(all_items, collapse = " + "))

models <- list(
  need_tau_equivalent = paste(
    "level: 1", "NEEDw =~ lw*swb9 + lw*swb10 + lw*swb11",
    "level: 2", "NEEDb =~ lb*swb9 + lb*swb10 + lb*swb11", sep = "\n"
  ),
  two_factor_both_levels = paste("level: 1", hope_w, need_w, "level: 2", hope_b, need_b, sep = "\n"),
  one_factor_within = paste("level: 1", all_w, "level: 2", hope_b, need_b, sep = "\n"),
  one_factor_between = paste("level: 1", hope_w, need_w, "level: 2", all_b, sep = "\n")
)

fits <- lapply(names(models), function(nm) {
  message("A3: fitting ", nm)
  tryCatch(
    cfa(models[[nm]], data = di, cluster = "id", estimator = "MLR"),
    error = function(e) {
      message("  failed: ", conditionMessage(e))
      NULL
    }
  )
})
names(fits) <- names(models)

fit_table <- bind_rows(lapply(names(fits), function(nm) {
  f <- fits[[nm]]
  if (is.null(f)) return(data.frame(model = nm, converged = FALSE))
  wanted <- c(
    "chisq.scaled", "df.scaled", "pvalue.scaled", "cfi.robust", "tli.robust",
    "rmsea.robust", "srmr_within", "srmr_between", "aic", "bic"
  )
  all_fm <- fitMeasures(f)
  fm <- all_fm[intersect(wanted, names(all_fm))]
  cbind(data.frame(model = nm, converged = lavInspect(f, "converged"),
                   admissible = lavInspect(f, "post.check"),
                   n_obs = nobs(f),
                   n_clusters = tryCatch(lavInspect(f, "nclusters"), error = function(e) NA)),
        as.data.frame(t(unclass(fm))))
}))
write_r2r3_table(fit_table, "A3_cfa_fit.csv")
if (!all(fit_table$converged) || !all(fit_table$admissible)) {
  stop("At least one CFA failed to converge or returned an inadmissible solution.")
}

lrt_rows <- list()
if (!is.null(fits$two_factor_both_levels)) {
  for (alt in c("one_factor_within", "one_factor_between")) {
    if (is.null(fits[[alt]])) next
    lr <- lavTestLRT(fits$two_factor_both_levels, fits[[alt]])
    lrt_rows[[alt]] <- data.frame(
      comparison = paste("two_factor_both_levels vs", alt),
      chisq_diff_scaled = lr$`Chisq diff`[2],
      df_diff = lr$`Df diff`[2],
      p = lr$`Pr(>Chisq)`[2]
    )
  }
}
if (length(lrt_rows)) write_r2r3_table(bind_rows(lrt_rows), "A3_cfa_lrt.csv")

if (!is.null(fits$two_factor_both_levels)) {
  ss <- standardizedSolution(fits$two_factor_both_levels, level = .95)
  factor_cor <- ss |>
    filter(op == "~~", (lhs == "HOPEw" & rhs == "NEEDw") | (lhs == "HOPEb" & rhs == "NEEDb")) |>
    transmute(level = if_else(lhs == "HOPEw", "within", "between"),
              latent_correlation = est.std, se, ci_low = ci.lower, ci_high = ci.upper, p = pvalue)
  loadings <- ss |>
    filter(op == "=~") |>
    transmute(factor = lhs, item = rhs, std_loading = est.std, ci_low = ci.lower, ci_high = ci.upper)
  write_r2r3_table(factor_cor, "A3_latent_correlations.csv")
  write_r2r3_table(loadings, "A3_standardized_loadings.csv")
}

# HTMT (approximate, single-level) on within-centered items and on person means.
htmt_model <- paste(
  "HOPE =~", paste(hope_items, collapse = " + "), "\n",
  "NEED =~", paste(need_items, collapse = " + ")
)
within_items <- di |>
  group_by(id) |>
  mutate(across(all_of(all_items), ~ .x - mean(.x))) |>
  ungroup() |>
  select(all_of(all_items)) |>
  as.data.frame()
between_items <- di |>
  group_by(id) |>
  summarise(across(all_of(all_items), mean), .groups = "drop") |>
  select(all_of(all_items)) |>
  as.data.frame()
htmt_value <- function(x) {
  h <- tryCatch(semTools::htmt(htmt_model, data = x), error = function(e) NULL)
  if (is.null(h)) NA_real_ else unname(h["NEED", "HOPE"])
}
write_r2r3_table(
  data.frame(level = c("within (person-mean-centered items)", "between (person means)"),
             htmt = c(htmt_value(within_items), htmt_value(between_items)),
             n = c(nrow(within_items), nrow(between_items))),
  "A3_htmt.csv"
)

# Robustness (a): total associations of hope and stress without need.
reference <- primary_reference(d)
total_rows <- bind_rows(lapply(names(outcome_labels), function(y) {
  m <- fit_lmer(as.formula(paste0(
    y, " ~ day_c + hope_wp + stress_wp + hope_bp + stress_bp + (1 + hope_wp + stress_wp || id)"
  )), d)
  focal_rows(m, "primary_ge3", "A3", "without_need", y, terms = c("hope_wp", "stress_wp"))
})) |>
  add_percent_change(reference)
write_r2r3_table(total_rows, "A3_total_associations_without_need.csv")

# Robustness (b): each need item in place of the composite.
item_rows <- list()
for (it in need_items) {
  dd <- d |>
    group_by(id) |>
    mutate(
      item_bp = if_else(all(is.na(.data[[it]])), NA_real_, mean(.data[[it]], na.rm = TRUE)),
      item_wp = .data[[it]] - item_bp
    ) |>
    ungroup()
  for (y in names(outcome_labels)) {
    m <- fit_lmer(as.formula(paste0(
      y, " ~ day_c + hope_wp + stress_wp + item_wp + hope_bp + stress_bp + item_bp",
      " + (1 + hope_wp + stress_wp + item_wp || id)"
    )), dd)
    item_rows[[paste(it, y)]] <- focal_rows(
      m, "primary_ge3", "A3", paste0("single_item_", it), y,
      terms = c("hope_wp", "stress_wp", "item_wp")
    ) |>
      mutate(need_item = it, need_facet = c(swb9 = "autonomy", swb10 = "relatedness",
                                            swb11 = "competence")[[it]])
  }
}
write_r2r3_table(bind_rows(item_rows), "A3_single_need_item_models.csv")
