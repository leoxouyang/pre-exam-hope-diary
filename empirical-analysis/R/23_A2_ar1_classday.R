# 23_A2_ar1_classday.R — Reviewer 2, comment 4.
# (a) AR(1) level-1 residual structure (nlme::lme, corAR1 on the integer diary day so that
#     missing days keep their spacing); (b) classroom-by-day fixed effects (42 cells),
#     which absorb day-specific experiences shared within a class; (c) both together.
# Status: current (added 2026-11-20). Sensitivity analyses for the six focal coefficients.

suppressPackageStartupMessages(library(nlme))

d <- read_model_data("primary_ge3")
reference <- primary_reference(d)

lme_random_specs <- list(
  all_slopes = list(id = pdDiag(~ hope_wp + stress_wp + need_wp)),
  hope_slope = list(id = pdDiag(~ hope_wp)),
  intercept_only = list(id = pdSymm(~ 1))
)

fit_lme_cascade <- function(fixed_formula, data, ar1 = TRUE) {
  vars <- unique(c("id", "day", all.vars(fixed_formula), focal_terms))
  dd <- data[stats::complete.cases(data[, intersect(vars, names(data))]), , drop = FALSE]
  dd$id <- factor(dd$id)
  dd <- dd[order(dd$id, dd$day), , drop = FALSE]
  for (spec in names(lme_random_specs)) {
    m <- tryCatch(
      lme(
        fixed = fixed_formula, data = dd,
        random = lme_random_specs[[spec]],
        correlation = if (ar1) corAR1(form = ~ day | id) else NULL,
        method = "REML",
        control = lmeControl(opt = "nlminb", maxIter = 500, msMaxIter = 500,
                             returnObject = FALSE)
      ),
      error = function(e) {
        message("  lme failed (", spec, "): ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(m)) return(list(model = m, random_spec = spec, data = dd))
  }
  stop("All lme random-effect specifications failed.")
}

lme_focal_rows <- function(fit, spec_name, outcome) {
  m <- fit$model
  tt <- as.data.frame(summary(m)$tTable)
  tt$term <- rownames(tt)
  phi <- if (!is.null(m$modelStruct$corStruct)) {
    as.numeric(coef(m$modelStruct$corStruct, unconstrained = FALSE))
  } else {
    NA_real_
  }
  tt |>
    filter(term %in% focal_terms) |>
    transmute(
      specification = spec_name,
      outcome = outcome,
      term,
      estimate = Value,
      std.error = Std.Error,
      df = DF,
      conf.low = Value - qt(.975, DF) * Std.Error,
      conf.high = Value + qt(.975, DF) * Std.Error,
      p.value = `p-value`,
      ar1_phi = phi,
      random_structure = fit$random_spec,
      n_obs = nrow(fit$data),
      n_participants = n_distinct(fit$data$id),
      AIC = AIC(m)
    )
}

rows <- list()
ar_tests <- list()
for (y in names(outcome_labels)) {
  message("A2: ", y)
  f_day <- as.formula(primary_fixed(y))
  f_classday <- as.formula(paste0(
    y, " ~ factor(class_day) + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp"
  ))

  # (a) AR(1), with the matching no-AR model for a likelihood-ratio comparison.
  ar_fit <- fit_lme_cascade(f_day, d, ar1 = TRUE)
  rows[[paste(y, "ar1")]] <- lme_focal_rows(ar_fit, "AR(1) residuals", y)
  noar_fit <- tryCatch(
    lme(fixed = f_day, data = ar_fit$data,
        random = lme_random_specs[[ar_fit$random_spec]],
        method = "REML",
        control = lmeControl(opt = "nlminb", maxIter = 500, msMaxIter = 500)),
    error = function(e) NULL
  )
  if (!is.null(noar_fit)) {
    lr <- anova(noar_fit, ar_fit$model)
    ar_tests[[y]] <- data.frame(
      outcome = y,
      random_structure = ar_fit$random_spec,
      phi = as.numeric(coef(ar_fit$model$modelStruct$corStruct, unconstrained = FALSE)),
      AIC_no_ar = lr$AIC[1], AIC_ar1 = lr$AIC[2],
      BIC_no_ar = lr$BIC[1], BIC_ar1 = lr$BIC[2],
      LR = lr$L.Ratio[2], p = lr$`p-value`[2]
    )
  }

  # (b) Classroom-by-day fixed effects (day_c is absorbed by the 42 class x day cells).
  m_cd <- fit_lmer(as.formula(paste(deparse(f_classday, width.cutoff = 500L), "+", primary_random)), d)
  rows[[paste(y, "classday")]] <- focal_rows(m_cd, "primary_ge3", "A2", "class_day_fe", y) |>
    transmute(
      specification = "Classroom-by-day fixed effects",
      outcome, term, estimate, std.error, df, conf.low, conf.high, p.value,
      ar1_phi = NA_real_, random_structure = "all_slopes (lme4)",
      n_obs, n_participants, AIC = AIC(m_cd), singular
    )

  # (c) Both.
  both_fit <- fit_lme_cascade(f_classday, d, ar1 = TRUE)
  rows[[paste(y, "both")]] <- lme_focal_rows(both_fit, "AR(1) + classroom-by-day fixed effects", y)
}

a2 <- bind_rows(rows) |>
  add_percent_change(reference) |>
  group_by(specification) |>
  mutate(p_fdr = p.adjust(p.value, method = "BH")) |>
  ungroup() |>
  mutate(
    direction_unchanged = sign(estimate) == sign(reference_estimate),
    ci_excludes_zero = conf.low > 0 | conf.high < 0
  )

write_r2r3_table(a2, "A2_ar1_classday_focal.csv")
if (length(ar_tests)) write_r2r3_table(bind_rows(ar_tests), "A2_ar1_vs_noar.csv")
write_r2r3_table(
  data.frame(
    class_day_cells = nlevels(droplevels(d$class_day)),
    classes = n_distinct(d$class_id),
    days = n_distinct(d$day)
  ),
  "A2_classday_cells.csv"
)
