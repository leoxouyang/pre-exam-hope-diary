# 28_A7_equivalence_gender.R — supports Reviewer 2, comments 1 and 7.
# (1) Equivalence (TOST) test for the exploratory Hope x Academic Stress interaction, using
#     the submitted specification (random intercept + random Hope slope). The smallest effect
#     size of interest is a within-person standardized interaction of |beta| = 0.05
#     (R2R3_SESOI_BETA), i.e. about one fifth of the standardized stress slope
#     (|beta| ~ .22-.23) per 1 SD change in hope. Set before inspecting the TOST result.
# (2) Hope x Gender (exploratory; female = 1), re-estimated with the submitted specification
#     in all three samples, with model-implied hope slopes for girls and boys.
# Status: current (added 2026-11-20). Exploratory.

sesoi <- as.numeric(Sys.getenv("R2R3_SESOI_BETA", unset = "0.05"))

within_sd <- function(mf, v) {
  x <- mf[[v]] - ave(mf[[v]], mf$id, FUN = mean)
  sd(x)
}

d <- read_model_data("primary_ge3")
tost_rows <- bind_rows(lapply(names(outcome_labels), function(y) {
  m <- fit_lmer(as.formula(paste0(
    y, " ~ day_c + hope_wp * stress_wp + need_wp + hope_bp + stress_bp + need_bp + (1 + hope_wp | id)"
  )), d)
  co <- coef(summary(m))["hope_wp:stress_wp", ]
  mf <- m@frame
  sd_h <- sd(mf$hope_wp)
  sd_s <- sd(mf$stress_wp)
  sd_y <- within_sd(mf, y)
  b <- co[["Estimate"]]
  se <- co[["Std. Error"]]
  df <- co[["df"]]
  delta_raw <- sesoi * sd_y / (sd_h * sd_s)
  p_lower <- pt((b + delta_raw) / se, df, lower.tail = FALSE)
  p_upper <- pt((b - delta_raw) / se, df, lower.tail = TRUE)
  data.frame(
    outcome = y,
    B = b, SE = se, df = df,
    ci90_low = b - qt(.95, df) * se, ci90_high = b + qt(.95, df) * se,
    ci95_low = b - qt(.975, df) * se, ci95_high = b + qt(.975, df) * se,
    beta_within = b * sd_h * sd_s / sd_y,
    beta_ci90_low = (b - qt(.95, df) * se) * sd_h * sd_s / sd_y,
    beta_ci90_high = (b + qt(.95, df) * se) * sd_h * sd_s / sd_y,
    sesoi_beta = sesoi,
    sesoi_raw = delta_raw,
    p_tost = max(p_lower, p_upper),
    equivalent_at_alpha_05 = max(p_lower, p_upper) < .05,
    n_obs = nobs(m), n_participants = n_distinct(mf$id)
  )
}))
write_r2r3_table(tost_rows, "A7_hope_stress_equivalence.csv")

gender_rows <- list()
for (s in c("primary_ge3", "locked_all", "sensitivity_complete7")) {
  ds <- read_model_data(s)
  rows <- bind_rows(lapply(names(outcome_labels), function(y) {
    m <- fit_lmer(as.formula(paste0(
      y, " ~ day_c + hope_wp * sex_binary + stress_wp + need_wp + hope_bp + stress_bp + need_bp",
      " + (1 + hope_wp | id)"
    )), ds)
    fe <- fixef(m)
    v <- as.matrix(vcov(m))
    co <- coef(summary(m))
    slope_girls <- fe[["hope_wp"]] + fe[["hope_wp:sex_binary"]]
    se_girls <- sqrt(v["hope_wp", "hope_wp"] + v["hope_wp:sex_binary", "hope_wp:sex_binary"] +
                       2 * v["hope_wp", "hope_wp:sex_binary"])
    data.frame(
      sample = s, outcome = y,
      interaction_B = co["hope_wp:sex_binary", "Estimate"],
      interaction_SE = co["hope_wp:sex_binary", "Std. Error"],
      interaction_df = co["hope_wp:sex_binary", "df"],
      interaction_p = co["hope_wp:sex_binary", "Pr(>|t|)"],
      hope_slope_boys = fe[["hope_wp"]],
      hope_slope_boys_se = sqrt(v["hope_wp", "hope_wp"]),
      hope_slope_girls = slope_girls,
      hope_slope_girls_se = se_girls,
      n_obs = nobs(m),
      n_participants = n_distinct(m@frame$id),
      n_boys = n_distinct(m@frame$id[m@frame$sex_binary == 0]),
      n_girls = n_distinct(m@frame$id[m@frame$sex_binary == 1])
    )
  }))
  gender_rows[[s]] <- rows |>
    mutate(
      interaction_ci_low = interaction_B - qt(.975, interaction_df) * interaction_SE,
      interaction_ci_high = interaction_B + qt(.975, interaction_df) * interaction_SE,
      interaction_p_fdr = p.adjust(interaction_p, method = "BH")
    )
}
write_r2r3_table(bind_rows(gender_rows), "A7_gender_exploratory.csv")
