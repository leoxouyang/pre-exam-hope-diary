# 26_A5_weekend_setting.R — Reviewer 2, comment 5.
# Days 4-5 (Sat 6 and Sun 7 July 2024) were completed at home without time stamps.
# (a) Linear trends estimated on school days only (Days 1-3, 6-7).
# (b) Linear trends adjusting for a home/weekend indicator.
# (c) Primary models adjusting for the home/weekend indicator.
# (d) Exploratory: home/weekend x within-person predictors (does same-day covariation
#     differ between home and classroom administration?).
# Status: current (added 2026-11-20). Descriptive/sensitivity; no causal attribution of
# time trends to examination proximity.

d <- read_model_data("primary_ge3")
write_r2r3_table(diary_calendar, "A5_diary_calendar.csv")

trend_vars <- c(pa_mean = "Positive affect", na_mean = "Negative affect",
                hope_mean = "Hope", stress = "Academic stress", need_mean = "Need satisfaction")

trend_rows <- list()
for (v in names(trend_vars)) {
  specs <- list(
    all_days = list(data = d, rhs = "day_c"),
    school_days_only = list(data = filter(d, !day %in% c(4L, 5L)), rhs = "day_c"),
    adjusted_for_home_day = list(data = d, rhs = "day_c + home_day")
  )
  for (s in names(specs)) {
    m <- fit_lmer(as.formula(paste0(v, " ~ ", specs[[s]]$rhs, " + (1 | id)")), specs[[s]]$data)
    trend_rows[[paste(v, s)]] <- model_coefficients(m, s, "A5", "time_trend", v) |>
      filter(term %in% c("day_c", "home_day")) |>
      mutate(variable = trend_vars[[v]])
  }
}
trend_table <- bind_rows(trend_rows) |>
  group_by(sample, term) |>
  mutate(p_fdr = p.adjust(p.value, method = "BH")) |>
  ungroup()
write_r2r3_table(trend_table, "A5_time_trends_weekend.csv")

reference <- primary_reference(d)
adjusted <- bind_rows(lapply(names(outcome_labels), function(y) {
  focal_rows(fit_primary(d, y, extra = "home_day"), "primary_ge3", "A5", "home_day_adjusted", y)
})) |>
  add_percent_change(reference)
write_r2r3_table(adjusted, "A5_primary_adjusted_home_day.csv")

interaction_rows <- bind_rows(lapply(names(outcome_labels), function(y) {
  m <- fit_primary(d, y, extra = c("home_day", "home_day:hope_wp", "home_day:stress_wp", "home_day:need_wp"))
  model_coefficients(m, "primary_ge3", "A5", "home_day_interaction", y) |>
    filter(str_detect(term, "home_day"))
})) |>
  group_by(is_interaction = str_detect(term, ":")) |>
  mutate(p_fdr = p.adjust(p.value, method = "BH")) |>
  ungroup()
write_r2r3_table(interaction_rows, "A5_home_day_interactions.csv")
