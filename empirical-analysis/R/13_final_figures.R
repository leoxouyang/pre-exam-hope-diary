source(file.path(rebuild_root, "R", "final_helpers.R"))

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds")) |>
  filter(eligible_primary_ge3)

daily <- long |>
  group_by(day) |>
  summarise(
    across(
      c(pa_mean, na_mean, need_mean, hope_mean, stress),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        se = ~ sd(.x, na.rm = TRUE) / sqrt(sum(!is.na(.x)))
      )
    ),
    .groups = "drop"
  ) |>
  pivot_longer(-day, names_to = c("variable", ".value"), names_pattern = "(.*)_(mean|se)$")

labels <- c(
  pa_mean = "Positive affect",
  na_mean = "Negative affect",
  need_mean = "Need satisfaction",
  hope_mean = "State hope",
  stress = "Academic stress"
)
daily$variable <- factor(daily$variable, levels = names(labels), labels = labels)

p1 <- ggplot(daily, aes(day, mean)) +
  geom_ribbon(
    aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se),
    fill = "#A9C6D8", alpha = .4
  ) +
  geom_line(color = "#1F4E79", linewidth = .8) +
  geom_point(color = "#1F4E79", size = 1.8) +
  facet_wrap(~ variable, scales = "free_y", ncol = 3) +
  scale_x_continuous(breaks = 1:7) +
  labs(x = "Diary day", y = "Mean (95% CI)") +
  theme_classic(base_size = 11)

ggsave(file.path(final_figure_dir, "daily_trends_primary_ge3.png"), p1,
       width = 8, height = 5.5, dpi = 600)
ggsave(file.path(final_figure_dir, "daily_trends_primary_ge3.pdf"), p1,
       width = 8, height = 5.5)

coeff <- read.csv(file.path(final_table_dir, "same_day_main_models.csv"), check.names = FALSE) |>
  filter(
    sample == "primary_ge3",
    model == "primary_uncorrelated_all_slopes",
    term %in% c("day_c", "hope_wp", "stress_wp", "need_wp")
  ) |>
  mutate(
    outcome = recode(outcome, pa_mean = "Positive affect", na_mean = "Negative affect"),
    term = recode(
      term,
      day_c = "Diary day",
      hope_wp = "Within-person hope",
      stress_wp = "Within-person stress",
      need_wp = "Within-person need satisfaction"
    )
  )

p2 <- ggplot(coeff, aes(estimate, term, xmin = conf.low, xmax = conf.high)) +
  geom_vline(xintercept = 0, color = "#808080", linewidth = .4) +
  geom_errorbar(orientation = "y", width = .18, color = "#1F4E79") +
  geom_point(color = "#1F4E79", size = 2) +
  facet_wrap(~ outcome, scales = "free_x") +
  labs(x = "Unstandardized coefficient (95% CI)", y = NULL) +
  theme_classic(base_size = 11)

ggsave(file.path(final_figure_dir, "primary_same_day_coefficients.png"), p2,
       width = 8, height = 4.8, dpi = 600)
ggsave(file.path(final_figure_dir, "primary_same_day_coefficients.pdf"), p2,
       width = 8, height = 4.8)

missing <- read.csv(file.path(final_table_dir, "missing_by_day.csv"), check.names = FALSE) |>
  filter(sample == "primary_ge3")
p3 <- ggplot(missing, aes(day, core_completion_rate)) +
  geom_line(color = "#1F4E79", linewidth = .8) +
  geom_point(color = "#1F4E79", size = 2) +
  scale_x_continuous(breaks = 1:7) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent_format(accuracy = 1)) +
  labs(x = "Diary day", y = "Complete-core rate") +
  theme_classic(base_size = 11)
ggsave(file.path(final_figure_dir, "core_completion_by_day.png"), p3,
       width = 6.5, height = 4.2, dpi = 600)
ggsave(file.path(final_figure_dir, "core_completion_by_day.pdf"), p3,
       width = 6.5, height = 4.2)
