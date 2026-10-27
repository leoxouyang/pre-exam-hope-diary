#!/usr/bin/env Rscript

# Publication-ready figures generated from the frozen final analysis outputs.
# This script changes presentation only; it does not alter the data or models.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(lme4)
  library(lmerTest)
  library(ragg)
  library(svglite)
  library(jsonlite)
})

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
if (length(script_arg) != 1L) stop("Run this file with Rscript.")
script_path <- normalizePath(sub("^--file=", "", script_arg))
rebuild_root <- dirname(dirname(script_path))
final_root <- file.path(rebuild_root, "output", "final")
final_data_dir <- file.path(final_root, "data")
final_table_dir <- file.path(final_root, "tables")

figure_profile <- tolower(Sys.getenv("HOPE_DIARY_FIGURE_PROFILE", "publication"))
if (!figure_profile %in% c("publication", "apa7")) {
  stop("HOPE_DIARY_FIGURE_PROFILE must be 'publication' or 'apa7'.", call. = FALSE)
}
apa7_profile <- identical(figure_profile, "apa7")
text_scale <- if (apa7_profile) 1.80 else 1
scaled_pt <- function(value) value * text_scale

source(file.path(rebuild_root, "R", "final_helpers.R"))
nature_figure_root <- path.expand("~/.codex/skills/nature-figure")
alignment_helper <- file.path(nature_figure_root, "scripts", "panel_alignment.R")
if (file.exists(alignment_helper)) {
  source(alignment_helper)
} else {
  # Public copy: the optional panel-alignment QA helper used during figure
  # production is not distributed. Without it, the QA step is skipped; the
  # figure content and layout are unaffected.
  require_patchwork_panel_alignment <- function(...) invisible(NULL)
}

# Measure final patchwork panel containers from the rendered R grid viewports.
# This also supports top-level panels that contain ggplot facets.
write_patchwork_panel_layout <- function(
  plot, manifest_path, width_in, height_in,
  panel_ids = NULL, row_groups = NULL, column_groups = NULL,
  exemptions = list()
) {
  probe_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(probe_path, width = width_in, height = height_in, useDingbats = FALSE)
  device_open <- TRUE
  on.exit({
    if (device_open) grDevices::dev.off()
    unlink(probe_path)
  }, add = TRUE)

  print(plot)
  grid::grid.force()
  viewport_names <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)$name
  panel_viewports <- viewport_names[grepl("^panel;", viewport_names)]
  if (length(panel_viewports) < 2) {
    panel_viewports <- viewport_names[grepl("^panel-[0-9]+\\.", viewport_names)]
  }
  if (length(panel_viewports) < 2) {
    stop("At least two rendered patchwork panel viewports are required", call. = FALSE)
  }

  rectangles <- lapply(panel_viewports, function(viewport_name) {
    grid::seekViewport(viewport_name)
    lower_left <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
    upper_right <- grid::deviceLoc(grid::unit(1, "npc"), grid::unit(1, "npc"), valueOnly = TRUE)
    grid::upViewport(0)
    c(
      left = lower_left$x * 72,
      bottom = lower_left$y * 72,
      right = upper_right$x * 72,
      top = upper_right$y * 72
    )
  })
  rectangle_matrix <- do.call(rbind, rectangles)
  rectangle_matrix <- rectangle_matrix[
    order(-rectangle_matrix[, "top"], rectangle_matrix[, "left"]),
    ,
    drop = FALSE
  ]

  if (is.null(panel_ids)) panel_ids <- letters[seq_len(nrow(rectangle_matrix))]
  if (length(panel_ids) != nrow(rectangle_matrix)) {
    stop("panel_ids must match the rendered patchwork panels", call. = FALSE)
  }
  row_values <- round(rectangle_matrix[, "top"], 3)
  col_values <- round(rectangle_matrix[, "left"], 3)
  row_levels <- sort(unique(row_values), decreasing = TRUE)
  col_levels <- sort(unique(col_values))

  panels <- lapply(seq_len(nrow(rectangle_matrix)), function(index) {
    row_index <- match(row_values[index], row_levels) - 1L
    col_index <- match(col_values[index], col_levels) - 1L
    list(
      id = panel_ids[index],
      bbox_pt = unname(rectangle_matrix[index, ]),
      grid_id = "patchwork-grid-1",
      row_start = row_index,
      row_stop = row_index + 1L,
      col_start = col_index,
      col_stop = col_index + 1L
    )
  })

  manifest <- list(
    schema_version = 1L,
    backend = "r-patchwork",
    figure = list(width_pt = width_in * 72, height_pt = height_in * 72),
    panels = panels,
    exemptions = exemptions
  )
  if (!is.null(row_groups)) manifest$row_groups <- lapply(row_groups, as.character)
  if (!is.null(column_groups)) manifest$column_groups <- lapply(column_groups, as.character)
  dir.create(dirname(manifest_path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)

  grDevices::dev.off()
  device_open <- FALSE
  unlink(probe_path)
  invisible(manifest)
}

publication_root <- file.path(
  rebuild_root,
  "output",
  if (apa7_profile) "publication_assets_apa7_v4" else "publication_assets_v2"
)
main_figure_dir <- file.path(publication_root, "figures", "main")
supp_figure_dir <- file.path(publication_root, "figures", "supplement")
source_data_dir <- file.path(publication_root, "source_data")
qa_dir <- file.path(publication_root, "qa")
dir.create(main_figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(supp_figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(source_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(qa_dir, recursive = TRUE, showWarnings = FALSE)

blue <- "#0F4D92"
blue_light <- "#A9C5E8"
orange <- "#D46A1F"
orange_light <- "#F2C4A5"
charcoal <- "#272727"
mid_grey <- "#767676"
light_grey <- "#D8D8D8"

theme_publication <- function(base_size = 7) {
  base_size <- scaled_pt(base_size)
  theme_classic(base_size = base_size, base_family = "Helvetica") +
    theme(
      panel.grid = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      axis.line = element_line(color = "black", linewidth = 0.35),
      axis.ticks = element_line(color = "black", linewidth = 0.35),
      axis.title = element_text(color = "black", size = base_size),
      axis.text = element_text(color = "black", size = base_size - 1),
      strip.background = element_blank(),
      strip.text = element_text(face = "bold", color = "black", size = base_size - 0.2),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      legend.key = element_rect(fill = "white", color = NA),
      plot.margin = margin(5, 6, 5, 5)
    )
}

save_publication_figure <- function(
  plot, directory, stem, width_mm, height_mm,
  alignment = FALSE, panel_ids = NULL,
  row_groups = NULL, column_groups = NULL,
  exemptions = list()
) {
  width_in <- width_mm / 25.4
  height_in <- height_mm / 25.4
  base_path <- file.path(directory, stem)

  if (isTRUE(alignment)) {
    require_patchwork_panel_alignment(
      plot,
      manifest_path = file.path(qa_dir, paste0(stem, ".alignment-layout.json")),
      report_path = file.path(qa_dir, paste0(stem, ".alignment.json")),
      overlay_svg = file.path(qa_dir, paste0(stem, ".alignment.svg")),
      width_in = width_in,
      height_in = height_in,
      panel_ids = panel_ids,
      row_groups = row_groups,
      column_groups = column_groups,
      exemptions = exemptions,
      audit_script = file.path(nature_figure_root, "scripts", "audit_panel_alignment.py"),
      python = Sys.which("python3"),
      tolerance_pt = 1.5,
      gutter_tolerance_pt = 1.5,
      strict = TRUE
    )
  }

  svglite::svglite(paste0(base_path, ".svg"), width = width_in, height = height_in)
  print(plot)
  dev.off()

  if (identical(Sys.getenv("HOPE_DIARY_USE_QUARTZ_PDF"), "1")) {
    grDevices::quartz(
      file = paste0(base_path, ".pdf"), type = "pdf",
      width = width_in, height = height_in,
      family = "Helvetica", bg = "white"
    )
  } else if (identical(Sys.getenv("HOPE_DIARY_USE_CAIRO_PDF"), "1")) {
    grDevices::cairo_pdf(
      paste0(base_path, ".pdf"), width = width_in, height = height_in,
      family = "Helvetica"
    )
  } else {
    grDevices::pdf(
      paste0(base_path, ".pdf"), width = width_in, height = height_in,
      family = "Helvetica", useDingbats = FALSE
    )
  }
  print(plot)
  dev.off()

  ragg::agg_png(
    paste0(base_path, ".png"), width = width_in, height = height_in,
    units = "in", res = 300, background = "white"
  )
  print(plot)
  dev.off()

  ragg::agg_tiff(
    paste0(base_path, ".tiff"), width = width_in, height = height_in,
    units = "in", res = 600, compression = "lzw", background = "white"
  )
  print(plot)
  dev.off()
}

long <- readRDS(file.path(final_data_dir, "final_analysis_long.rds")) |>
  filter(eligible_primary_ge3)

variable_map <- c(
  pa_mean = "Positive affect",
  na_mean = "Negative affect",
  hope_mean = "Hope",
  stress = "Academic Stress",
  need_mean = "Need satisfaction"
)
variable_order <- unname(variable_map)

# Figure 2. Compact small multiples show the five raw-scale trajectories
# directly without overlapping variables or encoding time trends as color.
daily_long <- long |>
  select(day, all_of(names(variable_map))) |>
  pivot_longer(-day, names_to = "variable", values_to = "value")

daily_summary <- daily_long |>
  group_by(day, variable) |>
  summarise(
    n = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    se = sd(value, na.rm = TRUE) / sqrt(n),
    conf.low = mean - 1.96 * se,
    conf.high = mean + 1.96 * se,
    .groups = "drop"
  ) |>
  mutate(
    display_variable = recode(variable, !!!variable_map),
    display_variable = factor(display_variable, levels = variable_order)
  )

make_daily_panel <- function(variable_name, panel_index) {
  show_x <- panel_index == length(variable_order)
  panel_data <- filter(daily_summary, display_variable == variable_name)

  ggplot(panel_data, aes(day, mean)) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      fill = blue_light, alpha = 0.42, color = NA
    ) +
    geom_line(color = blue, linewidth = 0.62) +
    geom_point(shape = 21, size = 1.6, stroke = 0.45, fill = "white", color = blue) +
    scale_x_continuous(breaks = 1:7, limits = c(0.9, 7.1)) +
    scale_y_continuous(
      breaks = pretty_breaks(n = 3),
      expand = expansion(mult = c(0.12, 0.14))
    ) +
    labs(
      title = as.character(variable_name),
      x = if (show_x) "Diary day" else NULL,
      y = "Mean"
    ) +
    theme_publication(6.8) +
    theme(
      plot.title = element_text(face = "bold", size = 7, hjust = 0),
      legend.position = "none",
      axis.text.x = if (show_x) element_text() else element_blank(),
      axis.ticks.x = if (show_x) element_line(linewidth = 0.35) else element_blank(),
      axis.line.x = if (show_x) element_line(linewidth = 0.35) else element_blank(),
      plot.margin = margin(3, 5, 3, 5)
    )
}

daily_panels <- lapply(
  seq_along(variable_order),
  function(index) make_daily_panel(variable_order[index], index)
)

figure_2 <- wrap_plots(daily_panels, ncol = 1) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 8, family = "Helvetica"))

write.csv(
  daily_summary |>
    select(day, variable, display_variable, n, mean, se, conf.low, conf.high),
  file.path(source_data_dir, "Figure_2_source_data.csv"),
  row.names = FALSE
)

save_publication_figure(
  figure_2, main_figure_dir, "Figure_2_daily_trends_small_multiples",
  width_mm = 183, height_mm = 155,
  alignment = TRUE,
  panel_ids = letters[1:5],
  column_groups = list(letters[1:5])
)

# Figure 3. Standardized focal within-person coefficients and 95% CIs.
coefficient_data <- read.csv(
  file.path(final_table_dir, "standardized_within_effects.csv"),
  check.names = FALSE
) |>
  filter(sample == "primary_ge3") |>
  mutate(
    Outcome = recode(
      outcome,
      pa_mean = "Positive affect",
      na_mean = "Negative affect"
    ),
    Predictor = recode(
      term,
      hope_wp = "Hope",
      stress_wp = "Academic Stress",
      need_wp = "Need satisfaction"
    ),
    Predictor = factor(
      Predictor,
      levels = rev(c("Hope", "Academic Stress", "Need satisfaction"))
    )
  )

figure_3 <- ggplot(
  coefficient_data,
  aes(
    x = beta_within_standardized,
    y = Predictor,
    xmin = beta_conf_low,
    xmax = beta_conf_high,
    color = Outcome,
    shape = Outcome
  )
) +
  geom_vline(xintercept = 0, color = mid_grey, linewidth = 0.5, linetype = 2) +
  geom_errorbar(
    orientation = "y", width = 0.08, linewidth = 0.55,
    position = position_dodge(width = 0.38)
  ) +
  geom_point(size = 2.1, position = position_dodge(width = 0.38)) +
  scale_color_manual(values = c("Positive affect" = blue, "Negative affect" = orange)) +
  scale_shape_manual(values = c("Positive affect" = 16, "Negative affect" = 17)) +
  scale_x_continuous(
    breaks = seq(-0.3, 0.4, 0.1),
    labels = label_number(accuracy = 0.1),
    limits = c(-0.32, 0.42),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  labs(
    x = "Standardized within-person coefficient, beta (95% CI)",
    y = NULL,
    color = "Outcome",
    shape = "Outcome"
  ) +
  theme_publication(7.2) +
  theme(axis.text.y = element_text(face = "bold", margin = margin(r = 4)))

write.csv(
  coefficient_data |>
    select(Outcome, Predictor, beta_within_standardized, beta_conf_low, beta_conf_high),
  file.path(source_data_dir, "Figure_3_source_data.csv"),
  row.names = FALSE
)

save_publication_figure(
  figure_3, main_figure_dir, "Figure_3_primary_within_person_effects",
  width_mm = 183, height_mm = 100
)

# Figure S1. Daily completion in the primary sample.
completion <- read.csv(
  file.path(final_table_dir, "missing_by_day.csv"),
  check.names = FALSE
) |>
  filter(sample == "primary_ge3") |>
  mutate(
    rate_label = percent(core_completion_rate, accuracy = 0.1),
    label_x = case_when(
      day == 6 ~ 5.80,
      day == 7 ~ 7.18,
      TRUE ~ as.numeric(day)
    ),
    label_y = if_else(
      day >= 6,
      core_completion_rate - 0.032,
      pmin(core_completion_rate + 0.032, 0.992)
    )
  )

figure_s1 <- ggplot(completion, aes(day, core_completion_rate)) +
  geom_line(color = blue, linewidth = 0.75) +
  geom_point(shape = 21, size = 2.2, stroke = 0.6, fill = "white", color = blue) +
  geom_text(
    aes(x = label_x, y = label_y, label = rate_label), vjust = 0.5,
    family = "Helvetica", size = if (apa7_profile) 4.0 else 2.4, color = charcoal
  ) +
  scale_x_continuous(breaks = 1:7, limits = c(0.7, 7.52)) +
  scale_y_continuous(
    limits = c(0.75, 1.00),
    breaks = seq(0.75, 1.00, 0.05),
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(x = "Diary day", y = "Core-complete participant-days") +
  theme_publication(7)

write.csv(
  completion |>
    select(day, planned, observed, complete_core, missing_core, core_completion_rate),
  file.path(source_data_dir, "Figure_S1_source_data.csv"),
  row.names = FALSE
)

save_publication_figure(
  figure_s1, supp_figure_dir, "Figure_S1_daily_completion_rate",
  width_mm = if (apa7_profile) 140 else 89,
  height_mm = if (apa7_profile) 90 else 72
)

# Figure S2. Residual and random-effect diagnostics for the two primary models.
d <- prepare_final_model_data(long)
primary_formula_pa <- pa_mean ~ day_c + hope_wp + stress_wp + need_wp +
  hope_bp + stress_bp + need_bp +
  (1 + hope_wp + stress_wp + need_wp || id)
primary_formula_na <- update(primary_formula_pa, na_mean ~ .)

diagnostic_models <- list(
  `Positive affect` = fit_lmer(primary_formula_pa, d),
  `Negative affect` = fit_lmer(primary_formula_na, d)
)

residual_diagnostic_data <- bind_rows(lapply(names(diagnostic_models), function(outcome_name) {
  model <- diagnostic_models[[outcome_name]]
  standardized_residual <- residuals(model) / sigma(model)
  tibble(
    Outcome = outcome_name,
    fitted = fitted(model),
    residual = standardized_residual,
    theoretical_quantile = qnorm(ppoints(length(standardized_residual))),
    ordered_residual = sort(standardized_residual)
  )
}))

random_effect_data <- bind_rows(lapply(names(diagnostic_models), function(outcome_name) {
  random_effects <- as.data.frame(ranef(diagnostic_models[[outcome_name]])$id)
  bind_rows(lapply(names(random_effects), function(term_name) {
    values <- sort(random_effects[[term_name]])
    tibble(
      Outcome = recode(
        outcome_name,
        `Positive affect` = "PA",
        `Negative affect` = "NA"
      ),
      Term = recode(
        term_name,
        `(Intercept)` = "Random intercept",
        hope_wp = "Hope slope",
        stress_wp = "Stress slope",
        need_wp = "Need slope"
      ),
      theoretical_quantile = qnorm(ppoints(length(values))),
      random_effect = values
    )
  }))
}))

residual_smooth_data <- residual_diagnostic_data |>
  group_by(Outcome) |>
  group_modify(function(data, key) {
    grid <- tibble(fitted = seq(min(data$fitted), max(data$fitted), length.out = 120))
    fit <- stats::loess(residual ~ fitted, data = data)
    grid$smooth <- as.numeric(stats::predict(fit, newdata = grid))
    grid
  }) |>
  ungroup()

residual_zero_data <- residual_diagnostic_data |>
  group_by(Outcome) |>
  summarise(x = min(fitted), xend = max(fitted), .groups = "drop")

residual_qq_reference <- residual_diagnostic_data |>
  group_by(Outcome) |>
  summarise(
    x = min(theoretical_quantile),
    xend = max(theoretical_quantile),
    y = x,
    yend = xend,
    .groups = "drop"
  )

random_qq_reference <- random_effect_data |>
  group_by(Outcome, Term) |>
  group_modify(function(data, key) {
    x_values <- range(data$theoretical_quantile)
    fit <- stats::lm(random_effect ~ theoretical_quantile, data = data)
    tibble(
      x = x_values[1],
      xend = x_values[2],
      y = as.numeric(stats::predict(fit, newdata = data.frame(theoretical_quantile = x_values[1]))),
      yend = as.numeric(stats::predict(fit, newdata = data.frame(theoretical_quantile = x_values[2])))
    )
  }) |>
  ungroup()

diagnostic_residual_fitted <- ggplot(
  residual_diagnostic_data,
  aes(fitted, residual)
) +
  geom_point(alpha = 0.20, size = 0.65, color = charcoal) +
  geom_line(
    data = residual_smooth_data,
    aes(fitted, smooth),
    inherit.aes = FALSE,
    color = blue,
    linewidth = 0.55
  ) +
  geom_segment(
    data = residual_zero_data,
    aes(x = x, xend = xend, y = 0, yend = 0),
    inherit.aes = FALSE,
    linetype = 2,
    color = mid_grey,
    linewidth = 0.45
  ) +
  facet_wrap(~ Outcome, scales = "free_x") +
  labs(x = "Fitted value", y = "Standardized residual") +
  theme_publication(6.5) +
  theme(legend.position = "none", axis.ticks = element_blank())

diagnostic_residual_qq <- ggplot(
  residual_diagnostic_data,
  aes(theoretical_quantile, ordered_residual)
) +
  geom_point(alpha = 0.40, size = 0.65, color = charcoal) +
  geom_segment(
    data = residual_qq_reference,
    aes(x = x, xend = xend, y = y, yend = yend),
    inherit.aes = FALSE,
    linetype = 2,
    color = orange,
    linewidth = 0.6
  ) +
  facet_wrap(~ Outcome) +
  labs(x = "Theoretical normal quantile", y = "Ordered residual") +
  theme_publication(6.5) +
  theme(legend.position = "none", axis.ticks = element_blank())

diagnostic_random_qq <- ggplot(
  random_effect_data,
  aes(theoretical_quantile, random_effect)
) +
  geom_point(alpha = 0.52, size = 0.65, color = charcoal) +
  geom_segment(
    data = random_qq_reference,
    aes(x = x, xend = xend, y = y, yend = yend),
    inherit.aes = FALSE,
    linetype = 2,
    color = orange,
    linewidth = 0.6
  ) +
  facet_grid(Outcome ~ Term, scales = "free") +
  labs(x = "Theoretical normal quantile", y = "Estimated random effect") +
  theme_publication(6.2) +
  theme(
    legend.position = "none",
    axis.ticks = element_blank(),
    strip.text = element_text(size = scaled_pt(if (apa7_profile) 6.2 else 5.8)),
    axis.text = element_text(size = scaled_pt(if (apa7_profile) 6.2 else 5.5)),
    axis.title = element_text(size = scaled_pt(if (apa7_profile) 6.5 else 6.2))
  )

figure_s2 <- diagnostic_residual_fitted /
  diagnostic_residual_qq /
  diagnostic_random_qq +
  plot_layout(heights = c(1, 1, 1.7)) +
  plot_annotation(tag_levels = "a") &
  theme(
    plot.tag = element_text(face = "bold", size = scaled_pt(8), family = "Helvetica"),
    plot.tag.position = c(0.06, 0.92),
    plot.tag.location = "panel"
  )

save_publication_figure(
  figure_s2, supp_figure_dir, "Figure_S2_primary_model_diagnostics",
  width_mm = 183, height_mm = if (apa7_profile) 170 else 205,
  alignment = TRUE,
  panel_ids = c("a", "b", "c"),
  column_groups = list(c("a", "b", "c"))
)

# Figure S3. Exploratory three-way interaction using fixed-effect predictions.
prediction_grid <- read.csv(
  file.path(final_table_dir, "three_way_prediction_grid.csv"),
  check.names = FALSE
) |>
  mutate(
    `Academic Stress` = recode(
      stress_level,
      `low_-1SD` = "Low (-1 SD)",
      `high_+1SD` = "High (+1 SD)"
    ),
    `Need satisfaction` = recode(
      need_level,
      `low_-1SD` = "Low (-1 SD)",
      `high_+1SD` = "High (+1 SD)"
    ),
    `Academic Stress` = factor(
      `Academic Stress`, levels = c("Low (-1 SD)", "High (+1 SD)")
    ),
    `Need satisfaction` = factor(
      `Need satisfaction`, levels = c("Low (-1 SD)", "High (+1 SD)")
    )
  )

make_three_way_panel <- function(stress_value, show_y = TRUE) {
  stress_title <- if (stress_value == "Low (-1 SD)") {
    "Low Academic Stress (-1 SD)"
  } else {
    "High Academic Stress (+1 SD)"
  }
  ggplot(
    filter(prediction_grid, `Academic Stress` == stress_value),
    aes(
      x = hope_wp,
      y = predicted_na,
      group = `Need satisfaction`,
      color = `Need satisfaction`,
      linetype = `Need satisfaction`,
      fill = `Need satisfaction`
    )
  ) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      alpha = 0.16, color = NA, show.legend = FALSE
    ) +
    geom_line(linewidth = 0.75) +
    scale_color_manual(values = c("Low (-1 SD)" = orange, "High (+1 SD)" = blue)) +
    scale_fill_manual(values = c("Low (-1 SD)" = orange_light, "High (+1 SD)" = blue_light)) +
    scale_linetype_manual(values = c("Low (-1 SD)" = "solid", "High (+1 SD)" = "22")) +
    scale_x_continuous(breaks = c(-1, 0, 1)) +
    scale_y_continuous(limits = range(c(prediction_grid$conf.low, prediction_grid$conf.high))) +
    labs(
      title = stress_title,
      x = "Within-person Hope deviation (SD)",
      y = if (show_y) "Predicted negative affect" else NULL,
      color = "Need satisfaction",
      linetype = "Need satisfaction"
    ) +
    guides(fill = "none") +
    theme_publication(7) +
    theme(
      plot.title = element_text(face = "bold", size = scaled_pt(7.2), hjust = 0),
      legend.position = "bottom"
    )
}

three_way_low <- make_three_way_panel("Low (-1 SD)", show_y = TRUE)
three_way_high <- make_three_way_panel("High (+1 SD)", show_y = FALSE)

figure_s3 <- three_way_low + three_way_high +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a") &
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold", size = scaled_pt(8), family = "Helvetica")
  )

write.csv(
  prediction_grid |>
    select(hope_wp, `Academic Stress`, `Need satisfaction`, predicted_na, conf.low, conf.high),
  file.path(source_data_dir, "Figure_S3_source_data.csv"),
  row.names = FALSE
)

save_publication_figure(
  figure_s3, supp_figure_dir, "Figure_S3_three_way_predictions",
  width_mm = 183, height_mm = if (apa7_profile) 110 else 100,
  alignment = TRUE,
  panel_ids = c("a", "b"),
  row_groups = list(c("a", "b"))
)

captions <- c(
  "# Figure captions",
  "",
  "**Figure 1**  ",
  "*Analytical framework for the primary and exploratory diary analyses.*  ",
  "Note. Panel A summarizes same-day within-person associations among Hope, Academic Stress, Psychological Need Satisfaction, Positive Affect, and Negative Affect. Indirect associations were estimated from person-mean-centered OLS paths with 5,000 participant-cluster bootstrap draws and percentile 95% confidence intervals; they are not multilevel or causal mediation effects. Panel B shows the unregistered exploratory cross-level Hope by Gender analysis. Panel C shows unregistered exploratory prior-day association models, estimated separately for Positive Affect and Negative Affect; dashed arrows represent adjustment for the corresponding prior-day outcome. Models also included diary day and participant means, which are omitted for clarity. All arrows denote statistical model paths, not causal effects.",
  "",
  "**Figure 2**  ",
  "*Daily trajectories of the five core study variables.*  ",
  "Note. Points are daily means and shaded bands are descriptive 95% confidence intervals based on available participant-day scores in the primary sample (N = 311 participants). Each panel retains the variable's original response scale; vertical ranges therefore differ across panels.",
  "",
  "**Figure 3**  ",
  "*Primary within-person associations with positive and negative affect.*  ",
  "Note. Points are standardized within-person coefficients and whiskers are 95% confidence intervals (1,990 participant-days nested in 311 participants). Models adjust for linear diary day, all three person-mean-centered predictors, their participant means, and mutually uncorrelated random slopes.",
  "",
  "**Figure S1**  ",
  "*Daily core-variable completion rate in the primary sample.*  ",
  "Note. Core-complete participant-days contain valid Positive Affect, Negative Affect, Hope, Academic Stress, and Need Satisfaction scores among the 311 participants in the primary sample. The y-axis begins at 75% to display day-to-day variation clearly.",
  "",
  "**Figure S2**  ",
  "*Diagnostics for the primary positive- and negative-affect mixed models.*  ",
  "Note. Panel a shows standardized level-1 residuals against fitted values with loess smooths. Panel b shows level-1 residual Q-Q plots. Panel c shows Q-Q plots for random intercepts and mutually uncorrelated random slopes. Both primary models use 1,990 participant-days nested in 311 participants.",
  "",
  "**Figure S3**  ",
  "*Exploratory Hope by Academic Stress by Need Satisfaction interaction predicting negative affect.*  ",
  "Note. Lines are population-level fixed-effect predictions. Panel a fixes Academic Stress at -1 SD and panel b fixes Academic Stress at +1 SD; Need Satisfaction is shown at -1 SD and +1 SD by color and line type. Shaded bands are 95% confidence intervals. Diary day is fixed at Day 4 and participant-mean predictors are fixed at their sample means. The analysis was not preregistered and requires independent replication."
)
writeLines(captions, file.path(publication_root, "FIGURE_CAPTIONS.md"))

asset_index <- c(
  "# Publication asset index",
  "",
  "## Main manuscript",
  "",
  "- Tables 1–4 and Figures 1–3: `../docx/Main_Manuscript_Tables_and_Figures.docx`",
  "- Figure 1: `figures/main/Figure_1_analytical_framework.*`",
  "- Figure 2: `figures/main/Figure_2_daily_trends_small_multiples.*`",
  "- Figure 3: `figures/main/Figure_3_primary_within_person_effects.*`",
  "",
  "## Supplementary materials",
  "",
  if (apa7_profile) {
    paste(
      "- Complete APA 7 supplement with methods, administered-item appendix,",
      "Tables S1–S13, Table S3b, Table S6b, and Figures S1–S3:",
      "`../docx/Supplementary_Tables_and_Figures_complete_APA7_v4.docx`\n",
      "- Table-and-figure-only APA 7 derivative:",
      "`../docx/Supplementary_Tables_and_Figures_APA7_v4.docx`"
    )
  } else {
    "- Tables S1–S13, Table S3b, Table S6b, and Figures S1–S3: `../docx/Supplementary_Tables_and_Figures.docx`"
  },
  "- Figure S1: `figures/supplement/Figure_S1_daily_completion_rate.*`",
  "- Figure S2: `figures/supplement/Figure_S2_primary_model_diagnostics.*`",
  "- Figure S3: `figures/supplement/Figure_S3_three_way_predictions.*`",
  "",
  "## Reproducibility and QA",
  "",
  "- Figure captions: `FIGURE_CAPTIONS.md`",
  "- Figure-level source data: `source_data/`",
  "- QA summary: `qa/QA_REPORT.md`",
  "- Alignment and rendered-output audits: `qa/`",
  "- Reproduction scripts: `../../R/19_publication_figures.R` and `../../R/20_analytical_framework_figure.R`",
  "",
  "Each figure is provided as editable SVG, vector PDF, 300-dpi PNG, and 600-dpi LZW-compressed TIFF."
)
writeLines(asset_index, file.path(publication_root, "ASSET_INDEX.md"))

figure_contract <- c(
  "# Figure contract",
  "",
  "| Figure | Core conclusion | Evidence role | Archetype | Final size |",
  "|---|---|---|---|---|",
  "| Figure 1 | The analysis distinguishes the primary same-day within-person framework from secondary indirect associations and exploratory moderation and prior-day models. | Analytical overview | Schematic-led composite | 183 x 124 mm |",
  "| Figure 2 | The five core daily variables show distinct raw-scale trajectories across the seven-day period, with pronounced changes late in the week. | Temporal landscape | Quantitative grid | 183 x 155 mm |",
  "| Figure 3 | Hope, Academic Stress, and Need Satisfaction show distinct within-person associations with positive and negative affect. | Primary quantitative evidence | Quantitative grid | 183 x 100 mm |",
  "| Figure S1 | Core-variable completeness declines most clearly on Days 6 and 7. | Data-quality boundary | Quantitative grid | 89 x 72 mm |",
  sprintf(
    "| Figure S2 | Primary-model assumptions can be evaluated from level-1 residual and random-effect distributions. | Model validation | Quantitative grid | %s |",
    if (apa7_profile) "183 x 170 mm" else "183 x 205 mm"
  ),
  "| Figure S3 | The exploratory Hope association with negative affect varies across Academic Stress and Need Satisfaction reference values. | Exploratory conditional pattern | Quantitative grid | 183 x 100 mm |",
  "",
  "Backend: R only. Main figures contain primary evidence; diagnostics and exploratory results remain supplementary. No participant identifiers are written to the figure source-data files."
)
writeLines(figure_contract, file.path(qa_dir, "FIGURE_CONTRACT.md"))

message("Publication figures written to: ", file.path(publication_root, "figures"))
