analyze_synthetic_data <- function(data_path, output_dir) {
  required_packages <- c("lme4", "broom.mixed", "dplyr", "readr", "tibble", "ggplot2")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Install required packages before running: ", paste(missing_packages, collapse = ", "))
  }

  suppressPackageStartupMessages({
    library(dplyr)
    library(lme4)
    library(ggplot2)
  })

  dat <- readr::read_csv(data_path, show_col_types = FALSE)
  required_columns <- c(
    "synthetic_id", "day", "age", "sex", "observed", "hope", "stress",
    "need", "positive_affect", "negative_affect"
  )
  if (!identical(sort(names(dat)), sort(required_columns))) {
    stop("Synthetic data schema does not match docs/DATA_DICTIONARY.md")
  }

  complete <- dat |>
    filter(observed) |>
    group_by(synthetic_id) |>
    mutate(
      day_c = day - 4,
      across(c(hope, stress, need), list(wp = ~ .x - mean(.x), bp = ~ mean(.x)), .names = "{.col}_{.fn}")
    ) |>
    ungroup()

  fit_outcome <- function(outcome) {
    formula <- stats::as.formula(paste0(
      outcome,
      " ~ day_c + hope_wp + stress_wp + need_wp + hope_bp + stress_bp + need_bp + ",
      "(1 | synthetic_id)"
    ))
    lme4::lmer(
      formula,
      data = complete,
      REML = TRUE,
      na.action = na.omit,
      control = lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 200000))
    )
  }

  models <- list(
    positive_affect = fit_outcome("positive_affect"),
    negative_affect = fit_outcome("negative_affect")
  )

  coefficients <- dplyr::bind_rows(lapply(names(models), function(outcome) {
    broom.mixed::tidy(models[[outcome]], effects = "fixed", conf.int = TRUE) |>
      mutate(outcome = outcome, .before = 1)
  }))

  descriptives <- complete |>
    summarise(
      synthetic_participants = n_distinct(synthetic_id),
      observed_person_days = n(),
      across(
        c(hope, stress, need, positive_affect, negative_affect),
        list(mean = ~ mean(.x), sd = ~ stats::sd(.x)),
        .names = "{.col}_{.fn}"
      )
    )

  daily <- complete |>
    group_by(day) |>
    summarise(
      across(c(hope, stress, need, positive_affect, negative_affect), mean),
      observed_person_days = n(),
      .groups = "drop"
    )

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(coefficients, file.path(output_dir, "synthetic_model_coefficients.csv"))
  readr::write_csv(descriptives, file.path(output_dir, "synthetic_descriptives.csv"))
  readr::write_csv(daily, file.path(output_dir, "synthetic_daily_means.csv"))

  plot_data <- tidyr::pivot_longer(
    daily,
    cols = c(hope, stress, need, positive_affect, negative_affect),
    names_to = "variable",
    values_to = "mean"
  )
  p <- ggplot(plot_data, aes(day, mean, colour = variable)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~ variable, scales = "free_y") +
    scale_x_continuous(breaks = 1:7) +
    labs(
      title = "Synthetic diary data: daily means",
      subtitle = "Demonstration only; not empirical study results",
      x = "Synthetic diary day",
      y = "Mean"
    ) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "none")
  ggsave(file.path(output_dir, "synthetic_daily_means.png"), p, width = 8, height = 5, dpi = 160)

  writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
  invisible(list(data = complete, models = models))
}
