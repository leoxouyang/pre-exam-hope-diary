suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readxl)
  library(lme4)
  library(lmerTest)
  library(broom.mixed)
  library(performance)
  library(psych)
  library(ggplot2)
})

normalize_code <- function(x) {
  x <- stringr::str_to_upper(stringr::str_squish(as.character(x)))
  x[x == ""] <- NA_character_
  x
}

mode_or_na <- function(x) {
  x <- x[!is.na(x) & x != ""]
  if (!length(x)) return(NA_character_)
  counts <- sort(table(x), decreasing = TRUE)
  if (length(counts) > 1L && counts[1] == counts[2]) return(NA_character_)
  names(counts)[1]
}

complete_sum <- function(data, variables) {
  ok <- stats::complete.cases(data[, variables, drop = FALSE])
  out <- rep(NA_real_, nrow(data))
  out[ok] <- rowSums(data[ok, variables, drop = FALSE])
  out
}

write_table <- function(x, name) {
  utils::write.csv(x, file.path(table_dir, name), row.names = FALSE, na = "")
}

model_table <- function(model, model_name, sample_name) {
  model_n <- stats::nobs(model)
  model_singular <- lme4::isSingular(model, tol = 1e-4)
  model_convergence <- paste(model@optinfo$conv$lme4$messages %||% "", collapse = "; ")
  broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE) |>
    mutate(
      sample = sample_name,
      model = model_name,
      n_obs = model_n,
      singular = model_singular,
      convergence_message = model_convergence
    ) |>
    select(sample, model, term, estimate, std.error, conf.low, conf.high,
           statistic, df, p.value, n_obs, singular, convergence_message)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

safe_alpha <- function(x) {
  x <- as.data.frame(x)
  if (nrow(stats::na.omit(x)) < 20L || ncol(x) < 2L) return(NA_real_)
  suppressMessages(
    suppressWarnings(psych::alpha(x, warnings = FALSE, check.keys = FALSE)$total$raw_alpha)
  )
}

scale_reliability <- function(data, variables, scale_name) {
  daily <- map_dfr(sort(unique(data$day)), function(d) {
    part <- data[data$day == d, variables, drop = FALSE]
    tibble(level = "day", day = d, scale = scale_name,
           alpha = safe_alpha(part), n_complete = sum(complete.cases(part)))
  })

  between <- data |>
    group_by(id) |>
    summarise(across(all_of(variables), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
  between_values <- as.data.frame(between[variables])
  between_values[!is.finite(as.matrix(between_values))] <- NA_real_

  within <- data |>
    group_by(id) |>
    mutate(across(all_of(variables), ~ .x - mean(.x, na.rm = TRUE))) |>
    ungroup()
  within_values <- as.data.frame(within[variables])
  within_values[!is.finite(as.matrix(within_values))] <- NA_real_

  bind_rows(
    daily,
    tibble(level = "between_person_approx", day = NA_integer_, scale = scale_name,
           alpha = safe_alpha(between_values),
           n_complete = sum(complete.cases(between_values))),
    tibble(level = "within_person_centered_approx", day = NA_integer_, scale = scale_name,
           alpha = safe_alpha(within_values),
           n_complete = sum(complete.cases(within_values)))
  )
}

cluster_boot_indirect <- function(data, x, mediator, outcome, covariates,
                                  reps = 1000L, seed = 20260923L) {
  needed <- unique(c("id", x, mediator, outcome, covariates))
  d <- data[stats::complete.cases(data[, needed, drop = FALSE]), needed, drop = FALSE]
  ids <- unique(d$id)

  fit_once <- function(z) {
    form_a <- reformulate(c(x, covariates), response = mediator)
    form_b <- reformulate(c(x, mediator, covariates), response = outcome)
    a <- stats::coef(stats::lm(form_a, data = z))[x]
    b <- stats::coef(stats::lm(form_b, data = z))[mediator]
    c(a = unname(a), b = unname(b), indirect = unname(a * b))
  }

  observed <- fit_once(d)
  set.seed(seed)
  draws <- replicate(reps, {
    sampled <- sample(ids, length(ids), replace = TRUE)
    pieces <- map2(sampled, seq_along(sampled), function(old_id, new_id) {
      part <- d[d$id == old_id, , drop = FALSE]
      part$id <- new_id
      part
    })
    tryCatch(fit_once(bind_rows(pieces)), error = function(e) c(a = NA, b = NA, indirect = NA))
  })
  draws <- t(draws)
  ci <- stats::quantile(draws[, "indirect"], c(.025, .5, .975), na.rm = TRUE)
  tibble(
    predictor = x,
    mediator = mediator,
    outcome = outcome,
    a = observed["a"],
    b = observed["b"],
    indirect = observed["indirect"],
    ci_low = ci[1],
    ci_median = ci[2],
    ci_high = ci[3],
    clusters = length(ids),
    observations = nrow(d),
    bootstrap_reps = reps
  )
}
