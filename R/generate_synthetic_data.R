generate_synthetic_data <- function(path, n_people = 180L, seed = 20260930L) {
  set.seed(seed)
  stopifnot(n_people >= 80L)

  person <- data.frame(
    synthetic_id = sprintf("SYN%04d", seq_len(n_people)),
    age = sample(15:18, n_people, replace = TRUE, prob = c(0.10, 0.40, 0.40, 0.10)),
    sex = sample(c("female", "male"), n_people, replace = TRUE, prob = c(0.62, 0.38)),
    hope_between = rnorm(n_people, 0, 0.55),
    stress_between = rnorm(n_people, 0, 0.60),
    need_between = rnorm(n_people, 0, 0.50),
    affect_intercept = rnorm(n_people, 0, 0.45),
    positive_hope_slope = rnorm(n_people, 0, 0.12),
    positive_stress_slope = rnorm(n_people, 0, 0.10),
    positive_need_slope = rnorm(n_people, 0, 0.12),
    negative_hope_slope = rnorm(n_people, 0, 0.10),
    negative_stress_slope = rnorm(n_people, 0, 0.12),
    negative_need_slope = rnorm(n_people, 0, 0.10),
    stringsAsFactors = FALSE
  )

  dat <- merge(person, data.frame(day = 1:7), all = TRUE)
  dat <- dat[order(dat$synthetic_id, dat$day), ]
  n <- nrow(dat)
  day_centered <- dat$day - 4

  hope_wp <- rnorm(n, -0.07 * day_centered, 0.58)
  stress_wp <- rnorm(n, 0.10 * day_centered, 0.72)
  need_wp <- 0.24 * hope_wp - 0.17 * stress_wp + rnorm(n, -0.05 * day_centered, 0.50)

  clamp <- function(x, low, high) pmin(high, pmax(low, x))
  dat$hope <- clamp(5.1 + dat$hope_between + hope_wp, 1, 8)
  dat$stress <- clamp(5.0 + dat$stress_between + stress_wp, 1, 10)
  dat$need <- clamp(4.0 + dat$need_between + need_wp, 1, 6)
  dat$positive_affect <- clamp(
    3.8 + dat$affect_intercept +
      (0.22 + dat$positive_hope_slope) * hope_wp +
      (-0.20 + dat$positive_stress_slope) * stress_wp +
      (0.32 + dat$positive_need_slope) * need_wp -
      0.05 * day_centered + rnorm(n, 0, 0.48),
    1, 6
  )
  dat$negative_affect <- clamp(
    2.6 - 0.18 * dat$affect_intercept +
      (-0.22 + dat$negative_hope_slope) * hope_wp +
      (0.23 + dat$negative_stress_slope) * stress_wp +
      (-0.10 + dat$negative_need_slope) * need_wp +
      0.04 * day_centered + rnorm(n, 0, 0.48),
    1, 6
  )

  missing_probability <- plogis(-2.75 + 0.20 * day_centered)
  dat$observed <- rbinom(n, 1, 1 - missing_probability) == 1
  daily_variables <- c("hope", "stress", "need", "positive_affect", "negative_affect")
  dat[!dat$observed, daily_variables] <- NA_real_

  public <- dat[c(
    "synthetic_id", "day", "age", "sex", "observed", daily_variables
  )]
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(public, path, row.names = FALSE, na = "")
  invisible(public)
}
