# Refit one locked affect model with 32,000 post-warmup draws.
suppressPackageStartupMessages(library(brms))
suppressPackageStartupMessages(library(posterior))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L || !args[3] %in% c("pa_mean", "na_mean")) {
  stop("Usage: Rscript r2r3_refit_affect.R FIT_RDS OUTPUT_DIRECTORY pa_mean|na_mean")
}
fit_path <- args[1]
out_dir <- args[2]
outcome <- args[3]
response <- gsub("_", "", outcome, fixed = TRUE)
need_slope <- paste0(response, "_need_wp")

old <- readRDS(fit_path)
stopifnot(inherits(old$fit, "stanfit"), nrow(old$data) == 1990L,
          length(unique(old$data$id)) == 311L,
          paste0("b_", need_slope) %in% brms::variables(old))
cat("Loaded locked fit for", outcome, "with 1,990 records from 311 adolescents.\n")
cat("Reusing compiled model. Four chains, 10,000 iterations each, 2,000 warmup each.\n")
cat("Seed 20261121; no repeated fits for interval selection.\n")

refit <- update(old, recompile = FALSE, cores = 2L, chains = 4L,
                iter = 10000L, warmup = 2000L, seed = 20261121L,
                control = list(adapt_delta = 0.95, max_treedepth = 12L),
                save_pars = brms::save_pars(group = FALSE),
                file = NULL, refresh = 500L)
stopifnot(identical(brms::standata(refit), brms::standata(old)),
          identical(refit$formula, old$formula),
          identical(refit$prior, old$prior))
d <- as_draws_array(refit, variable = "^(b_|sd_|cor_|sigma_)", regex = TRUE)
stopifnot(niterations(d) == 8000L, nchains(d) == 4L)
diag <- summarise_draws(d, "rhat", "ess_bulk", "ess_tail")
np <- nuts_params(refit)
dcount <- sum(np$Value[np$Parameter == "divergent__"])
tcount <- sum(np$Value[np$Parameter == "treedepth__"] >= 12)
energy <- subset(np, Parameter == "energy__")
bfmi <- tapply(energy$Value, energy$Chain, function(x) mean(diff(x)^2)/var(x))
out <- do.call(rbind, lapply(c("stress_wp", "hope_wp"), function(p) {
    cr <- intersect(c(
        paste0("cor_id__needmean_", p, "__", need_slope),
        paste0("cor_id__", need_slope, "__needmean_", p)
    ), variables(d))
    stopifnot(length(cr) == 1L)
    a <- d[, , paste0("b_needmean_", p)]
    b <- d[, , paste0("b_", need_slope)]
    ab <- a * b
    cov_ab <- d[, , paste0("sd_id__needmean_", p)] * d[, , paste0("sd_id__", need_slope)] * d[, , cr]
    indirect <- ab + cov_ab
    ci <- quantile(indirect, c(.025, .975))
    data.frame(predictor = p, median = median(indirect), low = unname(ci[1]),
               high = unname(ci[2]), prob_positive = mean(indirect > 0),
               mcse_low = unname(mcse_quantile(indirect, probs = .025)),
               mcse_high = unname(mcse_quantile(indirect, probs = .975)),
               rhat_indirect = rhat(indirect), ess_tail_indirect = ess_tail(indirect),
               n_draws = ndraws(d), max_rhat = max(diag$rhat, na.rm = TRUE),
               min_ess_bulk = min(diag$ess_bulk, na.rm = TRUE),
               min_ess_tail = min(diag$ess_tail, na.rm = TRUE),
               divergences = dcount, treedepth_hits = tcount, bfmi_min = min(bfmi))
}))
print(out, digits = 9)
write.csv(out, file.path(out_dir, "summary.csv"), row.names = FALSE)
