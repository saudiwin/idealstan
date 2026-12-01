# Check that idealstan's latent-space model recovers the ideal points when the
# item positions are spread over the range of the persons and their prior is
# widened through discrim_reg_lb/discrim_reg_upb (the item positions use the
# discrimination prior). Compare with the default bounds of (-1, 1).
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_wide_bounds.R

suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(cmdstanr_warn_inits = FALSE)

set.seed(1)
I <- 100; J <- 60
theta <- rnorm(I, 0, 3); ls_int <- rnorm(I, 0, 3); B <- rnorm(J, 0, 3); a <- rnorm(J, 0, 3)
d <- expand.grid(person = 1:I, item = 1:J)
d$y <- rbinom(nrow(d), 1, plogis(ls_int[d$person] + B[d$item] - abs(theta[d$person] - a[d$item])))
dat <- id_make(d, outcome_disc = "y", person_id = "person", item_id = "item")
hi <- which.max(theta); lo <- which.min(theta)

for (bound in c(1, 9)) {
  fit <- suppressMessages(suppressWarnings(
    id_estimate(dat, model_type = 13, use_method = "mcmc", nchains = 2, ncores = 2, niters = 500,
                warmup = 500, seed = 1, fixtype = "prefix", restrict_ind_high = as.character(hi),
                restrict_ind_low = as.character(lo), fix_high = theta[hi], fix_low = theta[lo],
                discrim_reg_lb = -bound, discrim_reg_upb = bound)))
  s <- summary(fit)
  est <- s$`Posterior Median`[match(seq_len(I), as.integer(as.character(s$Person)))]
  cat(sprintf("item positions bounded to (-%g, %g): cor(estimated, true ideal points) = %.2f\n",
              bound, bound, cor(est, theta)))
}
