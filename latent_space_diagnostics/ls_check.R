# Diagnose the recovery of ideal points in idealstan's latent-space model.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_check.R
#
# The likelihood is logit Pr(y_ij = 1) = ls_int_i + B_j - |theta_i - a_j|. For a
# person outside the range of the item positions, |theta_i - a_j| = s_i (theta_i - a_j)
# with the same sign s_i for every item, so the linear predictor is
#
#   (ls_int_i - |theta_i|) + B_j + s_i a_j.
#
# The person intercept absorbs |theta_i|: only ls_int_i - |theta_i| and the side s_i
# are identified. theta_i itself is only identified for persons inside the range of
# the item positions, where the distance has its kink. idealstan's simulator (and
# its prior on the item positions) puts the items on (-1, 1) while the persons have
# SD 3, so about three quarters of the persons fall outside that range.
#
# The experiments below fit the standalone model in ls_model.stan to data from
# idealstan's simulator and to data whose items are as spread out as the persons,
# with and without the person intercepts and with a narrow or wide prior on the
# item positions, and compare the results with idealstan's own model 13.

suppressMessages({
  library(cmdstanr)
  library(posterior)
  pkgload::load_all(".", quiet = TRUE)
})
options(cmdstanr_warn_inits = FALSE)

mod <- cmdstan_model("latent_space_diagnostics/ls_model.stan", quiet = TRUE)

# simulate from the latent-space model; item positions as in id_sim_gen
# (generalized beta(2, 2) on (-1, 1)) unless item_sd is given. With space_bound,
# persons and items both come from a generalized beta(2, 2) on (-space_bound, space_bound).
sim_ls <- function(I = 100, J = 60, item_sd = NULL, person_int = TRUE, space_bound = NULL, gamma = 1,
                   int_sd = 3, seed = 1) {
  set.seed(seed)
  theta <- if (is.null(space_bound)) rnorm(I, 0, 3) else space_bound * (2 * rbeta(I, 2, 2) - 1)
  ls_int <- if (person_int) rnorm(I, 0, int_sd) else rep(0, I)
  B <- rnorm(J, 0, int_sd)
  a <- if (!is.null(space_bound)) space_bound * (2 * rbeta(J, 2, 2) - 1) else
    if (is.null(item_sd)) 2 * rbeta(J, 2, 2) - 1 else rnorm(J, 0, item_sd)
  d <- expand.grid(person = 1:I, item = 1:J)
  d$y <- rbinom(nrow(d), 1, plogis(ls_int[d$person] + B[d$item] - gamma * abs(theta[d$person] - a[d$item])))
  list(d = d, theta = theta, ls_int = ls_int, a = a, I = I, J = J)
}

# fit the standalone model, pinning the persons with the most extreme true ideal
# points at their true values
fit_ls <- function(sim, person_int = 1, wide_items = 0, item_bound = 1, genbeta_persons = 0,
                   free_gamma = 0, init = NULL, chains = 2) {
  hi <- which.max(sim$theta)
  lo <- which.min(sim$theta)
  # with the ideal points bounded to (-item_bound, item_bound), or a free gamma
  # (so that the pins set the scale), pin inside the items' range
  inside <- genbeta_persons || free_gamma
  fix <- if (inside) c(0.9, -0.9) * item_bound else sim$theta[c(hi, lo)]
  pin_sd <- if (inside) 0.05 * item_bound else 0.1
  fit <- mod$sample(data = list(N = nrow(sim$d), I = sim$I, J = sim$J, person = sim$d$person,
                                item = sim$d$item, y = sim$d$y, person_int = person_int,
                                wide_items = wide_items, item_bound = item_bound,
                                genbeta_persons = genbeta_persons, free_gamma = free_gamma,
                                legis_sd = 3, diff_sd = 3,
                                pin_high = hi, pin_low = lo, fix_high = fix[1],
                                fix_low = fix[2], pin_sd = pin_sd),
                    chains = chains, parallel_chains = chains, iter_warmup = 500, iter_sampling = 500,
                    init = init, refresh = 0, show_messages = FALSE, seed = 1)
  med <- function(v) apply(as_draws_matrix(fit$draws(v)), 2, median)
  list(theta = med("theta"), ls_int = if (person_int) med("ls_int") else NULL,
       rhat = max(summarise_draws(fit$draws(c("theta", "a")), "rhat")$rhat, na.rm = TRUE),
       gamma = if (free_gamma) median(as_draws_matrix(fit$draws("gamma"))) else 1,
       fit = fit)
}

# recovery of the ideal points, overall and for persons inside the range of the
# item positions, and of the combination ls_int - |theta| that the data identify
recovery <- function(sim, est) {
  inside <- sim$theta > min(sim$a) & sim$theta < max(sim$a)
  out <- c(`cor(theta)` = cor(est$theta, sim$theta),
           `cor(theta), inside items` = if (sum(inside) > 2) cor(est$theta[inside], sim$theta[inside]) else NA,
           `share inside items` = mean(inside),
           `same sign` = mean(sign(est$theta) == sign(sim$theta)),
           `cor(ls_int - |theta|)` = if (!is.null(est$ls_int))
             cor(est$ls_int - abs(est$theta), sim$ls_int - abs(sim$theta)) else NA,
           `max Rhat` = est$rhat)
  round(out, 2)
}

experiments <- list(
  list(data = "idealstan simulator: items on (-1, 1)", sim = list(),
       models = list(`idealstan model (narrow item prior, intercepts)` = c(1, 0),
                     `wide item prior` = c(1, 1))),
  list(data = "items as spread out as persons (SD 3)", sim = list(item_sd = 3),
       models = list(`idealstan model (narrow item prior, intercepts)` = c(1, 0),
                     `wide item prior` = c(1, 1))),
  list(data = "items on (-1, 1), no person intercepts", sim = list(person_int = FALSE),
       models = list(`with person intercepts` = c(1, 0),
                     `without person intercepts` = c(0, 0)))
)

results <- list()
for (ex in experiments) {
  sim <- do.call(sim_ls, ex$sim)
  for (m in names(ex$models)) {
    est <- fit_ls(sim, person_int = ex$models[[m]][1], wide_items = ex$models[[m]][2])
    results[[length(results) + 1]] <- data.frame(data = ex$data, model = m, t(recovery(sim, est)),
                                                 check.names = FALSE)
  }
}

# idealstan's own model 13 on the first data set, to check the standalone model
# reproduces it
sim <- sim_ls()
dat <- id_make(sim$d, outcome_disc = "y", person_id = "person", item_id = "item")
hi <- which.max(sim$theta)
lo <- which.min(sim$theta)
fit13 <- suppressMessages(suppressWarnings(
  id_estimate(dat, model_type = 13, use_method = "mcmc", nchains = 2, ncores = 2, niters = 500,
              warmup = 500, seed = 1, fixtype = "prefix", restrict_ind_high = as.character(hi),
              restrict_ind_low = as.character(lo), fix_high = sim$theta[hi], fix_low = sim$theta[lo])))
s <- summary(fit13)
theta13 <- s$`Posterior Median`[match(seq_len(sim$I), as.integer(as.character(s$Person)))]
results[[length(results) + 1]] <- data.frame(
  data = "idealstan simulator: items on (-1, 1)", model = "idealstan id_estimate(model_type = 13)",
  t(recovery(sim, list(theta = theta13, ls_int = NULL,
                       rhat = max(fit13@summary$rhat[grepl("^L_full", fit13@summary$variable)], na.rm = TRUE)))),
  check.names = FALSE)

res <- do.call(rbind, results)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_check_results.rds")
