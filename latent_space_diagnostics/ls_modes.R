# Show the folded local mode of the latent-space model: fit the standalone model
# (ls_model.stan) with four chains from random starting values and four started at
# the true values, and compare each chain's recovery and log density.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_modes.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only

# items as spread out as the persons, generalized beta prior on (-9, 9) for their positions
sim <- sim_ls(item_sd = 3)
hi <- which.max(sim$theta)
lo <- which.min(sim$theta)
dl <- list(N = nrow(sim$d), I = sim$I, J = sim$J, person = sim$d$person, item = sim$d$item,
           y = sim$d$y, person_int = 1, wide_items = 0, item_bound = 9, genbeta_persons = 0, free_gamma = 0,
           legis_sd = 3,
           diff_sd = 3, pin_high = hi, pin_low = lo, fix_high = sim$theta[hi],
           fix_low = sim$theta[lo], pin_sd = 0.1)
truth <- list(theta = sim$theta, ls_int = sim$ls_int, B = rep(0, sim$J),
              a = pmin(pmax(sim$a, -8.9), 8.9))

for (start in c("random", "truth")) {
  fit <- mod$sample(data = dl, chains = 4, parallel_chains = 4, iter_warmup = 500,
                    iter_sampling = 500, refresh = 0, show_messages = FALSE, seed = 2,
                    init = if (start == "truth") rep(list(truth), 4) else NULL)
  theta <- unclass(as_draws_array(fit$draws("theta")))
  lp <- unclass(as_draws_array(fit$draws("lp__")))
  for (ch in 1:4) {
    est <- apply(theta[, ch, ], 2, median)
    cat(sprintf("start = %-6s chain %d: cor(estimated, true ideal points) %5.2f, mean log density %8.1f\n",
                start, ch, cor(est, sim$theta), mean(lp[, ch, 1])))
  }
}
