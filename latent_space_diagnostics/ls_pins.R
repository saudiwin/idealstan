# How many pins does idealstan's latent-space model need for its chains to converge
# without better starting values? Persons or item positions are pinned at their true
# values (normal with SD 0.1, idealstan's default for pinned persons), spread evenly
# across the space from the lowest to the highest. Each fit has 8 chains from random
# starting values; recovery is measured on the persons who aren't pinned.
#
# Three simulated data sets (seeds 1 to 3) for each of two versions of the current
# id_sim_gen() design (persons and items share a generalized beta(2, 2) space,
# intercepts SD 0.5): on (-1, 1), where the positions have weak effects, and on
# (-3, 3), where they have strong ones. The model's item prior has the same range as
# the data.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_pins.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only
pin_mod <- cmdstan_model("latent_space_diagnostics/ls_pins.stan", quiet = TRUE)

n_chains <- 8
pins <- c(2, 4, 8, 16, 32)

# k indices spread evenly over the ranks of x, from the lowest to the highest
spread <- function(x, k) order(x)[unique(round(seq(1, length(x), length.out = k)))]

fit_pins <- function(sim, bound, what, k) {
  pp <- if (what == "persons") spread(sim$theta, k) else integer(0)
  pi <- if (what == "items") spread(sim$a, k) else integer(0)
  t0 <- Sys.time()
  fit <- pin_mod$sample(
    data = list(N = nrow(sim$d), I = sim$I, J = sim$J, person = sim$d$person, item = sim$d$item,
                y = sim$d$y, item_bound = bound, legis_sd = 3, diff_sd = 3,
                n_pin_p = length(pp), pin_p = as.array(pp), pin_p_val = as.array(sim$theta[pp]),
                n_pin_i = length(pi), pin_i = as.array(pi), pin_i_val = as.array(sim$a[pi]),
                pin_sd = 0.1),
    chains = n_chains, parallel_chains = n_chains, iter_warmup = 500, iter_sampling = 500,
    refresh = 0, show_messages = FALSE, seed = 1)
  free <- setdiff(seq_len(sim$I), pp)
  theta <- unclass(as_draws_array(fit$draws("theta")))[, , free]
  by_chain <- sapply(seq_len(n_chains), function(ch) cor(apply(theta[, ch, ], 2, median), sim$theta[free]))
  rhat <- summarise_draws(fit$draws(c("theta", "a")), "rhat")$rhat
  data.frame(space = sprintf("(-%g, %g)", bound, bound), seed = sim$seed, pinned = what, k = k,
             `chains in main mode` = sum(by_chain >= max(by_chain) - 0.15),
             `cor(theta), best chain` = round(max(by_chain), 2),
             `cor(theta), worst chain` = round(min(by_chain), 2),
             `cor(theta), all chains` = round(cor(apply(theta, 3, median), sim$theta[free]), 2),
             `max Rhat` = round(max(rhat, na.rm = TRUE), 2),
             `share Rhat > 1.01` = round(mean(rhat > 1.01, na.rm = TRUE), 2),
             seconds = round(as.numeric(Sys.time() - t0, units = "secs")),
             check.names = FALSE)
}

results <- list()
for (bound in c(1, 3)) {
  for (seed in 1:3) {
    sim <- c(sim_ls(space_bound = bound, int_sd = 0.5, seed = seed), seed = seed)
    for (what in c("persons", "items")) {
      for (k in pins) {
        r <- fit_pins(sim, bound, what, k)
        print(r, row.names = FALSE)
        results[[length(results) + 1]] <- r
      }
    }
  }
}
res <- do.call(rbind, results)
saveRDS(res, "latent_space_diagnostics/ls_pins_results.rds")

# pooled over the three data sets: chains in the main mode out of 24, and the
# median of the other measures
agg <- do.call(rbind, lapply(split(res, list(res$space, res$pinned, res$k), drop = TRUE), function(r)
  data.frame(space = r$space[1], pinned = r$pinned[1], k = r$k[1],
             `chains in main mode` = sprintf("%d / %d", sum(r$`chains in main mode`), n_chains * nrow(r)),
             `worst chain cor(theta)` = min(r$`cor(theta), worst chain`),
             `cor(theta), all chains` = median(r$`cor(theta), all chains`),
             `max Rhat` = median(r$`max Rhat`), `share Rhat > 1.01` = median(r$`share Rhat > 1.01`),
             check.names = FALSE)))
agg <- agg[order(agg$space, agg$pinned, agg$k), ]
print(agg, row.names = FALSE)
saveRDS(agg, "latent_space_diagnostics/ls_pins_summary.rds")
