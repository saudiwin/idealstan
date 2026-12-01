# Does a generalized beta prior on the ideal points, with the same range as the
# item positions, help? Persons and items then share one bounded space. Each fit
# has 4 chains from random starting values, to show whether they find different
# modes; the pinned persons are those with the most extreme true ideal points.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_person_prior.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only

# recovery overall and chain by chain
summarise_fit <- function(sim, est) {
  theta <- unclass(as_draws_array(est$fit$draws("theta")))
  by_chain <- sapply(seq_len(dim(theta)[2]), function(ch) cor(apply(theta[, ch, ], 2, median), sim$theta))
  c(`cor(theta)` = cor(est$theta, sim$theta),
    `cor(theta) by chain, min` = min(by_chain),
    `cor(theta) by chain, max` = max(by_chain),
    `max Rhat` = est$rhat)
}

data_sets <- list(
  `idealstan simulator: items on (-1, 1), persons SD 3` = list(),
  `items spread like persons (SD 3)` = list(item_sd = 3),
  `persons and items both on (-3, 3)` = list(space_bound = 3)
)

# model: name = c(genbeta_persons, wide_items, item_bound)
models <- list(
  `idealstan: normal persons, items on (-1, 1)` = c(0, 0, 1),
  `normal persons, normal(0, 3) items` = c(0, 1, 1),
  `persons and items on (-1, 1)` = c(1, 0, 1),
  `persons and items on (-3, 3)` = c(1, 0, 3),
  `persons and items on (-9, 9)` = c(1, 0, 9)
)

results <- list()
for (dn in names(data_sets)) {
  sim <- do.call(sim_ls, data_sets[[dn]])
  for (mn in names(models)) {
    m <- models[[mn]]
    est <- fit_ls(sim, genbeta_persons = m[1], wide_items = m[2], item_bound = m[3], chains = 4)
    results[[length(results) + 1]] <- data.frame(data = dn, model = mn, t(round(summarise_fit(sim, est), 2)),
                                                 check.names = FALSE)
    cat(dn, "|", mn, "done\n")
  }
}

res <- do.call(rbind, results)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_person_prior_results.rds")
