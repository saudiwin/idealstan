# How often do chains end up in the folded mode with normal priors on persons and
# items, compared with a shared generalized beta prior on (-9, 9)? Items are spread
# like the persons; three data sets, 4 chains from random starting values each.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_fold_rate.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only

out <- list()
for (seed in 2:4) {
  sim <- sim_ls(item_sd = 3, seed = seed)
  for (m in list(c(name = "normal persons and items", gb = 0, wide = 1, b = 1),
                 c(name = "persons and items on (-9, 9)", gb = 1, wide = 0, b = 9))) {
    est <- fit_ls(sim, genbeta_persons = as.numeric(m["gb"]), wide_items = as.numeric(m["wide"]),
                  item_bound = as.numeric(m["b"]), chains = 4)
    theta <- unclass(as_draws_array(est$fit$draws("theta")))
    by_chain <- sapply(1:4, function(ch) cor(apply(theta[, ch, ], 2, median), sim$theta))
    out[[length(out) + 1]] <- data.frame(seed = seed, model = m["name"],
                                         `chains in main mode` = sum(by_chain > 0.5),
                                         `cor(theta) by chain` = paste(round(by_chain, 2), collapse = ", "),
                                         check.names = FALSE)
  }
}
res <- do.call(rbind, out)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_fold_rate_results.rds")
