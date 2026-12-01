# Does a free scale gamma >= 0 on the distance help? With it, the scale of the space
# is arbitrary: positions on (-1, 1) can fit data whose distances have large effects.
# Persons and items share a generalized beta(2, 2) space on (-1, 1), with true gamma
# of 1 (weak effects of the positions) or 6 (strong; the same distances as a space on
# (-6, 6) with gamma = 1). Each fit has 4 chains from random starting values.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_gamma.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only

# model: name = c(free_gamma, genbeta_persons)
models <- list(
  `idealstan: gamma = 1, normal persons, items on (-1, 1)` = c(0, 0),
  `free gamma, normal persons, items on (-1, 1)` = c(1, 0),
  `free gamma, persons and items on (-1, 1)` = c(1, 1)
)

results <- list()
for (g in c(1, 6)) {
  sim <- sim_ls(space_bound = 1, gamma = g)
  for (mn in names(models)) {
    m <- models[[mn]]
    est <- fit_ls(sim, free_gamma = m[1], genbeta_persons = m[2], chains = 4)
    theta <- unclass(as_draws_array(est$fit$draws("theta")))
    by_chain <- sapply(1:4, function(ch) cor(apply(theta[, ch, ], 2, median), sim$theta))
    results[[length(results) + 1]] <- data.frame(
      `true gamma` = g, model = mn, `cor(theta)` = round(cor(est$theta, sim$theta), 2),
      `chains in main mode` = sum(by_chain > 0.5),
      `cor(theta) by chain` = paste(round(by_chain, 2), collapse = ", "),
      `gamma estimate` = round(est$gamma, 2), `max Rhat` = round(est$rhat, 2), check.names = FALSE)
    cat("true gamma", g, "|", mn, "done\n")
  }
}

res <- do.call(rbind, results)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_gamma_results.rds")
