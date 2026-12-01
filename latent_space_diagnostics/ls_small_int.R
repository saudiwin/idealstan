# The current id_sim_gen() for latent-space models: persons and items share a
# generalized beta(2, 2) space on (-1, 1), and the person and item intercepts have
# SD 0.5. How well do chains in the main mode recover the ideal points, with
# idealstan's priors and with a free gamma? 4 chains from random starting values.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_small_int.R

src <- readLines("latent_space_diagnostics/ls_check.R")
eval(parse(text = src[1:(grep("^experiments <- list", src) - 1)])) # helpers and model only

sim <- sim_ls(space_bound = 1, int_sd = 0.5)
out <- list()
for (m in list(c(name = "idealstan: gamma = 1, normal persons, items on (-1, 1)", g = 0, gb = 0),
               c(name = "free gamma, persons and items on (-1, 1)", g = 1, gb = 1))) {
  est <- fit_ls(sim, free_gamma = as.numeric(m["g"]), genbeta_persons = as.numeric(m["gb"]), chains = 4)
  theta <- unclass(as_draws_array(est$fit$draws("theta")))
  by_chain <- sapply(1:4, function(ch) cor(apply(theta[, ch, ], 2, median), sim$theta))
  out[[length(out) + 1]] <- data.frame(model = m["name"], `cor(theta) by chain` = paste(round(by_chain, 2), collapse = ", "),
                                       `gamma estimate` = round(est$gamma, 2), `max Rhat` = round(est$rhat, 2),
                                       check.names = FALSE)
}
res <- do.call(rbind, out)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_small_int_results.rds")
