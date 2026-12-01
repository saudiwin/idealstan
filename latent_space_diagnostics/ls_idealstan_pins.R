# idealstan's own latent-space fits on id_sim_gen() data, with the two most extreme
# persons pinned at their true values: model 13 with the shared space on (-1, 1),
# (-3, 3) and (-6, 6), and model 14 on (-1, 1). 4 chains each, from idealstan's default
# starting values (one pathfinder path). Needs the fix that passes pin values to
# Stan without rounding them to integers.
#
# Run from the root of the repository:  Rscript latent_space_diagnostics/ls_idealstan_pins.R

suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(cmdstanr_warn_inits = FALSE)

fits <- list(c(model = 13, b = 1), c(model = 14, b = 1), c(model = 13, b = 3), c(model = 13, b = 6))
out <- list()
for (f in fits) {
  m <- f[["model"]]
  b <- f[["b"]]
  set.seed(11)
  sim <- id_sim_gen(num_person = 100, num_items = 60, latent_space = TRUE, inflate = m == 14,
                    discrim_reg_lb = -b, discrim_reg_upb = b)
  tp <- sim@simul_data$true_person[, 1]
  hi <- which.max(tp)
  lo <- which.min(tp)
  fit <- suppressMessages(suppressWarnings(
    id_estimate(sim, model_type = m, use_method = "mcmc", nchains = 4, ncores = 4, niters = 500,
                warmup = 500, seed = 11, fixtype = "prefix", restrict_ind_high = hi,
                restrict_ind_low = lo, fix_high = tp[hi], fix_low = tp[lo],
                discrim_reg_lb = -b, discrim_reg_upb = b)))
  d <- unclass(posterior::as_draws_array(fit@stan_samples$draws("L_full")))
  by_chain <- sapply(seq_len(dim(d)[2]), function(ch) cor(apply(d[, ch, ], 2, median), tp))
  out[[length(out) + 1]] <- data.frame(
    model = m, space = sprintf("(-%g, %g)", b, b),
    `cor(theta)` = round(cor(apply(d, 3, median), tp), 2),
    `cor(theta) by chain` = paste(round(by_chain, 2), collapse = ", "),
    `max Rhat` = round(max(fit@summary$rhat[grepl("^L_full", fit@summary$variable)], na.rm = TRUE), 2),
    check.names = FALSE)
  print(out[[length(out)]], row.names = FALSE)
}
res <- do.call(rbind, out)
print(res, row.names = FALSE)
saveRDS(res, "latent_space_diagnostics/ls_idealstan_pins_results.rds")
