# Tests for the Matern 5/2 GP covariance kernel (gp_kernel = "matern52")
# across id_sim_gen(), id_estimate() (S_type=1 persons, S_type=0 items,
# 1D and multi-dimensional, missing-data inflated + discrim_corr).

options(cmdstanr_warn_inits = FALSE)

skip_if_no_cmdstan_gp <- function() {
  skip_on_cran()
  skip_if_not_installed("cmdstanr")
  if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) skip("cmdstan not installed")
}

stan_lp_gp <- function(fit, prior_only = FALSE, data_override = NULL,
                       gp_kernel_override = NULL) {
  dat <- if (is.null(data_override)) fit@stan_samples$data_file() else data_override
  if (prior_only || !is.null(gp_kernel_override)) {
    d <- jsonlite::read_json(dat, simplifyVector = FALSE)
    if (prior_only) d$prior_only <- 1L
    if (!is.null(gp_kernel_override)) d$gp_kernel <- as.integer(gp_kernel_override)
    dat <- tempfile(fileext = ".json")
    jsonlite::write_json(d, dat, auto_unbox = TRUE, digits = NA)
  }
  out <- tempfile(fileext = ".csv")
  old <- Sys.getenv(c("STAN_NUM_THREADS", "PATH"), unset = NA)
  on.exit(for (v in names(old)) {
    if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old[v]))
  }, add = TRUE)
  Sys.setenv(STAN_NUM_THREADS = "1")
  if (.Platform$OS.type == "windows") {
    tbb <- file.path(cmdstanr::cmdstan_path(), "stan", "lib", "stan_math", "lib", "tbb")
    Sys.setenv(PATH = paste(tbb, Sys.getenv("PATH"), sep = .Platform$path.sep))
  }
  status <- system2(fit@stan_samples$runset$exe_file(),
                    c("log_prob", paste0("constrained_params=", fit@stan_samples$output_files()[1]),
                      "jacobian=1", "data", paste0("file=", dat), "output", paste0("file=", out)),
                    stdout = FALSE, stderr = FALSE)
  if (!identical(as.integer(status), 0L) || !file.exists(out))
    stop("CmdStan's log_prob method failed (status ", status, ")")
  utils::read.csv(out, comment.char = "#")$lp__
}

# Exact analytical R GP covariance kernels matching Stan's gp_exp_quad_cov & gp_matern52_cov
r_cov_exp_quad <- function(x, alpha, rho, nugget) {
  d <- as.matrix(dist(x))
  K <- (alpha^2) * exp(-0.5 * (d / rho)^2)
  diag(K) <- diag(K) + nugget
  K
}

r_cov_matern52 <- function(x, alpha, rho, nugget) {
  d <- as.matrix(dist(x))
  u <- sqrt(5) * d / rho
  K <- (alpha^2) * (1 + u + (u^2) / 3) * exp(-u)
  diag(K) <- diag(K) + nugget
  K
}

r_dmvnorm_chol <- function(y, mu, K) {
  L <- t(chol(K))
  z <- forwardsolve(L, y - mu)
  -0.5 * length(y) * log(2 * pi) - sum(log(diag(L))) - 0.5 * sum(z^2)
}

test_that("gp_kernel validation rejects invalid values in id_sim_gen and id_estimate", {
  expect_error(
    id_sim_gen(num_person = 10, num_items = 15, time_points = 3,
               time_process = "GP", gp_kernel = "bad_kernel"),
    "gp_kernel must be either 'exp_quad' or 'matern52'"
  )
  expect_error(
    id_sim_gen(num_person = 10, num_items = 15, time_points = 3,
               time_process = "GP", gp_kernel = 2),
    "gp_kernel must be either 'exp_quad' or 'matern52'"
  )

  set.seed(1)
  sim_rw <- id_sim_gen(num_person = 10, num_items = 15, time_points = 3,
                       time_process = "random", inflate = FALSE)
  expect_error(
    suppressMessages(id_estimate(sim_rw, model_type = 1, vary_ideal_pts = "GP",
                                 gp_kernel = "matern32", use_method = "pathfinder")),
    "gp_kernel must be either 'exp_quad' or 'matern52'"
  )
  expect_error(
    suppressMessages(id_estimate(sim_rw, model_type = 1, vary_ideal_pts = "GP",
                                 gp_kernel = c("exp_quad", "matern52"),
                                 use_method = "pathfinder")),
    "gp_kernel must be either 'exp_quad' or 'matern52'"
  )
})

test_that("Matern 5/2 GP prior log-density matches exact R formula and has S_type=1/0 parity", {
  skip_if_no_cmdstan_gp()

  set.seed(2026)
  sim <- suppressWarnings(
    id_sim_gen(num_person = 16, num_items = 36, time_points = 6,
               time_process = "GP", gp_kernel = "matern52",
               gp_rho = 0.5, gp_alpha = 0.8, gp_nugget = 0.05,
               inflate = FALSE)
  )
  expect_equal(sim@simul_data$gp_kernel, "matern52")
  expect_equal(dim(sim@simul_data$true_person), c(16L, 6L))

  fits <- list()
  for (map_id in c("persons", "items")) {
    fit <- suppressMessages(suppressWarnings(
      id_estimate(sim, model_type = 1, vary_ideal_pts = "GP",
                  gp_kernel = "matern52", gp_nugget = 0.05,
                  use_method = "pathfinder", init_pathfinder = FALSE,
                  map_over_id = map_id, const_type = "items", fixtype = "prefix",
                  restrict_ind_high = "1", restrict_ind_low = "2",
                  seed = 2026)
    ))
    fits[[map_id]] <- fit
    expect_equal(fit@this_data$gp_kernel, 2L)
    expect_equal(fit@eval_data_args$gp_kernel, "matern52")

    # 1. Stan and R log-likelihoods agree
    stan_ll <- stan_lp_gp(fit) - stan_lp_gp(fit, prior_only = TRUE)
    r_ll <- rowSums(unclass(suppressMessages(id_post_pred(fit, type = "log_lik"))))
    expect_lt(max(abs(stan_ll - r_ll)), 1e-3)
  }

  # 2. Exact analytical prior difference: Matern 5/2 (gp_kernel=2) vs exp_quad (gp_kernel=1)
  fit_p <- fits$persons
  lp_mat_prior <- stan_lp_gp(fit_p, prior_only = TRUE, gp_kernel_override = 2L)
  lp_sqe_prior <- stan_lp_gp(fit_p, prior_only = TRUE, gp_kernel_override = 1L)
  stan_diff <- lp_mat_prior - lp_sqe_prior

  td <- fit_p@this_data
  time_ind <- as.numeric(td$time_ind)
  nugget <- td$gp_nugget
  N_p <- td$num_legis
  T_n <- td$T

  L_full_d <- posterior::as_draws_matrix(fit_p@stan_samples$draws("L_full"))
  alpha_d  <- posterior::as_draws_matrix(fit_p@stan_samples$draws("m_sd_free"))
  rho_d    <- posterior::as_draws_matrix(fit_p@stan_samples$draws("time_var_gp_free"))
  L_tp1_d  <- posterior::as_draws_matrix(fit_p@stan_samples$draws("L_tp1_var"))

  # Check first 15 draws against exact analytical R formula
  check_idx <- seq_len(min(15L, nrow(L_full_d)))
  r_diff <- vapply(check_idx, function(s) {
    tot <- 0
    for (n in seq_len(N_p)) {
      y_n <- as.numeric(L_tp1_d[s, paste0("L_tp1_var[", seq_len(T_n), ",", n, "]")])
      mu_n <- rep(as.numeric(L_full_d[s, paste0("L_full[", n, "]")]), T_n)
      a_n <- as.numeric(alpha_d[s, paste0("m_sd_free[", n, "]")])
      r_n <- as.numeric(rho_d[s, paste0("time_var_gp_free[", n, "]")])
      K_mat <- r_cov_matern52(time_ind, a_n, r_n, nugget)
      K_sqe <- r_cov_exp_quad(time_ind, a_n, r_n, nugget)
      tot <- tot + r_dmvnorm_chol(y_n, mu_n, K_mat) - r_dmvnorm_chol(y_n, mu_n, K_sqe)
    }
    tot
  }, numeric(1))

  expect_gt(max(abs(stan_diff[check_idx])), 1e-2) # kernels genuinely differ
  expect_lt(max(abs(stan_diff[check_idx] - r_diff)), 1e-4)

  # 3. Exact log-posterior parity between S_type=1 (persons) and S_type=0 (items)
  lp_p <- stan_lp_gp(fits$persons)
  lp_i <- stan_lp_gp(fits$persons, data_override = fits$items@stan_samples$data_file())
  expect_lt(sd(lp_p - lp_i), 1e-3)
})

test_that("Matern 5/2 GP works for multidimensional (num_dim = 2) and inflated discrim_corr models", {
  skip_if_no_cmdstan_gp()

  # 1. Multidimensional (num_dim = 2) exercises the Dm > 0 GP branch
  set.seed(2027)
  sim_2d <- suppressWarnings(
    id_sim_gen(num_person = 12, num_items = 30, time_points = 5,
               num_dim = 2, time_process = "GP", gp_kernel = "matern52",
               gp_nugget = 0.05, inflate = FALSE)
  )
  fit_2d <- suppressMessages(suppressWarnings(
    id_estimate(sim_2d, model_type = 1, num_dim = 2, vary_ideal_pts = "GP",
                gp_kernel = "matern52", gp_nugget = 0.05,
                use_method = "pathfinder", init_pathfinder = FALSE,
                const_type = "items", fixtype = "vb_full", seed = 2027)
  ))
  expect_equal(fit_2d@this_data$gp_kernel, 2L)
  stan_ll_2d <- stan_lp_gp(fit_2d) - stan_lp_gp(fit_2d, prior_only = TRUE)
  r_ll_2d <- rowSums(unclass(suppressMessages(id_post_pred(fit_2d, type = "log_lik"))))
  expect_lt(max(abs(stan_ll_2d - r_ll_2d)), 1e-3)

  # Verify dimension 2 also responds to gp_kernel = 2 vs 1
  lp_2d_mat <- stan_lp_gp(fit_2d, prior_only = TRUE, gp_kernel_override = 2L)
  lp_2d_sqe <- stan_lp_gp(fit_2d, prior_only = TRUE, gp_kernel_override = 1L)
  expect_gt(max(abs(lp_2d_mat - lp_2d_sqe)), 1e-2)

  # 2. Missing-data inflated + discrim_corr = TRUE + MCMC with gp_kernel = "matern52"
  set.seed(2028)
  sim_inf <- suppressWarnings(
    id_sim_gen(num_person = 14, num_items = 32, time_points = 4,
               time_process = "GP", gp_kernel = "matern52",
               inflate = TRUE, discrim_corr = 0.6, gp_nugget = 0.05)
  )
  fit_inf <- suppressMessages(suppressWarnings(
    id_estimate(sim_inf, model_type = 2, vary_ideal_pts = "GP",
                gp_kernel = "matern52", gp_nugget = 0.05,
                discrim_corr = TRUE, use_method = "mcmc",
                nchains = 1, warmup = 50, niters = 50,
                init_pathfinder = FALSE, const_type = "items",
                fixtype = "vb_full", seed = 2028)
  ))
  expect_equal(fit_inf@this_data$gp_kernel, 2L)
  expect_true(all(is.finite(fit_inf@time_varying)))
  stan_ll_inf <- stan_lp_gp(fit_inf) - stan_lp_gp(fit_inf, prior_only = TRUE)
  r_ll_inf <- rowSums(unclass(suppressMessages(id_post_pred(fit_inf, type = "log_lik"))))
  expect_lt(max(abs(stan_ll_inf - r_ll_inf)), 1e-3)
})
