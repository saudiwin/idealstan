# Tests for spline DGP person-level baseline alignment, Option B removal of
# unused time_var_free in time_proc == 5, spline_sd prior separation, and
# multi-item pin index parity across S_type == 1 and S_type == 0.

options(cmdstanr_warn_inits = FALSE)

skip_if_no_cmdstan_sp <- function() {
  skip_on_cran()
  skip_if_not_installed("cmdstanr")
  if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) skip("cmdstan not installed")
}

stan_lp_sp <- function(fit, prior_only = FALSE, data_override = NULL) {
  dat <- if (is.null(data_override)) fit@stan_samples$data_file() else data_override
  if (prior_only) {
    d <- jsonlite::read_json(dat, simplifyVector = FALSE)
    d$prior_only <- 1L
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

test_that("id_sim_gen splines includes persistent person-level intercept matching l_splines_map.stan", {
  set.seed(2026)
  sim <- id_sim_gen(num_person = 80, num_items = 100, time_points = 10,
                    time_process = "splines", ideal_pts_sd = 1.5,
                    spline_basis_sd = 1.0, inflate = FALSE)
  tp <- sim@simul_data$true_person
  # Time-mean of every person's trajectory equals spline_int / ideal_pts_mean
  expect_equal(rowMeans(tp), sim@simul_data$spline_int, tolerance = 1e-12)
  # Strong cross-time correlation between t=1 and t=T (no longer ~0)
  expect_gt(cor(tp[, 1], tp[, 10]), 0.45)

  # Explicit spline_intercept_sd = 0 yields exact zero time-mean deviations
  set.seed(2026)
  sim0 <- id_sim_gen(num_person = 30, num_items = 60, time_points = 6,
                     time_process = "splines", spline_intercept_sd = 0,
                     spline_basis_sd = 1.0, inflate = FALSE)
  expect_lt(max(abs(rowMeans(sim0@simul_data$true_person))), 1e-12)
})

test_that("spline_sd input validation rejects invalid values", {
  set.seed(11)
  sim <- id_sim_gen(num_person = 15, num_items = 30, time_points = 3,
                    time_process = "splines", inflate = FALSE)
  expect_error(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                spline_sd = -1, use_method = "pathfinder"),
    "spline_sd"
  )
  expect_error(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                spline_sd = c(1, 2), use_method = "pathfinder"),
    "spline_sd"
  )
  expect_error(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                spline_sd = "bad", use_method = "pathfinder"),
    "spline_sd"
  )
})

test_that("splines omits unused time_var_free, respects spline_sd, and matches across S_type=1 and S_type=0", {
  skip_if_no_cmdstan_sp()

  set.seed(303)
  sim <- id_sim_gen(num_person = 30, num_items = 90, time_points = 6,
                    time_process = "splines", ideal_pts_sd = 1.5,
                    spline_basis_sd = 0.8, inflate = FALSE)
  true_mat <- sim@simul_data$true_person
  p_means <- rowMeans(true_mat)
  p_hi <- which.max(p_means)
  p_lo <- which.min(p_means)

  fits <- list()
  for (map_id in c("persons", "items")) {
    fit <- suppressMessages(suppressWarnings(
      id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                  use_method = "pathfinder", init_pathfinder = FALSE,
                  map_over_id = map_id, const_type = "persons", fixtype = "prefix",
                  restrict_ind_high = as.character(p_hi),
                  restrict_ind_low  = as.character(p_lo),
                  fix_high = p_means[p_hi], fix_low = p_means[p_lo],
                  person_sd = 1.5, spline_sd = 0.8, seed = 303)))
    fits[[map_id]] <- fit

    # 1. time_var_free is zero-length (no time_var_free[*] draws in splines)
    vars <- posterior::variables(fit@stan_samples$draws())
    expect_false(any(grepl("^time_var_free\\[", vars)))
    expect_equal(fit@this_data$spline_sd, 0.8)

    # 2. Stan and R log-likelihoods agree
    stan_ll <- stan_lp_sp(fit) - stan_lp_sp(fit, prior_only = TRUE)
    r_ll <- rowSums(unclass(suppressMessages(id_post_pred(fit, type = "log_lik"))))
    expect_lt(max(abs(stan_ll - r_ll)), 1e-3)
  }

  # 3. Exact log-posterior parity between S_type=1 and S_type=0
  lp_p <- stan_lp_sp(fits$persons)
  lp_i <- stan_lp_sp(fits$persons, data_override = fits$items@stan_samples$data_file())
  expect_lt(sd(lp_p - lp_i), 1e-3)

  # 4. Exact analytical prior sensitivity to spline_sd on identical draws
  lp_prior_08 <- stan_lp_sp(fits$persons, prior_only = TRUE)
  d_alt <- jsonlite::read_json(fits$persons@stan_samples$data_file(), simplifyVector = FALSE)
  d_alt$prior_only <- 1L
  d_alt$spline_sd  <- 2.0
  f_alt <- tempfile(fileext = ".json")
  jsonlite::write_json(d_alt, f_alt, auto_unbox = TRUE, digits = NA)
  lp_prior_20 <- stan_lp_sp(fits$persons, prior_only = FALSE, data_override = f_alt)

  a_mat <- posterior::as_draws_matrix(fits$persons@stan_samples$draws("a_raw"))
  expected_diff <- rowSums(dnorm(a_mat, 0, 2.0, log = TRUE) - dnorm(a_mat, 0, 0.8, log = TRUE))
  actual_diff   <- lp_prior_20 - lp_prior_08
  expect_lt(max(abs(actual_diff - expected_diff)), 1e-3)
})

test_that("multi-item pinning with distinct shapes matches across S_type=1 and S_type=0", {
  skip_if_no_cmdstan_sp()

  set.seed(404)
  sim <- id_sim_gen(num_person = 25, num_items = 60, time_points = 6,
                    time_process = "splines", ideal_pts_sd = 1.5,
                    spline_basis_sd = 0.8, inflate = FALSE)
  reg_d <- as.numeric(sim@simul_data$true_reg_discrim)
  hi_idx <- order(reg_d, decreasing = TRUE)[1:2]
  lo_idx <- order(reg_d, decreasing = FALSE)[1:2]

  fit_p <- suppressMessages(suppressWarnings(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                use_method = "pathfinder", init_pathfinder = FALSE,
                map_over_id = "persons", const_type = "items", fixtype = "prefix",
                restrict_ind_high = as.character(hi_idx),
                restrict_ind_low  = as.character(lo_idx),
                restrict_N_high   = c(600, 450),
                restrict_sd_high  = c(150, 300),
                restrict_sd_low   = c(120, 260),
                restrict_N_low    = c(630, 490),
                person_sd = 1.5, spline_sd = 0.8, seed = 404)))

  fit_i <- suppressMessages(suppressWarnings(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "splines",
                use_method = "pathfinder", init_pathfinder = FALSE,
                map_over_id = "items", const_type = "items", fixtype = "prefix",
                restrict_ind_high = as.character(hi_idx),
                restrict_ind_low  = as.character(lo_idx),
                restrict_N_high   = c(600, 450),
                restrict_sd_high  = c(150, 300),
                restrict_sd_low   = c(120, 260),
                restrict_N_low    = c(630, 490),
                person_sd = 1.5, spline_sd = 0.8, seed = 404)))

  # Distinct pin shapes must produce identical prior density across S_type=1 and S_type=0
  lp_p_prior <- stan_lp_sp(fit_p, prior_only = TRUE)
  lp_i_prior <- stan_lp_sp(fit_p, prior_only = TRUE, data_override = fit_i@stan_samples$data_file())
  expect_lt(sd(lp_p_prior - lp_i_prior), 1e-3)
})
