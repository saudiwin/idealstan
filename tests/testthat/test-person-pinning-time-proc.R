# Tests for person-pinning identification in Splines (L_full time-mean anchor)
# and AR(1) (consistent normal(0, legis_sd) prior on unpinned L_tp1_var[1, s]
# across S_type == 1 and S_type == 0).

options(cmdstanr_warn_inits = FALSE)

skip_if_no_cmdstan_pp <- function() {
  skip_on_cran()
  skip_if_not_installed("cmdstanr")
  if (is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE))) skip("cmdstan not installed")
}

stan_lp_pp <- function(fit, prior_only = FALSE, data_override = NULL) {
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

test_that("splines person pinning anchors L_full as time-mean and matches R log-likelihood", {
  skip_if_no_cmdstan_pp()

  set.seed(101)
  sim <- id_sim_gen(num_person = 40, num_items = 120, time_points = 6,
                    time_process = "splines", spline_basis_sd = 2.0,
                    inflate = FALSE)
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
                  person_sd = 2.0, seed = 101)))
    fits[[map_id]] <- fit

    # 1. Stan and R log-likelihoods agree
    stan_ll <- stan_lp_pp(fit) - stan_lp_pp(fit, prior_only = TRUE)
    r_ll <- rowSums(unclass(suppressMessages(id_post_pred(fit, type = "log_lik"))))
    expect_lt(max(abs(stan_ll - r_ll)), 1e-3)

    # 2. Time-mean of L_tp1 equals L_full for every person and draw
    L_full_mat <- posterior::as_draws_matrix(fit@stan_samples$draws("L_full"))
    tv <- fit@time_varying
    for (p in c(p_hi, p_lo, setdiff(seq_len(3), c(p_hi, p_lo))[1])) {
      cols_p <- paste0("L_tp1[", seq_len(6), ",", p, "]")
      expect_lt(max(abs(rowMeans(tv[, cols_p]) - as.numeric(L_full_mat[, paste0("L_full[", p, "]")]))), 1e-4)
    }

    # 3. Pinned persons sit near fix_high / fix_low and true ideal points are recovered with positive polarity
    expect_equal(median(as.numeric(L_full_mat[, paste0("L_full[", p_hi, "]")])), p_means[p_hi], tolerance = 0.5)
    expect_equal(median(as.numeric(L_full_mat[, paste0("L_full[", p_lo, "]")])), p_means[p_lo], tolerance = 0.5)

    est_med <- apply(tv, 2, median)
    t_idx <- as.integer(sub("^L_tp1\\[([0-9]+),.*$", "\\1", names(est_med)))
    p_idx <- as.integer(sub("^L_tp1\\[[0-9]+,([0-9]+)\\]$", "\\1", names(est_med)))
    true_vec <- mapply(function(p, t) true_mat[p, t], p_idx, t_idx)
    rt <- vapply(seq_len(6), function(t) {
      sel <- t_idx == t
      cor(est_med[sel], true_mat[p_idx[sel], t])
    }, numeric(1))
    expect_gt(cor(est_med, true_vec), 0.60)
    expect_gt(min(rt), 0.50)
  }

  # 4. Exact log-posterior parity between S_type=1 and S_type=0 (up to constant)
  lp_p <- stan_lp_pp(fits$persons)
  lp_i <- stan_lp_pp(fits$persons, data_override = fits$items@stan_samples$data_file())
  expect_lt(sd(lp_p - lp_i), 1e-3)
})

test_that("AR(1) person pinning applies consistent initial-state prior across S_type=1 and S_type=0", {
  skip_if_no_cmdstan_pp()

  set.seed(43)
  sim <- id_sim_gen(num_person = 30, num_items = 60, time_points = 6,
                    time_process = "AR", time_sd = 0.25, inflate = FALSE)
  true_mat <- sim@simul_data$true_person
  p_hi <- which.max(true_mat[, 1])
  p_lo <- which.min(true_mat[, 1])

  fit_p <- suppressMessages(suppressWarnings(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "AR1",
                use_method = "pathfinder", init_pathfinder = FALSE,
                map_over_id = "persons", const_type = "persons", fixtype = "prefix",
                restrict_ind_high = as.character(p_hi),
                restrict_ind_low  = as.character(p_lo),
                fix_high = true_mat[p_hi, 1], fix_low = true_mat[p_lo, 1],
                seed = 43)))

  fit_i <- suppressMessages(suppressWarnings(
    id_estimate(sim, model_type = 1, vary_ideal_pts = "AR1",
                use_method = "pathfinder", init_pathfinder = FALSE,
                map_over_id = "items", const_type = "persons", fixtype = "prefix",
                restrict_ind_high = as.character(p_hi),
                restrict_ind_low  = as.character(p_lo),
                fix_high = true_mat[p_hi, 1], fix_low = true_mat[p_lo, 1],
                seed = 43)))

  for (fit in list(fit_p, fit_i)) {
    stan_ll <- stan_lp_pp(fit) - stan_lp_pp(fit, prior_only = TRUE)
    r_ll <- rowSums(unclass(suppressMessages(id_post_pred(fit, type = "log_lik"))))
    expect_lt(max(abs(stan_ll - r_ll)), 1e-3)

    est_med <- apply(fit@time_varying, 2, median)
    t_idx <- as.integer(sub("^L_tp1\\[([0-9]+),.*$", "\\1", names(est_med)))
    p_idx <- as.integer(sub("^L_tp1\\[[0-9]+,([0-9]+)\\]$", "\\1", names(est_med)))
    true_vec <- mapply(function(p, t) true_mat[p, t], p_idx, t_idx)
    expect_gt(cor(est_med, true_vec), 0.75)
  }

  # Exact prior-density parity between S_type=1 and S_type=0 on identical draws
  lp_p_prior <- stan_lp_pp(fit_p, prior_only = TRUE)
  lp_i_prior <- stan_lp_pp(fit_p, prior_only = TRUE, data_override = fit_i@stan_samples$data_file())
  expect_lt(sd(lp_p_prior - lp_i_prior), 1e-3)
})
