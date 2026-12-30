# tests/testthat/test-posterior-predictive.R

make_synthetic_olre_draws <- function(
  n_draws = 400L,
  n_settings = 5L,
  mu_inc = 1.2,
  sigma_b = 0.6,
  sigma_obs = 0.5,
  include_rep = TRUE
) {
  b_inc_vals <- seq(-0.4, 0.4, length.out = n_settings)
  b_vals <- seq(-0.3, 0.5, length.out = n_settings)
  b_q_vals <- seq(-0.2, 0.2, length.out = n_settings)
  b_d_vals <- seq(-0.2, 0.2, length.out = n_settings)

  b_inc <- matrix(rep(b_inc_vals, each = n_draws), nrow = n_draws)
  b <- matrix(rep(b_vals, each = n_draws), nrow = n_draws)
  b_q <- matrix(rep(b_q_vals, each = n_draws), nrow = n_draws)
  b_d <- matrix(rep(b_d_vals, each = n_draws), nrow = n_draws)

  sigma_a_inc <- rep(0.2, n_draws)
  srate_inc <- exp(mu_inc + b_inc + 0.5 * sigma_a_inc^2)

  out <- list(
    mu_inc = rep(mu_inc, n_draws),
    sigma_a_inc = sigma_a_inc,
    sigma_b_inc = rep(0.5, n_draws),
    b_inc = b_inc,
    srate_inc = srate_inc,
    mu = rep(3.2, n_draws),
    sigma_a = rep(0.15, n_draws),
    sigma_b = rep(sigma_b, n_draws),
    sigma_obs = rep(sigma_obs, n_draws),
    b = b,
    mu_q = rep(1.3, n_draws),
    sigma_a_q = rep(0.2, n_draws),
    sigma_b_q = rep(0.3, n_draws),
    sigma_obs_q = rep(0.4, n_draws),
    b_q = b_q,
    mu_d = rep(-2.5, n_draws),
    sigma_a_d = rep(0.15, n_draws),
    sigma_b_d = rep(0.3, n_draws),
    sigma_obs_d = rep(0.4, n_draws),
    b_d = b_d
  )

  if (include_rep) {
    # 2 synthetic incidents per setting
    m_inc <- n_settings * 2L
    s_idx <- rep(seq_len(n_settings), each = 2L)
    out$Y_rep <- matrix(rep(20 + 5 * s_idx, each = n_draws), nrow = n_draws)
    out$SCR_rep <- matrix(rep(15 + 4 * s_idx, each = n_draws), nrow = n_draws)
    out$LTBI_rep <- matrix(rep(1 + 0.5 * s_idx, each = n_draws), nrow = n_draws)
    out$.stan_data <- list(S = s_idx, J = n_settings, M = m_inc)
  }

  out
}

test_that("native vectorized total_year_cost matches scalar calls across all pathway branches", {
  n_id <- c(0, 10, 25, 26, 60, 150, 40)
  n_scr <- c(0, 8, 25, 26, 48, 120, 30)
  n_ltbi <- c(0, 0, 1, 2, 3, 8, 1)

  p_ra <- c(0.83, 0.36, 0.50, 0.90, 0.70, 0.85, 1.00)
  p_2v <- c(0.71, 0.30, 0.00, 0.90, 0.50, 0.60, 1.00)
  p_sc <- c(0.96, 0.96, 0.85, 0.95, 0.90, 0.96, 0.80)
  p_os <- c(0.97, 0.40, 0.70, 0.00, 1.00, 0.97, 0.50)
  p_ex <- c(0.23, 0.00, 0.15, 0.25, 0.30, 0.20, 0.00)

  vec_cost <- total_year_cost(
    inc_sample = 1,
    id_per_inc = n_id,
    screen_per_inc = n_scr,
    ltbi_per_inc = n_ltbi,
    p_onsite_ra = p_ra,
    p_second_visit_given_phone = p_2v,
    p_screen_incid_val = p_sc,
    p_onsite_screen = p_os,
    p_extended_screen = p_ex
  )

  scalar_cost <- vapply(
    seq_along(n_id),
    function(i) {
      total_year_cost(
        inc_sample = 1,
        id_per_inc = n_id[i],
        screen_per_inc = n_scr[i],
        ltbi_per_inc = n_ltbi[i],
        p_onsite_ra = p_ra[i],
        p_second_visit_given_phone = p_2v[i],
        p_screen_incid_val = p_sc[i],
        p_onsite_screen = p_os[i],
        p_extended_screen = p_ex[i]
      )
    },
    numeric(1)
  )

  expect_equal(vec_cost, scalar_cost, tolerance = 1e-10)
})

test_that("simulate_posterior_predictive enforces cascade ordering, totals, and reproducibility", {
  syn <- make_synthetic_olre_draws(n_draws = 300L)
  stan_data <- syn$.stan_data
  syn$.stan_data <- NULL

  res1 <- simulate_posterior_predictive(syn, stan_data = stan_data, seed = 123L)
  res2 <- simulate_posterior_predictive(syn, stan_data = stan_data, seed = 123L)

  expect_s3_class(res1, "tb_ppv_results")
  expect_identical(res1$per_incident, res2$per_incident)
  expect_identical(res1$annual, res2$annual)

  # Expected column sets
  expect_equal(
    colnames(res1$per_incident$Y),
    c(
      "Commercial",
      "Education",
      "Factory/workplace",
      "Hospital/clinic/care centre",
      "Other",
      "Overall (any incident)",
      "New setting (hierarchical)"
    )
  )
  expect_equal(
    colnames(res1$per_incident$cost),
    c(
      "Commercial",
      "Education",
      "Factory/workplace",
      "Other",
      "Overall (any incident)",
      "New setting (hierarchical)"
    )
  )
  expect_equal(
    colnames(res1$annual$cost),
    c(
      "Commercial",
      "Education",
      "Factory/workplace",
      "Other",
      "Total",
      "New setting (hierarchical)"
    )
  )

  # Strict cascade ordering on every single-incident and annual draw
  expect_true(all(res1$per_incident$LTBI >= 0))
  expect_true(all(res1$per_incident$LTBI <= res1$per_incident$SCR))
  expect_true(all(res1$per_incident$SCR <= res1$per_incident$Y))

  expect_true(all(res1$annual$LTBI >= 0))
  expect_true(all(res1$annual$LTBI <= res1$annual$SCR))
  expect_true(all(res1$annual$SCR <= res1$annual$Y))
  expect_true(all(res1$annual$cost >= 0))

  # Zero incidents in a future year implies exact zero annual counts and cost
  zero_comm <- which(res1$annual$incidents[, "Commercial"] == 0)
  if (length(zero_comm) > 0L) {
    expect_equal(unname(res1$annual$Y[zero_comm, "Commercial"]), rep(0, length(zero_comm)))
    expect_equal(unname(res1$annual$cost[zero_comm, "Commercial"]), rep(0, length(zero_comm)))
  }

  # Service-wide Total equals exact sum of constituent settings per draw
  expect_equal(
    res1$annual$incidents[, "Total"],
    rowSums(res1$annual$incidents[, 1:5]),
    tolerance = 1e-12
  )
  expect_equal(
    res1$annual$Y[, "Total"],
    rowSums(res1$annual$Y[, 1:5]),
    tolerance = 1e-12
  )
  expect_equal(
    res1$annual$cost[, "Total"],
    rowSums(res1$annual$cost[, 1:4]),
    tolerance = 1e-10
  )

  # Expected (marginal) summaries populated when stan_data + *_rep provided
  expect_false(is.null(res1$expected))
  expect_equal(
    colnames(res1$expected$Y_per_inc),
    colnames(res1$per_incident$Y)
  )
  expect_equal(
    colnames(res1$expected$cost_per_inc),
    colnames(res1$per_incident$cost)
  )
  expect_equal(
    colnames(res1$expected$incidents),
    colnames(res1$annual$incidents)
  )
  expect_equal(
    colnames(res1$expected$cost_annual),
    colnames(res1$annual$cost)
  )
  expect_equal(
    res1$expected$cost_annual[, "Total"],
    rowSums(res1$expected$cost_annual[, 1:4]),
    tolerance = 1e-10
  )

  # Global / hierarchical expected values match closed-form log-normal & cascade bounds
  hier_col <- "New setting (hierarchical)"
  expected_y_hier <- exp(3.2 + 0.5 * (0.15^2 + 0.6^2 + 0.5^2))
  expect_equal(
    unname(res1$expected$Y_per_inc[1, hier_col]),
    expected_y_hier,
    tolerance = 1e-10
  )
  expect_true(all(res1$expected$LTBI_per_inc[, hier_col] <= res1$expected$SCR_per_inc[, hier_col]))
  expect_true(all(res1$expected$SCR_per_inc[, hier_col] <= res1$expected$Y_per_inc[, hier_col]))
  expect_true(all(res1$expected$cost_per_inc[, hier_col] > 0))
  expect_true(all(res1$expected$cost_annual[, hier_col] > 0))
})

test_that("compound annual PPV has lower variance than naive inc_new * single_incident product", {
  # With multiple incidents per year and high OLRE heterogeneity, summing N
  # independent incidents reduces variance relative to multiplying N by 1 draw.
  syn <- make_synthetic_olre_draws(
    n_draws = 2500L,
    mu_inc = 2.0,
    sigma_b = 0.2,
    sigma_obs = 1.0,
    include_rep = FALSE
  )

  res <- simulate_posterior_predictive(syn, seed = 42L)

  naive_prod <- res$annual$incidents[, "Education"] *
    res$per_incident$cost[, "Education"]
  compound_cost <- res$annual$cost[, "Education"]

  # Same order of magnitude in expectation, strictly smaller SD under compound sum
  expect_lt(stats::sd(compound_cost), stats::sd(naive_prod))
})

test_that("hierarchical new setting has wider log-scale spread than known settings when sigma_b > 0", {
  syn <- make_synthetic_olre_draws(
    n_draws = 3000L,
    sigma_b = 1.0,
    sigma_obs = 0.2,
    include_rep = FALSE
  )

  res <- simulate_posterior_predictive(syn, seed = 99L)
  sd_known <- max(vapply(
    1:5,
    function(j) stats::sd(log1p(res$per_incident$Y[, j])),
    numeric(1)
  ))
  sd_hier <- stats::sd(log1p(res$per_incident$Y[, "New setting (hierarchical)"]))

  expect_gt(sd_hier, sd_known)
})

test_that("summarize_ppv returns well-formed quantiles and valid exceedance probabilities", {
  syn <- make_synthetic_olre_draws(n_draws = 300L)
  stan_data <- syn$.stan_data
  syn$.stan_data <- NULL

  res <- simulate_posterior_predictive(syn, stan_data = stan_data, seed = 7L)
  s <- summarize_ppv(res)

  expect_named(
    s,
    c("per_incident", "annual", "exceedance_per_incident", "exceedance_annual")
  )

  for (df in list(s$per_incident, s$annual)) {
    expect_true(all(df$q025 <= df$q25))
    expect_true(all(df$q25 <= df$median))
    expect_true(all(df$median <= df$q75))
    expect_true(all(df$q75 <= df$q90))
    expect_true(all(df$q90 <= df$q95))
    expect_true(all(df$q95 <= df$q975))
    expect_equal(df$iqr, df$q75 - df$q25, tolerance = 1e-12)
  }

  # Hospital has NA cost exceedance but valid epidemiological exceedance
  hosp_inc <- s$exceedance_per_incident[
    s$exceedance_per_incident$setting == "Hospital/clinic/care centre",
    ,
    drop = FALSE
  ]
  expect_true(is.na(hosp_inc$cost_q90))
  expect_true(hosp_inc$prob_ltbi_ge1 >= 0 && hosp_inc$prob_ltbi_ge1 <= 1)

  # Non-hospital settings have valid probabilities in [0, 1]
  prob_cols_inc <- grep("^prob_", names(s$exceedance_per_incident), value = TRUE)
  for (col in prob_cols_inc) {
    vals <- stats::na.omit(s$exceedance_per_incident[[col]])
    expect_true(all(vals >= 0 & vals <= 1))
  }

  prob_cols_ann <- grep("^prob_", names(s$exceedance_annual), value = TRUE)
  expect_true(all(
    c(
      "prob_annual_cost_gt50000",
      "prob_annual_cost_gt100000",
      "prob_annual_cost_gt150000"
    ) %in%
      prob_cols_ann
  ))
  for (col in prob_cols_ann) {
    vals <- stats::na.omit(s$exceedance_annual[[col]])
    expect_true(all(vals >= 0 & vals <= 1))
  }
})
