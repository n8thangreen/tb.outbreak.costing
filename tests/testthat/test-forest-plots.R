# tests/testthat/test-forest-plots.R

test_that("stan_forest_plot_comparison builds a ggplot with valid intervals and ordering", {
  set.seed(42L)
  n_draws <- 500L

  exp_mat <- cbind(
    Commercial = stats::rnorm(n_draws, 20, 2),
    Education = stats::rnorm(n_draws, 70, 5),
    `Factory/workplace` = stats::rnorm(n_draws, 35, 3),
    `New setting (hierarchical)` = stats::rnorm(n_draws, 40, 8)
  )
  pred_mat <- cbind(
    Commercial = stats::rgamma(n_draws, shape = 2, scale = 10),
    Education = stats::rgamma(n_draws, shape = 2, scale = 35),
    `Factory/workplace` = stats::rgamma(n_draws, shape = 2, scale = 17.5),
    `New setting (hierarchical)` = stats::rgamma(n_draws, shape = 1.5, scale = 28)
  )

  p <- stan_forest_plot_comparison(
    expected_mat = exp_mat,
    predictive_mat = pred_mat,
    title = "Identified per Incident",
    x_label = "Contacts",
    point_stat = "median"
  )

  expect_s3_class(p, "ggplot")
  dat <- p$data

  expect_equal(nrow(dat), 8L)
  expect_setequal(
    as.character(unique(dat$Type)),
    c("Posterior Expected", "Posterior Predictive")
  )
  # Hierarchical row placed at top of y-axis (last level of reversed factor)
  expect_equal(
    tail(levels(dat$Setting), 1L),
    "New setting (hierarchical)"
  )
  expect_true(all(dat$l95 <= dat$l50))
  expect_true(all(dat$l50 <= dat$point))
  expect_true(all(dat$point <= dat$u50))
  expect_true(all(dat$u50 <= dat$u95))
})

test_that("stan_forest_plot_comparison add_total sums non-summary columns cleanly", {
  set.seed(101L)
  n_draws <- 400L
  exp_mat <- cbind(
    Commercial = rep(10, n_draws),
    Education = rep(30, n_draws),
    `New setting (hierarchical)` = rep(999, n_draws)
  )
  pred_mat <- cbind(
    Commercial = stats::rnorm(n_draws, 10, 2),
    Education = stats::rnorm(n_draws, 30, 5),
    `New setting (hierarchical)` = stats::rnorm(n_draws, 999, 50)
  )

  p <- stan_forest_plot_comparison(
    expected_mat = exp_mat,
    predictive_mat = pred_mat,
    add_total = TRUE,
    point_stat = "mean"
  )

  dat <- p$data
  tot_exp <- dat[dat$Setting == "Total" & dat$Type == "Posterior Expected", ]
  tot_pred <- dat[dat$Setting == "Total" & dat$Type == "Posterior Predictive", ]

  # Total sums Commercial + Education (40), excluding New setting (999)
  expect_equal(tot_exp$point, 40, tolerance = 1e-10)
  expect_equal(
    tot_pred$point,
    mean(pred_mat[, "Commercial"] + pred_mat[, "Education"]),
    tolerance = 1e-10
  )
  expect_equal(tail(levels(dat$Setting), 1L), "Total")
})

test_that("stan_forest_plot_comparison supports predictive-only rows and x_trans", {
  set.seed(7L)
  n_draws <- 200L
  exp_mat <- cbind(
    Commercial = stats::rlnorm(n_draws, 3, 0.2),
    Education = stats::rlnorm(n_draws, 4, 0.2)
  )
  pred_mat <- cbind(
    Commercial = stats::rlnorm(n_draws, 3, 0.8),
    Education = stats::rlnorm(n_draws, 4, 0.8),
    `New setting (hierarchical)` = stats::rlnorm(n_draws, 3.5, 1.0)
  )

  p <- stan_forest_plot_comparison(
    expected_mat = exp_mat,
    predictive_mat = pred_mat,
    x_trans = "pseudo_log",
    x_limits = c(0, 500)
  )

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 5L)
  # Ensure plot builds without error
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("stan_forest_plot_comparison point_stat = 'both' renders median and mean markers", {
  set.seed(11L)
  n_draws <- 300L
  exp_mat <- cbind(
    Commercial = stats::rlnorm(n_draws, 3, 0.1),
    Education = stats::rlnorm(n_draws, 4, 0.1)
  )
  pred_mat <- cbind(
    Commercial = stats::rlnorm(n_draws, 3, 0.9),
    Education = stats::rlnorm(n_draws, 4, 0.9)
  )

  p <- stan_forest_plot_comparison(
    expected_mat = exp_mat,
    predictive_mat = pred_mat,
    point_stat = "both"
  )

  expect_s3_class(p, "ggplot")
  expect_true(all(c("median", "mean") %in% names(p$data)))
  expect_true(all(p$data$mean >= p$data$median - 1e-6))
  expect_no_error(ggplot2::ggplot_build(p))
})
