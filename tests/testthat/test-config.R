# tests/testthat/test-config.R

test_that("load_parameters returns a named list with derived hourly salaries", {
  params <- load_parameters()

  expect_type(params, "list")
  expect_true(all(
    c(
      "c_blood",
      "c_nurse_7_outside_yr",
      "c_nurse_7_outside_hr",
      "d_actual_hrs",
      "c_inc_meet_BIRM",
      "c_meeting_review_BIRM"
    ) %in%
      names(params)
  ))
  expect_equal(
    params$c_nurse_7_outside_hr,
    params$c_nurse_7_outside_yr / params$d_actual_hrs
  )
  expect_equal(params$c_blood, 36)
})

test_that("drop-in costs_file and salaries_file overrides work cleanly", {
  tmp_costs <- tempfile(fileext = ".csv")
  tmp_sal <- tempfile(fileext = ".csv")
  on.exit(unlink(c(tmp_costs, tmp_sal)), add = TRUE)

  costs_df <- utils::read.csv(
    system.file("extdata", "costs.csv", package = "tb.outbreak.costing"),
    stringsAsFactors = FALSE
  )
  costs_df$value[costs_df$parameter == "c_blood"] <- 50
  utils::write.csv(costs_df, tmp_costs, row.names = FALSE)

  sal_df <- utils::read.csv(
    system.file("extdata", "salaries.csv", package = "tb.outbreak.costing"),
    stringsAsFactors = FALSE
  )
  sal_df$value[sal_df$parameter == "c_nurse_7_outside_yr"] <- 50000
  utils::write.csv(sal_df, tmp_sal, row.names = FALSE)

  params <- load_parameters(costs_file = tmp_costs, salaries_file = tmp_sal)

  expect_equal(params$c_blood, 50)
  expect_equal(params$c_nurse_7_outside_yr, 50000)
  expect_equal(
    params$c_nurse_7_outside_hr,
    50000 / params$d_actual_hrs
  )
})

test_that("get_parameters_table returns combined metadata across categories", {
  tab <- get_parameters_table()

  expect_s3_class(tab, "data.frame")
  expect_setequal(unique(tab$category), c("operational", "salary", "cost"))
  expect_true(all(c("parameter", "value", "unit", "year", "source", "description") %in% names(tab)))
})

test_that("passing modified params list affects costing calculations without side effects", {
  base_params <- default_parameters()
  base_cost <- total_year_cost(1, 20, 15, 2, params = base_params)

  mod_params <- base_params
  mod_params$c_blood <- 100
  override_cost <- total_year_cost(1, 20, 15, 2, params = mod_params)

  expect_gt(override_cost, base_cost)
  # Default parameters remain completely unmodified
  expect_equal(default_parameters()$c_blood, 36)
})
