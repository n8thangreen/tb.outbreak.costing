# tests/testthat/test-config.R

test_that("load_parameters loads modular CSVs and derives hourly salaries", {
  e <- new.env(parent = emptyenv())
  nms <- load_parameters(envir = e)

  expect_true(all(c("c_blood", "c_nurse_7_outside_yr", "c_nurse_7_outside_hr", "d_actual_hrs") %in% nms))
  expect_equal(
    get("c_nurse_7_outside_hr", envir = e),
    get("c_nurse_7_outside_yr", envir = e) / get("d_actual_hrs", envir = e)
  )
  expect_equal(get("c_blood", envir = e), 36)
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

  e <- new.env(parent = emptyenv())
  load_parameters(envir = e, costs_file = tmp_costs, salaries_file = tmp_sal)

  expect_equal(get("c_blood", envir = e), 50)
  expect_equal(get("c_nurse_7_outside_yr", envir = e), 50000)
  expect_equal(
    get("c_nurse_7_outside_hr", envir = e),
    50000 / get("d_actual_hrs", envir = e)
  )
})

test_that("get_parameters_table returns combined metadata across categories", {
  tab <- get_parameters_table()

  expect_s3_class(tab, "data.frame")
  expect_setequal(unique(tab$category), c("operational", "salary", "cost"))
  expect_true(all(c("parameter", "value", "unit", "year", "source", "description") %in% names(tab)))
})

test_that("global environment override affects costing calculations cleanly", {
  base_cost <- total_year_cost(1, 20, 15, 2)

  assign("c_blood", 100, envir = .GlobalEnv)
  on.exit(rm("c_blood", envir = .GlobalEnv), add = TRUE)

  override_cost <- total_year_cost(1, 20, 15, 2)
  expect_gt(override_cost, base_cost)
})
