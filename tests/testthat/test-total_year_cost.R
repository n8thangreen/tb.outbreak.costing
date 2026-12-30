# tests/testthat/test-total_year_cost.R

test_that("no incidents returns zero cost", {
  expect_equal(
    total_year_cost(
      inc_sample = 0,
      id_per_inc = 1,
      screen_per_inc = 0,
      ltbi_per_inc = 0
    ),
    0
  )
  expect_equal(
    total_year_cost(
      inc_sample = 0,
      id_per_inc = 1,
      screen_per_inc = 1,
      ltbi_per_inc = 0
    ),
    0
  )
  expect_equal(
    total_year_cost(
      inc_sample = 0,
      id_per_inc = 1,
      screen_per_inc = 1,
      ltbi_per_inc = 1
    ),
    0
  )
})

test_that("cascade ordering boundaries are enforced", {
  expect_error(
    total_year_cost(
      inc_sample = 1,
      id_per_inc = 0,
      screen_per_inc = 10,
      ltbi_per_inc = 0
    ),
    "can't have more screened than identified"
  )
  expect_error(
    total_year_cost(
      inc_sample = 1,
      id_per_inc = 1,
      screen_per_inc = 0,
      ltbi_per_inc = 10
    ),
    "can't have more ltbi than screened"
  )
})

test_that("vectorised cost wrapper matches scalar total_year_cost", {
  inc <- c(1, 2, 5)
  id <- c(20, 40, 80)
  scr <- c(15, 30, 60)
  ltbi <- c(1, 2, 4)

  expected <- mapply(total_year_cost, inc, id, scr, ltbi)
  expect_equal(vtotal_year_cost(inc, id, scr, ltbi), expected)
})

test_that("comparison with mean pop costs on local cleaned data", {
  data_path <- here::here("input_data/cleaned_data.csv")
  skip_if_not(file.exists(data_path), "cleaned_data.csv not available")

  dat <- utils::read.csv(data_path, check.names = FALSE)

  n_pop <- dat |>
    dplyr::group_by(.data$setting, .data$year) |>
    dplyr::summarise(
      id = mean(.data[["Total No identified"]], na.rm = TRUE),
      screen = mean(.data[["Total No Screened"]], na.rm = TRUE),
      ltbi = mean(.data$Latent, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::group_by(.data$setting) |>
    dplyr::summarise(
      id = mean(.data$id, na.rm = TRUE),
      screen = mean(.data$screen, na.rm = TRUE),
      ltbi = mean(.data$ltbi, na.rm = TRUE),
      .groups = "drop"
    )

  n_inc <- dat |>
    dplyr::group_by(.data$year) |>
    dplyr::count(.data$setting) |>
    dplyr::group_by(.data$setting) |>
    dplyr::summarise(inc = mean(.data$n, na.rm = TRUE), .groups = "drop")

  out <- vtotal_year_cost(n_inc$inc, n_pop$id, n_pop$screen, n_pop$ltbi)

  expect_type(out, "double")
  expect_length(out, 5)
  expect_true(all(out > 0))
})
