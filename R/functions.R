# R/functions.R
# General statistical and data-aggregation helper functions.
# (All TB incident costing pathway functions live in R/VBA_converted.R.)

# Method of moments beta distribution parameter estimation
MoM_beta <- function(xbar, vbar) {
  if (vbar == 0) {
    stop("zero variance not allowed", call. = FALSE)
  } else if (xbar * (1 - xbar) < vbar) {
    stop("mean or var inappropriate", call. = FALSE)
  } else {
    a <- xbar * (((xbar * (1 - xbar)) / vbar) - 1)
    b <- (1 - xbar) * (((xbar * (1 - xbar)) / vbar) - 1)
  }
  list(a = a, b = b)
}

# Method of moments gamma distribution parameter estimation
MoM_gamma <- function(mean, var) {
  stopifnot(var >= 0)
  stopifnot(mean >= 0)
  names(mean) <- NULL
  names(var) <- NULL

  list(shape = mean^2 / var, scale = var / mean)
}

# Summary statistics of individuals within each group (e.g. year and setting)
fn_by_group <- function(dat, fn, ...) {
  dat |>
    dplyr::group_by(...) |>
    dplyr::summarise(
      identified = fn(.data[["Total No identified"]], na.rm = TRUE),
      screen = fn(.data[["Total No Screened"]], na.rm = TRUE),
      latent = fn(.data[["Latent"]], na.rm = TRUE),
      incidents = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      p_screen = .data$screen / .data$identified,
      p_ltbi = .data$latent / .data$screen,
      id_per_inc = .data$identified / .data$incidents,
      screen_per_inc = .data$screen / .data$incidents,
      latent_per_inc = .data$latent / .data$incidents
    )
}

sum_by_group <- function(dat, ...) {
  fn_by_group(dat, fn = sum, ...)
}

mean_by_group <- function(dat, ...) {
  fn_by_group(dat, fn = mean, ...)
}

include_year_totals <- function(sample_dat) {
  totals <- sample_dat |>
    dplyr::group_by(.data$year) |>
    dplyr::summarise(dplyr::across(dplyr::everything(), sum), .groups = "drop")

  rbind.data.frame(sample_dat, totals) |>
    dplyr::arrange(.data$year)
}
