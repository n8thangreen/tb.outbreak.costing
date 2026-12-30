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

# Derived risk-assessment cost helpers (using ADJUSTED_SALARY consistently)

# Initial pre-RA phone triage cost (t_phone_preRA = 0.25 hr, all incidents)
c_phoneRA_BIRM <- function() {
  t_phone_preRA * ADJUSTED_SALARY(c_nurse_7_outside_hr, c_nurse_7_outside_yr)
}

# Full Phone Risk Assessment cost (t_phoneRA = 1.0 hr, Phone Assessment branch)
c_phoneRA_full_BIRM <- function() {
  t_phoneRA * ADJUSTED_SALARY(c_nurse_7_outside_hr, c_nurse_7_outside_yr)
}

# On-site Risk Assessment cost (2 nurses * t_siteRA + round-trip mileage)
c_siteRA_BIRM <- function() {
  2 * t_siteRA * ADJUSTED_SALARY(c_nurse_7_outside_hr, c_nurse_7_outside_yr) +
    2 * c_drive * d_site
}

# Expected Stage 1 (Initial Assessment) + Stage 2 (Incident Management Meeting) cost
# Matches flowchart-simplified.png:
#   P(Phone Assessment branch) = (1 - p_onsite_ra) / (1 - p_second_visit_given_phone)
#   P(On-Site Investigation)   = p_onsite_ra (marginal)
c_RA_BIRM <- function(
  p_onsite_ra = 1,
  p_second_visit_given_phone = 0
) {
  if (p_onsite_ra < 0 || p_onsite_ra > 1 ||
      p_second_visit_given_phone < 0 || p_second_visit_given_phone > 1) {
    stop("RA probabilities must lie in [0, 1]", call. = FALSE)
  }
  if (p_second_visit_given_phone > p_onsite_ra + 1e-12) {
    stop("p_second_visit_given_phone cannot exceed p_onsite_ra", call. = FALSE)
  }

  p_phone_branch <- if (p_second_visit_given_phone >= 1) {
    0
  } else {
    max(0, (1 - p_onsite_ra) / (1 - p_second_visit_given_phone))
  }

  c_inc_meet_BIRM +
    c_phoneRA_BIRM() +
    p_phone_branch * c_phoneRA_full_BIRM() +
    p_onsite_ra * c_siteRA_BIRM()
}
