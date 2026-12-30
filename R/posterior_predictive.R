# R/posterior_predictive.R

# Internal helper: extract Stan OLRE posterior parameter draws from either a
# CmdStanMCMC object (via $draws()) or a plain named list of numeric vectors
# and matrices (for unit testing without CmdStanR).
extract_olre_draws <- function(fit) {
  scalar_vars <- c(
    "mu_inc",
    "sigma_a_inc",
    "sigma_b_inc",
    "mu",
    "sigma_a",
    "sigma_b",
    "sigma_obs",
    "mu_q",
    "sigma_a_q",
    "sigma_b_q",
    "sigma_obs_q",
    "mu_d",
    "sigma_a_d",
    "sigma_b_d",
    "sigma_obs_d"
  )
  matrix_vars <- c("b_inc", "b", "b_q", "b_d", "srate_inc")
  optional_vars <- c("Y_rep", "SCR_rep", "LTBI_rep")

  is_cmdstan <- (is.environment(fit) || is.list(fit)) &&
    !is.null(fit$draws) &&
    is.function(fit$draws)

  out <- list()

  if (is_cmdstan) {
    for (v in scalar_vars) {
      out[[v]] <- as.numeric(as.matrix(fit$draws(v, format = "draws_matrix")))
    }
    for (v in matrix_vars) {
      out[[v]] <- as.matrix(fit$draws(v, format = "draws_matrix"))
    }
    for (v in optional_vars) {
      val <- tryCatch(
        as.matrix(fit$draws(v, format = "draws_matrix")),
        error = function(e) NULL
      )
      if (!is.null(val)) {
        out[[v]] <- val
      }
    }
    return(out)
  }

  if (!is.list(fit)) {
    stop(
      "`fit` must be a CmdStanMCMC object or a named list of posterior draws.",
      call. = FALSE
    )
  }

  required <- c(scalar_vars, matrix_vars)
  missing_vars <- setdiff(required, names(fit))
  if (length(missing_vars) > 0) {
    stop(
      "Posterior draws object missing required variables: ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }

  for (v in scalar_vars) {
    out[[v]] <- as.numeric(fit[[v]])
  }
  for (v in matrix_vars) {
    out[[v]] <- as.matrix(fit[[v]])
  }
  for (v in optional_vars) {
    if (!is.null(fit[[v]])) {
      out[[v]] <- as.matrix(fit[[v]])
    }
  }

  out
}

# Internal helper: fast pure-vectorized single-incident cost evaluator matching
# total_year_cost(inc_sample = 1, ...) to floating-point precision across large
# vectors of simulated compound-annual incidents.
cost_incidents_vec <- function(
  n_id,
  n_screen,
  n_latent,
  p_onsite_ra,
  p_second_visit_given_phone,
  p_screen_incid_val,
  p_onsite_screen,
  p_extended_screen,
  ext_round_share = get_param("p_ext_round_share"),
  phleb_thresh = 25
) {
  if (any(n_id < n_screen)) {
    stop("can't have more screened than identified", call. = FALSE)
  }
  if (any(n_screen < n_latent)) {
    stop("can't have more ltbi than screened", call. = FALSE)
  }
  if (
    any(p_onsite_ra < 0 | p_onsite_ra > 1) ||
      any(p_second_visit_given_phone < 0 | p_second_visit_given_phone > 1)
  ) {
    stop("RA probabilities must lie in [0, 1]", call. = FALSE)
  }
  if (any(p_second_visit_given_phone > p_onsite_ra + 1e-12)) {
    stop("p_second_visit_given_phone cannot exceed p_onsite_ra", call. = FALSE)
  }
  if (any(p_extended_screen < 0 | p_extended_screen > 1)) {
    stop("p_extended_screen must lie in [0, 1]", call. = FALSE)
  }
  if (any(ext_round_share < 0 | ext_round_share > 1)) {
    stop("ext_round_share must lie in [0, 1]", call. = FALSE)
  }

  p_phone_branch <- ifelse(
    p_second_visit_given_phone >= 1,
    0,
    pmax(0, (1 - p_onsite_ra) / (1 - p_second_visit_given_phone))
  )

  ra_cost <- c_inc_meet_BIRM +
    c_phoneRA_BIRM() +
    p_phone_branch * c_phoneRA_full_BIRM() +
    p_onsite_ra * c_siteRA_BIRM()

  fup_cost <- CFUP(n_latent)

  invite_cost <- ra_cost +
    CINVITE_SCREEN(n_id, n_screen) +
    fup_cost +
    (1 + p_extended_screen) * c_meeting_review_BIRM

  site_screen_vec <- function(id_v, scr_v) {
    ifelse(
      scr_v > phleb_thresh,
      CSITE_SCREEN_PHLEB(id_v, scr_v),
      CSITE_SCREEN_NURSE(id_v, scr_v)
    )
  }

  cost_single <- site_screen_vec(n_id, n_screen) + c_meeting_review_BIRM

  r1_share <- 1 - ext_round_share
  cost_extended <- ifelse(
    p_extended_screen > 0,
    site_screen_vec(r1_share * n_id, r1_share * n_screen) +
      CINVITE_SCREEN(ext_round_share * n_id, ext_round_share * n_screen) +
      2 * c_meeting_review_BIRM,
    cost_single
  )

  site_cost <- ra_cost +
    (1 - p_extended_screen) * cost_single +
    p_extended_screen * cost_extended +
    fup_cost

  screen_cost <- invite_cost * (1 - p_onsite_screen) +
    site_cost * p_onsite_screen

  odds_adv <- (1 - p_screen_incid_val) / p_screen_incid_val

  screen_cost + odds_adv * PATH_INFORM(n_id)
}

# Internal helper: numerical expectation E[plogis(mu + sd * Z)], Z ~ N(0, 1),
# via deterministic stratified normal quantiles.
marginal_inv_logit <- function(mu, sd, n_nodes = 51L) {
  z <- stats::qnorm((seq_len(n_nodes) - 0.5) / n_nodes)
  rowMeans(stats::plogis(mu + outer(sd, z)))
}

# Internal helper: draw one column index per row given a row-wise weight matrix
sample_row_index <- function(weight_mat) {
  row_sums <- rowSums(weight_mat)
  probs <- weight_mat / row_sums
  u <- stats::runif(nrow(probs))
  cum_p <- t(apply(probs, 1, cumsum))
  if (!is.matrix(cum_p)) {
    cum_p <- matrix(cum_p, nrow = nrow(probs), ncol = ncol(probs))
  }
  cum_p[, ncol(cum_p)] <- 1
  idx <- rowSums(cum_p < u) + 1L
  pmin(idx, ncol(probs))
}

# Internal helper: simulate compound annual sums for one setting (or
# hierarchical new setting) over all MCMC draws in vectorized form.
simulate_compound_setting_year <- function(
  draws,
  a_inc_new,
  a_new,
  a_q_new,
  a_d_new,
  b_inc_j,
  b_j,
  b_q_j,
  b_d_j,
  pw = NULL,
  log_rate_cap = 10.0
) {
  n_draws <- length(draws$mu)
  log_inc_rate <- pmin(draws$mu_inc + a_inc_new + b_inc_j, log_rate_cap)
  inc_n <- stats::rpois(n_draws, exp(log_inc_rate))

  y_ann <- numeric(n_draws)
  scr_ann <- numeric(n_draws)
  ltbi_ann <- numeric(n_draws)
  cost_ann <- if (!is.null(pw)) numeric(n_draws) else NULL

  n_tot <- sum(inc_n)
  if (n_tot > 0L) {
    draw_idx <- rep.int(seq_len(n_draws), times = inc_n)

    log_lam <- pmin(
      draws$mu[draw_idx] +
        a_new[draw_idx] +
        b_j[draw_idx] +
        stats::rnorm(n_tot, 0, draws$sigma_obs[draw_idx]),
      log_rate_cap
    )
    lq <- draws$mu_q[draw_idx] +
      a_q_new[draw_idx] +
      b_q_j[draw_idx] +
      stats::rnorm(n_tot, 0, draws$sigma_obs_q[draw_idx])
    ld <- draws$mu_d[draw_idx] +
      a_d_new[draw_idx] +
      b_d_j[draw_idx] +
      stats::rnorm(n_tot, 0, draws$sigma_obs_d[draw_idx])

    y_k <- stats::rpois(n_tot, exp(log_lam))
    scr_k <- stats::rbinom(n_tot, y_k, stats::plogis(lq))
    ltbi_k <- stats::rbinom(n_tot, scr_k, stats::plogis(ld))

    agg_counts <- rowsum(
      cbind(y_k, scr_k, ltbi_k),
      group = draw_idx,
      reorder = FALSE
    )
    active_draws <- as.integer(rownames(agg_counts))
    y_ann[active_draws] <- agg_counts[, 1]
    scr_ann[active_draws] <- agg_counts[, 2]
    ltbi_ann[active_draws] <- agg_counts[, 3]

    if (!is.null(pw)) {
      cost_k <- cost_incidents_vec(
        n_id = y_k,
        n_screen = scr_k,
        n_latent = ltbi_k,
        p_onsite_ra = pw$p_onsite_ra[draw_idx],
        p_second_visit_given_phone = pw$p_second_visit_given_phone[draw_idx],
        p_screen_incid_val = pw$p_screen_incid[draw_idx],
        p_onsite_screen = pw$p_onsite_screen[draw_idx],
        p_extended_screen = pw$p_extended_screen[draw_idx]
      )
      agg_cost <- rowsum(cost_k, group = draw_idx, reorder = FALSE)
      cost_ann[as.integer(rownames(agg_cost))] <- agg_cost[, 1]
    }
  }

  list(
    incidents = inc_n,
    Y = y_ann,
    SCR = scr_ann,
    LTBI = ltbi_ann,
    cost = cost_ann
  )
}

#' Simulate posterior predictive distributions for future TB outbreaks
#'
#' Generates out-of-sample posterior predictive draws directly from the fitted
#' Stan OLRE model across both **single future incident** and **compound future
#' year** horizons, at three structural levels:
#' 1. **Per setting**: each observed setting (5 epidemiological settings; 4
#'    non-hospital TB-Service-costed settings).
#' 2. **Service-wide pooled / Total**: incidence-weighted mixture across
#'    settings (`"Overall (any incident)"`) for single incidents, and summed
#'    workload/budget across settings (`"Total"`) within a shared future year
#'    for annual totals.
#' 3. **Hierarchical new/unspecified setting**: draws fresh setting-level
#'    random effects from the fitted hierarchical priors
#'    (\eqn{b_{\mathrm{new}} \sim \mathcal{N}(0, \sigma_b)}) and pairs them
#'    with the linear-pool pathway distribution (`"Other"`).
#'
#' Compound annual totals simulate \eqn{N_j^{\mathrm{new}}} independent
#' incidents per future year (sharing that year's random effects) rather than
#' multiplying incident counts by a single simulated outbreak size.
#'
#' @param fit A `CmdStanMCMC` object (e.g. from `output_data/stan_fit.rds`) or
#'   a named list of posterior draw vectors/matrices containing the OLRE model
#'   parameters.
#' @param stan_data Optional list containing Stan input data (specifically
#'   `S`, the integer setting index per observed incident). When supplied
#'   together with `Y_rep`, `SCR_rep`, and `LTBI_rep` in `fit`, matching
#'   posterior expected (marginal) draw matrices are also computed.
#' @param setting_labels Character vector of setting names in Stan index order.
#' @param cost_setting_idx Integer vector of setting indices included in TB
#'   Service costing (default `c(1L, 2L, 3L, 5L)`, excluding
#'   `"Hospital/clinic/care centre"`).
#' @param pathway_probs Optional data frame from [load_pathway_probs()].
#' @param log_rate_cap Upper cap applied to log-Poisson rates before calling
#'   `stats::rpois()` (default `10.0`, matching `olre_tb_intensities.stan`).
#' @param seed Optional integer random seed for reproducible simulation.
#'
#' @return An S3 list of class `"tb_ppv_results"` with components:
#'   - `per_incident`: list of draw matrices (`Y`, `SCR`, `LTBI`, `cost`).
#'   - `annual`: list of draw matrices (`incidents`, `Y`, `SCR`, `LTBI`,
#'     `cost`).
#'   - `expected`: list of posterior expected (marginal) matrices when
#'     available, otherwise `NULL`.
#'   - `pathway_draws`: list of sampled pathway probability data frames.
#'   - `meta`: simulation metadata including `setting_labels`,
#'     `cost_setting_labels`, `n_draws`, `seed`, and `prop_y_zero`.
#' @export
simulate_posterior_predictive <- function(
  fit,
  stan_data = NULL,
  setting_labels = c(
    "Commercial",
    "Education",
    "Factory/workplace",
    "Hospital/clinic/care centre",
    "Other"
  ),
  cost_setting_idx = c(1L, 2L, 3L, 5L),
  pathway_probs = NULL,
  log_rate_cap = 10.0,
  seed = 2026L
) {
  if (!is.null(seed)) {
    set.seed(seed)
  }

  draws <- extract_olre_draws(fit)
  n_draws <- length(draws$mu)
  n_settings <- ncol(draws$b)

  if (length(setting_labels) != n_settings) {
    stop(
      "`setting_labels` length (",
      length(setting_labels),
      ") must match number of settings in `fit` (",
      n_settings,
      ").",
      call. = FALSE
    )
  }

  if (
    length(cost_setting_idx) == 0L ||
      any(cost_setting_idx < 1L | cost_setting_idx > n_settings)
  ) {
    stop("`cost_setting_idx` contains out-of-range indices.", call. = FALSE)
  }

  if (is.null(pathway_probs)) {
    pathway_probs <- load_pathway_probs()
  }

  cost_setting_labels <- setting_labels[cost_setting_idx]
  n_cost_settings <- length(cost_setting_idx)

  hier_label <- "New setting (hierarchical)"
  overall_label <- "Overall (any incident)"
  total_label <- "Total"

  # 1. Sample elicited pathway probabilities per costed setting + hierarchical
  pathway_draws <- vector("list", n_cost_settings + 1L)
  names(pathway_draws) <- c(cost_setting_labels, hier_label)

  for (k in seq_len(n_cost_settings)) {
    pathway_draws[[k]] <- sample_pathway_probs(
      setting = cost_setting_labels[k],
      n = n_draws,
      pathway_probs = pathway_probs
    )
  }
  pathway_draws[[hier_label]] <- sample_pathway_probs(
    setting = "Other",
    n = n_draws,
    pathway_probs = pathway_probs
  )

  # 2. Draw shared future-year random effects and hierarchical new-setting REs
  a_inc_new <- stats::rnorm(n_draws, 0, draws$sigma_a_inc)
  a_new <- stats::rnorm(n_draws, 0, draws$sigma_a)
  a_q_new <- stats::rnorm(n_draws, 0, draws$sigma_a_q)
  a_d_new <- stats::rnorm(n_draws, 0, draws$sigma_a_d)

  b_inc_hier <- stats::rnorm(n_draws, 0, draws$sigma_b_inc)
  b_hier <- stats::rnorm(n_draws, 0, draws$sigma_b)
  b_q_hier <- stats::rnorm(n_draws, 0, draws$sigma_b_q)
  b_d_hier <- stats::rnorm(n_draws, 0, draws$sigma_b_d)

  # 3. Single future incident PPV (per setting + overall + hierarchical)
  epi_inc_cols <- c(setting_labels, overall_label, hier_label)
  cost_inc_cols <- c(cost_setting_labels, overall_label, hier_label)

  y_inc <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_inc_cols))
  scr_inc <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_inc_cols))
  ltbi_inc <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_inc_cols))
  cost_inc <- matrix(NA_real_, nrow = n_draws, ncol = length(cost_inc_cols))

  colnames(y_inc) <- epi_inc_cols
  colnames(scr_inc) <- epi_inc_cols
  colnames(ltbi_inc) <- epi_inc_cols
  colnames(cost_inc) <- cost_inc_cols

  draw_single_cascade <- function(b_j, b_q_j, b_d_j) {
    log_lam <- pmin(
      draws$mu + a_new + b_j + stats::rnorm(n_draws, 0, draws$sigma_obs),
      log_rate_cap
    )
    lq <- draws$mu_q +
      a_q_new +
      b_q_j +
      stats::rnorm(n_draws, 0, draws$sigma_obs_q)
    ld <- draws$mu_d +
      a_d_new +
      b_d_j +
      stats::rnorm(n_draws, 0, draws$sigma_obs_d)

    y_v <- stats::rpois(n_draws, exp(log_lam))
    scr_v <- stats::rbinom(n_draws, y_v, stats::plogis(lq))
    ltbi_v <- stats::rbinom(n_draws, scr_v, stats::plogis(ld))
    list(Y = y_v, SCR = scr_v, LTBI = ltbi_v)
  }

  for (j in seq_len(n_settings)) {
    sim_j <- draw_single_cascade(draws$b[, j], draws$b_q[, j], draws$b_d[, j])
    y_inc[, j] <- sim_j$Y
    scr_inc[, j] <- sim_j$SCR
    ltbi_inc[, j] <- sim_j$LTBI
  }

  sim_hier <- draw_single_cascade(b_hier, b_q_hier, b_d_hier)
  y_inc[, hier_label] <- sim_hier$Y
  scr_inc[, hier_label] <- sim_hier$SCR
  ltbi_inc[, hier_label] <- sim_hier$LTBI

  for (k in seq_len(n_cost_settings)) {
    j <- cost_setting_idx[k]
    pw <- pathway_draws[[k]]
    cost_inc[, k] <- cost_incidents_vec(
      n_id = y_inc[, j],
      n_screen = scr_inc[, j],
      n_latent = ltbi_inc[, j],
      p_onsite_ra = pw$p_onsite_ra,
      p_second_visit_given_phone = pw$p_second_visit_given_phone,
      p_screen_incid_val = pw$p_screen_incid,
      p_onsite_screen = pw$p_onsite_screen,
      p_extended_screen = pw$p_extended_screen
    )
  }

  pw_hier <- pathway_draws[[hier_label]]
  cost_inc[, hier_label] <- cost_incidents_vec(
    n_id = y_inc[, hier_label],
    n_screen = scr_inc[, hier_label],
    n_latent = ltbi_inc[, hier_label],
    p_onsite_ra = pw_hier$p_onsite_ra,
    p_second_visit_given_phone = pw_hier$p_second_visit_given_phone,
    p_screen_incid_val = pw_hier$p_screen_incid,
    p_onsite_screen = pw_hier$p_onsite_screen,
    p_extended_screen = pw_hier$p_extended_screen
  )

  # Incidence-weighted Overall (any incident) mixture
  row_seq <- seq_len(n_draws)
  epi_pick <- sample_row_index(draws$srate_inc)
  y_inc[, overall_label] <- y_inc[cbind(row_seq, epi_pick)]
  scr_inc[, overall_label] <- scr_inc[cbind(row_seq, epi_pick)]
  ltbi_inc[, overall_label] <- ltbi_inc[cbind(row_seq, epi_pick)]

  cost_pick <- sample_row_index(draws$srate_inc[, cost_setting_idx, drop = FALSE])
  cost_inc[, overall_label] <- cost_inc[cbind(row_seq, cost_pick)]

  # 4. Compound annual PPV (per setting + Total + hierarchical)
  epi_ann_cols <- c(setting_labels, total_label, hier_label)
  cost_ann_cols <- c(cost_setting_labels, total_label, hier_label)

  inc_ann <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_ann_cols))
  y_ann <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_ann_cols))
  scr_ann <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_ann_cols))
  ltbi_ann <- matrix(NA_real_, nrow = n_draws, ncol = length(epi_ann_cols))
  cost_ann <- matrix(NA_real_, nrow = n_draws, ncol = length(cost_ann_cols))

  colnames(inc_ann) <- epi_ann_cols
  colnames(y_ann) <- epi_ann_cols
  colnames(scr_ann) <- epi_ann_cols
  colnames(ltbi_ann) <- epi_ann_cols
  colnames(cost_ann) <- cost_ann_cols

  for (j in seq_len(n_settings)) {
    cost_k <- match(j, cost_setting_idx)
    pw_j <- if (!is.na(cost_k)) pathway_draws[[cost_k]] else NULL

    ann_j <- simulate_compound_setting_year(
      draws = draws,
      a_inc_new = a_inc_new,
      a_new = a_new,
      a_q_new = a_q_new,
      a_d_new = a_d_new,
      b_inc_j = draws$b_inc[, j],
      b_j = draws$b[, j],
      b_q_j = draws$b_q[, j],
      b_d_j = draws$b_d[, j],
      pw = pw_j,
      log_rate_cap = log_rate_cap
    )

    inc_ann[, j] <- ann_j$incidents
    y_ann[, j] <- ann_j$Y
    scr_ann[, j] <- ann_j$SCR
    ltbi_ann[, j] <- ann_j$LTBI
    if (!is.na(cost_k)) {
      cost_ann[, cost_k] <- ann_j$cost
    }
  }

  ann_hier <- simulate_compound_setting_year(
    draws = draws,
    a_inc_new = a_inc_new,
    a_new = a_new,
    a_q_new = a_q_new,
    a_d_new = a_d_new,
    b_inc_j = b_inc_hier,
    b_j = b_hier,
    b_q_j = b_q_hier,
    b_d_j = b_d_hier,
    pw = pw_hier,
    log_rate_cap = log_rate_cap
  )

  inc_ann[, hier_label] <- ann_hier$incidents
  y_ann[, hier_label] <- ann_hier$Y
  scr_ann[, hier_label] <- ann_hier$SCR
  ltbi_ann[, hier_label] <- ann_hier$LTBI
  cost_ann[, hier_label] <- ann_hier$cost

  # Service-wide annual Totals (all settings for epi; non-hospital for cost)
  inc_ann[, total_label] <- rowSums(inc_ann[, seq_len(n_settings), drop = FALSE])
  y_ann[, total_label] <- rowSums(y_ann[, seq_len(n_settings), drop = FALSE])
  scr_ann[, total_label] <- rowSums(scr_ann[, seq_len(n_settings), drop = FALSE])
  ltbi_ann[, total_label] <- rowSums(ltbi_ann[, seq_len(n_settings), drop = FALSE])
  cost_ann[, total_label] <- rowSums(
    cost_ann[, seq_len(n_cost_settings), drop = FALSE]
  )

  # 5. Optional posterior expected (marginal) matrices for comparison plots
  expected <- NULL
  has_rep <- !is.null(stan_data) &&
    !is.null(stan_data$S) &&
    !is.null(draws$Y_rep) &&
    !is.null(draws$SCR_rep) &&
    !is.null(draws$LTBI_rep)

  if (has_rep) {
    exp_y_inc <- matrix(NA_real_, nrow = n_draws, ncol = n_settings + 2L)
    exp_scr_inc <- matrix(NA_real_, nrow = n_draws, ncol = n_settings + 2L)
    exp_ltbi_inc <- matrix(NA_real_, nrow = n_draws, ncol = n_settings + 2L)
    colnames(exp_y_inc) <- c(setting_labels, overall_label, hier_label)
    colnames(exp_scr_inc) <- c(setting_labels, overall_label, hier_label)
    colnames(exp_ltbi_inc) <- c(setting_labels, overall_label, hier_label)

    for (j in seq_len(n_settings)) {
      cols_j <- which(stan_data$S == j)
      exp_y_inc[, j] <- rowMeans(draws$Y_rep[, cols_j, drop = FALSE])
      exp_scr_inc[, j] <- rowMeans(draws$SCR_rep[, cols_j, drop = FALSE])
      exp_ltbi_inc[, j] <- rowMeans(draws$LTBI_rep[, cols_j, drop = FALSE])
    }

    w_epi <- draws$srate_inc / rowSums(draws$srate_inc)
    exp_y_inc[, overall_label] <- rowSums(
      w_epi * exp_y_inc[, seq_len(n_settings), drop = FALSE]
    )
    exp_scr_inc[, overall_label] <- rowSums(
      w_epi * exp_scr_inc[, seq_len(n_settings), drop = FALSE]
    )
    exp_ltbi_inc[, overall_label] <- rowSums(
      w_epi * exp_ltbi_inc[, seq_len(n_settings), drop = FALSE]
    )

    # Global / hierarchical new-setting marginal expectations
    sd_y_tot <- sqrt(draws$sigma_a^2 + draws$sigma_b^2 + draws$sigma_obs^2)
    sd_q_tot <- sqrt(
      draws$sigma_a_q^2 + draws$sigma_b_q^2 + draws$sigma_obs_q^2
    )
    sd_d_tot <- sqrt(
      draws$sigma_a_d^2 + draws$sigma_b_d^2 + draws$sigma_obs_d^2
    )

    exp_y_hier <- exp(pmin(draws$mu + 0.5 * sd_y_tot^2, log_rate_cap))
    p_scr_hier <- marginal_inv_logit(draws$mu_q, sd_q_tot)
    p_ltbi_hier <- marginal_inv_logit(draws$mu_d, sd_d_tot)
    exp_scr_hier <- exp_y_hier * p_scr_hier
    exp_ltbi_hier <- exp_scr_hier * p_ltbi_hier

    exp_y_inc[, hier_label] <- exp_y_hier
    exp_scr_inc[, hier_label] <- exp_scr_hier
    exp_ltbi_inc[, hier_label] <- exp_ltbi_hier

    exp_inc_hier <- exp(pmin(
      draws$mu_inc + 0.5 * (draws$sigma_a_inc^2 + draws$sigma_b_inc^2),
      log_rate_cap
    ))

    exp_inc_ann <- cbind(draws$srate_inc, rowSums(draws$srate_inc), exp_inc_hier)
    colnames(exp_inc_ann) <- c(setting_labels, total_label, hier_label)

    exp_y_ann_set <- draws$srate_inc * exp_y_inc[, seq_len(n_settings), drop = FALSE]
    exp_scr_ann_set <- draws$srate_inc * exp_scr_inc[, seq_len(n_settings), drop = FALSE]
    exp_ltbi_ann_set <- draws$srate_inc * exp_ltbi_inc[, seq_len(n_settings), drop = FALSE]

    exp_y_ann <- cbind(
      exp_y_ann_set,
      rowSums(exp_y_ann_set),
      exp_inc_hier * exp_y_hier
    )
    exp_scr_ann <- cbind(
      exp_scr_ann_set,
      rowSums(exp_scr_ann_set),
      exp_inc_hier * exp_scr_hier
    )
    exp_ltbi_ann <- cbind(
      exp_ltbi_ann_set,
      rowSums(exp_ltbi_ann_set),
      exp_inc_hier * exp_ltbi_hier
    )
    colnames(exp_y_ann) <- c(setting_labels, total_label, hier_label)
    colnames(exp_scr_ann) <- c(setting_labels, total_label, hier_label)
    colnames(exp_ltbi_ann) <- c(setting_labels, total_label, hier_label)

    exp_cost_inc <- matrix(NA_real_, nrow = n_draws, ncol = n_cost_settings + 2L)
    exp_cost_ann <- matrix(NA_real_, nrow = n_draws, ncol = n_cost_settings + 2L)
    colnames(exp_cost_inc) <- c(cost_setting_labels, overall_label, hier_label)
    colnames(exp_cost_ann) <- c(cost_setting_labels, total_label, hier_label)

    for (k in seq_len(n_cost_settings)) {
      j <- cost_setting_idx[k]
      pw <- pathway_draws[[k]]
      exp_cost_inc[, k] <- cost_incidents_vec(
        n_id = exp_y_inc[, j],
        n_screen = exp_scr_inc[, j],
        n_latent = exp_ltbi_inc[, j],
        p_onsite_ra = pw$p_onsite_ra,
        p_second_visit_given_phone = pw$p_second_visit_given_phone,
        p_screen_incid_val = pw$p_screen_incid,
        p_onsite_screen = pw$p_onsite_screen,
        p_extended_screen = pw$p_extended_screen
      )
      exp_cost_ann[, k] <- draws$srate_inc[, j] * exp_cost_inc[, k]
    }

    srate_cost <- draws$srate_inc[, cost_setting_idx, drop = FALSE]
    w_cost <- srate_cost / rowSums(srate_cost)
    exp_cost_inc[, overall_label] <- rowSums(
      w_cost * exp_cost_inc[, seq_len(n_cost_settings), drop = FALSE]
    )
    exp_cost_ann[, total_label] <- rowSums(
      exp_cost_ann[, seq_len(n_cost_settings), drop = FALSE]
    )

    exp_cost_inc[, hier_label] <- cost_incidents_vec(
      n_id = exp_y_hier,
      n_screen = exp_scr_hier,
      n_latent = exp_ltbi_hier,
      p_onsite_ra = pw_hier$p_onsite_ra,
      p_second_visit_given_phone = pw_hier$p_second_visit_given_phone,
      p_screen_incid_val = pw_hier$p_screen_incid,
      p_onsite_screen = pw_hier$p_onsite_screen,
      p_extended_screen = pw_hier$p_extended_screen
    )
    exp_cost_ann[, hier_label] <- exp_inc_hier * exp_cost_inc[, hier_label]

    expected <- list(
      incidents = exp_inc_ann,
      Y_per_inc = exp_y_inc,
      SCR_per_inc = exp_scr_inc,
      LTBI_per_inc = exp_ltbi_inc,
      Y_annual = exp_y_ann,
      SCR_annual = exp_scr_ann,
      LTBI_annual = exp_ltbi_ann,
      cost_per_inc = exp_cost_inc,
      cost_annual = exp_cost_ann
    )
  }

  prop_y_zero <- colMeans(y_inc == 0)

  structure(
    list(
      per_incident = list(
        Y = y_inc,
        SCR = scr_inc,
        LTBI = ltbi_inc,
        cost = cost_inc
      ),
      annual = list(
        incidents = inc_ann,
        Y = y_ann,
        SCR = scr_ann,
        LTBI = ltbi_ann,
        cost = cost_ann
      ),
      expected = expected,
      pathway_draws = pathway_draws,
      meta = list(
        setting_labels = setting_labels,
        cost_setting_idx = cost_setting_idx,
        cost_setting_labels = cost_setting_labels,
        n_draws = n_draws,
        seed = seed,
        log_rate_cap = log_rate_cap,
        prop_y_zero = prop_y_zero
      )
    ),
    class = "tb_ppv_results"
  )
}

# Internal helper: summarize a draws x settings matrix into a tidy data frame
summarize_draw_matrix <- function(mat, horizon, metric) {
  settings <- colnames(mat)
  q_probs <- c(0.025, 0.25, 0.50, 0.75, 0.90, 0.95, 0.975)

  rows <- lapply(seq_len(ncol(mat)), function(j) {
    x <- mat[, j]
    qs <- stats::quantile(x, probs = q_probs, na.rm = TRUE, names = FALSE)
    data.frame(
      horizon = horizon,
      metric = metric,
      setting = settings[j],
      mean = mean(x, na.rm = TRUE),
      sd = stats::sd(x, na.rm = TRUE),
      median = qs[3],
      q25 = qs[2],
      q75 = qs[4],
      iqr = qs[4] - qs[2],
      q025 = qs[1],
      q975 = qs[7],
      q90 = qs[5],
      q95 = qs[6],
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}

#' Summarize posterior predictive distributions and tail risks
#'
#' Computes mean, SD, median, interquartile range (IQR), 95% prediction
#' intervals, upper contingency quantiles (90th/95th percentiles), and
#' threshold exceedance probabilities from a [simulate_posterior_predictive()]
#' result object.
#'
#' @param ppv_res An object of class `"tb_ppv_results"` returned by
#'   [simulate_posterior_predictive()].
#' @param inc_cost_thresholds Numeric vector of single-incident cost thresholds
#'   (GBP) for exceedance probabilities (default `c(5000, 10000, 20000)`).
#' @param annual_cost_thresholds Numeric vector of annual cost thresholds (GBP)
#'   for exceedance probabilities (default `c(50000, 100000, 150000)`).
#' @param outbreak_size_thresholds Numeric vector of single-incident identified
#'   contact count thresholds (default `c(50, 100)`).
#'
#' @return A list of four tidy data frames:
#'   - `per_incident`: per-incident summary statistics across metrics/settings.
#'   - `annual`: compound annual summary statistics across metrics/settings.
#'   - `exceedance_per_incident`: single-incident tail risk and exceedance
#'     probabilities.
#'   - `exceedance_annual`: annual budget tail risk and exceedance
#'     probabilities.
#' @export
summarize_ppv <- function(
  ppv_res,
  inc_cost_thresholds = c(5000, 10000, 20000),
  annual_cost_thresholds = c(50000, 100000, 150000),
  outbreak_size_thresholds = c(50, 100)
) {
  if (!inherits(ppv_res, "tb_ppv_results")) {
    stop(
      "`ppv_res` must be a 'tb_ppv_results' object from simulate_posterior_predictive().",
      call. = FALSE
    )
  }

  per_inc_df <- do.call(
    rbind,
    list(
      summarize_draw_matrix(ppv_res$per_incident$Y, "per_incident", "Y"),
      summarize_draw_matrix(ppv_res$per_incident$SCR, "per_incident", "SCR"),
      summarize_draw_matrix(ppv_res$per_incident$LTBI, "per_incident", "LTBI"),
      summarize_draw_matrix(ppv_res$per_incident$cost, "per_incident", "cost")
    )
  )
  rownames(per_inc_df) <- NULL

  annual_df <- do.call(
    rbind,
    list(
      summarize_draw_matrix(ppv_res$annual$incidents, "annual", "incidents"),
      summarize_draw_matrix(ppv_res$annual$Y, "annual", "Y"),
      summarize_draw_matrix(ppv_res$annual$SCR, "annual", "SCR"),
      summarize_draw_matrix(ppv_res$annual$LTBI, "annual", "LTBI"),
      summarize_draw_matrix(ppv_res$annual$cost, "annual", "cost")
    )
  )
  rownames(annual_df) <- NULL

  # Single-incident tail risk / exceedance table
  epi_inc_settings <- colnames(ppv_res$per_incident$Y)
  cost_inc_settings <- colnames(ppv_res$per_incident$cost)

  exc_inc_rows <- lapply(epi_inc_settings, function(st) {
    y_v <- ppv_res$per_incident$Y[, st]
    ltbi_v <- ppv_res$per_incident$LTBI[, st]

    row_list <- list(
      setting = st,
      prob_ltbi_ge1 = mean(ltbi_v >= 1, na.rm = TRUE)
    )
    for (thr in outbreak_size_thresholds) {
      thr_lbl <- format(thr, scientific = FALSE, trim = TRUE)
      row_list[[paste0("prob_y_ge", thr_lbl)]] <- mean(y_v >= thr, na.rm = TRUE)
    }

    has_cost <- st %in% cost_inc_settings
    if (has_cost) {
      c_v <- ppv_res$per_incident$cost[, st]
      c_qs <- stats::quantile(
        c_v,
        probs = c(0.75, 0.90, 0.95, 0.975),
        na.rm = TRUE,
        names = FALSE
      )
      row_list$cost_q75 <- c_qs[1]
      row_list$cost_q90 <- c_qs[2]
      row_list$cost_q95 <- c_qs[3]
      row_list$cost_q975 <- c_qs[4]
      for (thr in inc_cost_thresholds) {
        thr_lbl <- format(thr, scientific = FALSE, trim = TRUE)
        row_list[[paste0("prob_cost_gt", thr_lbl)]] <- mean(
          c_v > thr,
          na.rm = TRUE
        )
      }
    } else {
      row_list$cost_q75 <- NA_real_
      row_list$cost_q90 <- NA_real_
      row_list$cost_q95 <- NA_real_
      row_list$cost_q975 <- NA_real_
      for (thr in inc_cost_thresholds) {
        thr_lbl <- format(thr, scientific = FALSE, trim = TRUE)
        row_list[[paste0("prob_cost_gt", thr_lbl)]] <- NA_real_
      }
    }

    as.data.frame(row_list, stringsAsFactors = FALSE)
  })
  exc_inc_df <- do.call(rbind, exc_inc_rows)
  rownames(exc_inc_df) <- NULL

  # Annual tail risk / budget exceedance table
  epi_ann_settings <- colnames(ppv_res$annual$incidents)
  cost_ann_settings <- colnames(ppv_res$annual$cost)

  exc_ann_rows <- lapply(epi_ann_settings, function(st) {
    inc_v <- ppv_res$annual$incidents[, st]
    row_list <- list(
      setting = st,
      prob_zero_incidents = mean(inc_v == 0, na.rm = TRUE)
    )

    has_cost <- st %in% cost_ann_settings
    if (has_cost) {
      c_v <- ppv_res$annual$cost[, st]
      c_qs <- stats::quantile(
        c_v,
        probs = c(0.75, 0.90, 0.95, 0.975),
        na.rm = TRUE,
        names = FALSE
      )
      row_list$annual_cost_q75 <- c_qs[1]
      row_list$annual_cost_q90 <- c_qs[2]
      row_list$annual_cost_q95 <- c_qs[3]
      row_list$annual_cost_q975 <- c_qs[4]
      for (thr in annual_cost_thresholds) {
        thr_lbl <- format(thr, scientific = FALSE, trim = TRUE)
        row_list[[paste0("prob_annual_cost_gt", thr_lbl)]] <- mean(
          c_v > thr,
          na.rm = TRUE
        )
      }
    } else {
      row_list$annual_cost_q75 <- NA_real_
      row_list$annual_cost_q90 <- NA_real_
      row_list$annual_cost_q95 <- NA_real_
      row_list$annual_cost_q975 <- NA_real_
      for (thr in annual_cost_thresholds) {
        thr_lbl <- format(thr, scientific = FALSE, trim = TRUE)
        row_list[[paste0("prob_annual_cost_gt", thr_lbl)]] <- NA_real_
      }
    }

    as.data.frame(row_list, stringsAsFactors = FALSE)
  })
  exc_ann_df <- do.call(rbind, exc_ann_rows)
  rownames(exc_ann_df) <- NULL

  list(
    per_incident = per_inc_df,
    annual = annual_df,
    exceedance_per_incident = exc_inc_df,
    exceedance_annual = exc_ann_df
  )
}
