# R/config.R

#' Package environment to store costing parameters
#' @export
pkg_env <- new.env(parent = emptyenv())

# Internal helper to resolve default extdata file paths
resolve_extdata_file <- function(filename, override = NULL) {
  if (!is.null(override)) {
    if (!file.exists(override)) {
      stop("Parameter CSV file not found at: ", override, call. = FALSE)
    }
    return(override)
  }

  path <- system.file("extdata", filename, package = "tb.outbreak.costing")
  if (path == "") {
    path <- here::here("inst", "extdata", filename)
  }
  if (!file.exists(path)) {
    stop("Default parameter CSV file not found at: ", path, call. = FALSE)
  }
  path
}

# Internal helper to read a parameter CSV and evaluate values
read_param_csv <- function(csv_path, eval_env, target_env) {
  params_df <- utils::read.csv(csv_path, stringsAsFactors = FALSE)
  if (!all(c("parameter", "value") %in% names(params_df))) {
    stop(
      "Parameter CSV must contain 'parameter' and 'value' columns: ",
      csv_path,
      call. = FALSE
    )
  }

  for (i in seq_len(nrow(params_df))) {
    name <- trimws(params_df$parameter[i])
    val_str <- params_df$value[i]

    val <- if (is.numeric(val_str)) {
      val_str
    } else {
      tryCatch(
        eval(parse(text = as.character(val_str)), envir = eval_env),
        error = function(e) as.character(val_str)
      )
    }

    assign(name, val, envir = eval_env)
    assign(name, val, envir = target_env)
  }

  params_df
}

#' Load costing, salary, and operational parameters from CSV files
#'
#' Loads parameters from three modular CSV files (`operational_params.csv`,
#' `salaries.csv`, and `costs.csv`) so that updated unit costs or NHS salaries
#' can be dropped in independently without editing operational constants or
#' formulas. Hourly salary parameters (`*_outside_hr`) are automatically
#' derived from annual salaries (`*_outside_yr / d_actual_hrs`).
#'
#' @param envir Environment to populate with parameters (defaults to [pkg_env]).
#' @param costs_file Optional path to a drop-in unit costs CSV file
#'   (default: `inst/extdata/costs.csv`).
#' @param salaries_file Optional path to a drop-in salaries and on-costs CSV
#'   file (default: `inst/extdata/salaries.csv`).
#' @param operational_file Optional path to a drop-in operational parameters
#'   CSV file (default: `inst/extdata/operational_params.csv`).
#'
#' @return Character vector of loaded parameter names.
#' @export
load_parameters <- function(
  envir = pkg_env,
  costs_file = NULL,
  salaries_file = NULL,
  operational_file = NULL
) {
  op_path <- resolve_extdata_file("operational_params.csv", operational_file)
  sal_path <- resolve_extdata_file("salaries.csv", salaries_file)
  cost_path <- resolve_extdata_file("costs.csv", costs_file)

  eval_parent <- parent.env(envir)
  if (identical(eval_parent, emptyenv())) {
    eval_parent <- baseenv()
  }
  eval_env <- new.env(parent = eval_parent)

  # Load operational params first so d_actual_hrs is available for hourly rates
  op_df <- read_param_csv(op_path, eval_env, envir)
  sal_df <- read_param_csv(sal_path, eval_env, envir)
  cost_df <- read_param_csv(cost_path, eval_env, envir)

  # Automatically derive hourly salary rates from *_outside_yr / d_actual_hrs
  yr_params <- grep("_outside_yr$", sal_df$parameter, value = TRUE)
  hr_params <- character(length(yr_params))
  d_hrs <- get("d_actual_hrs", envir = eval_env)

  for (idx in seq_along(yr_params)) {
    yr_nm <- yr_params[idx]
    hr_nm <- sub("_outside_yr$", "_outside_hr", yr_nm)
    hr_val <- get(yr_nm, envir = eval_env) / d_hrs
    assign(hr_nm, hr_val, envir = eval_env)
    assign(hr_nm, hr_val, envir = envir)
    hr_params[idx] <- hr_nm
  }

  c(op_df$parameter, sal_df$parameter, hr_params, cost_df$parameter)
}

#' @rdname load_parameters
#' @export
load_parameter <- load_parameters

#' Inspect all costing, salary, and operational parameters as a data frame
#'
#' Reads the active modular parameter CSV files and returns a single combined
#' table for auditing, reporting, or generating updated templates.
#'
#' @param costs_file Optional path to a unit costs CSV file.
#' @param salaries_file Optional path to a salaries CSV file.
#' @param operational_file Optional path to an operational parameters CSV file.
#'
#' @return A `data.frame` with columns `category`, `parameter`, `role`,
#'   `value`, `unit`, `year`, `source`, and `description`.
#' @export
get_parameters_table <- function(
  costs_file = NULL,
  salaries_file = NULL,
  operational_file = NULL
) {
  op_df <- utils::read.csv(
    resolve_extdata_file("operational_params.csv", operational_file),
    stringsAsFactors = FALSE
  )
  op_df$category <- "operational"
  op_df$role <- NA_character_
  op_df$year <- NA_integer_
  op_df$source <- NA_character_

  sal_df <- utils::read.csv(
    resolve_extdata_file("salaries.csv", salaries_file),
    stringsAsFactors = FALSE
  )
  sal_df$category <- "salary"

  cost_df <- utils::read.csv(
    resolve_extdata_file("costs.csv", costs_file),
    stringsAsFactors = FALSE
  )
  cost_df$category <- "cost"
  cost_df$role <- NA_character_

  cols <- c(
    "category",
    "parameter",
    "role",
    "value",
    "unit",
    "year",
    "source",
    "description"
  )
  rbind(op_df[, cols], sal_df[, cols], cost_df[, cols])
}

#' Load elicited setting-specific pathway probability distributions
#'
#' Reads the modular pathway elicitation CSV (`inst/extdata/pathway_probs.csv`
#' by default) containing fitted Beta distribution parameters (`alpha`, `beta`)
#' and elicited summary statistics for each setting and pathway stage.
#'
#' @param pathway_probs_file Optional path to a drop-in pathway probabilities
#'   CSV file.
#'
#' @return A `data.frame` of elicited pathway probability specifications.
#' @export
load_pathway_probs <- function(pathway_probs_file = NULL) {
  path <- resolve_extdata_file("pathway_probs.csv", pathway_probs_file)
  df <- utils::read.csv(path, stringsAsFactors = FALSE)

  required_cols <- c("setting", "parameter", "mean", "cri_lower", "cri_upper", "alpha", "beta")
  missing_cols <- setdiff(required_cols, names(df))
  if (length(missing_cols) > 0) {
    stop(
      "Pathway probabilities CSV missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  df
}

# Internal helper: sample a single setting's 5 pathway probabilities jointly,
# coupling p_onsite_ra and p_second_visit_given_phone via a positive Gaussian
# copula (rho = 0.90) with rejection of rare crossings so that both exact
# marginals and p_second_visit_given_phone <= p_onsite_ra are preserved.
sample_single_setting_probs <- function(sub_df, n, rho = 0.90) {
  get_ab <- function(p) {
    row <- sub_df[sub_df$parameter == p, , drop = FALSE]
    if (nrow(row) != 1) {
      stop("Expected exactly one row for parameter '", p, "'", call. = FALSE)
    }
    c(alpha = row$alpha, beta = row$beta)
  }

  ab_ra <- get_ab("p_onsite_ra")
  ab_2v <- get_ab("p_second_visit_given_phone")
  ab_sc <- get_ab("p_screen_incid")
  ab_os <- get_ab("p_onsite_screen")
  ab_ex <- get_ab("p_extended_screen")

  # Draw correlated (p_onsite_ra, p_second_visit_given_phone) respecting p2 <= p1
  p_onsite_ra <- numeric(n)
  p_2nd <- numeric(n)
  need <- seq_len(n)

  while (length(need) > 0) {
    m <- length(need)
    z1 <- stats::rnorm(m)
    z2 <- rho * z1 + sqrt(1 - rho^2) * stats::rnorm(m)
    cand_ra <- stats::qbeta(stats::pnorm(z1), ab_ra["alpha"], ab_ra["beta"])
    cand_2v <- stats::qbeta(stats::pnorm(z2), ab_2v["alpha"], ab_2v["beta"])

    ok <- cand_2v <= cand_ra
    if (any(ok)) {
      idx_ok <- need[ok]
      p_onsite_ra[idx_ok] <- cand_ra[ok]
      p_2nd[idx_ok] <- cand_2v[ok]
      need <- need[!ok]
    }
  }

  data.frame(
    p_onsite_ra = p_onsite_ra,
    p_second_visit_given_phone = p_2nd,
    p_screen_incid = stats::rbeta(n, ab_sc["alpha"], ab_sc["beta"]),
    p_onsite_screen = stats::rbeta(n, ab_os["alpha"], ab_os["beta"]),
    p_extended_screen = stats::rbeta(n, ab_ex["alpha"], ab_ex["beta"])
  )
}

#' Sample elicited pathway probabilities for a TB incident setting
#'
#' Generates `n` joint draws of the five pathway probabilities
#' (`p_onsite_ra`, `p_second_visit_given_phone`, `p_screen_incid`,
#' `p_onsite_screen`, `p_extended_screen`) for probabilistic sensitivity
#' analysis, enforcing `p_second_visit_given_phone <= p_onsite_ra` on every
#' draw.
#'
#' For `"Other"`, draws are constructed as a linear pool (mixture) across
#' `"Education"`, `"Commercial"`, and `"Factory/workplace"`, preserving
#' within-setting correlation across stages and widening the `p_screen_incid`
#' Beta concentration by `other_screen_dispersion` (default `0.5`) so that
#' `"Other"` has strictly higher uncertainty across every pathway parameter.
#'
#' `"Hospital/clinic/care centre"` is excluded from TB Service costing (led by
#' UKHSA/IPC) and raises an informative error if requested.
#'
#' @param setting Setting name (case-insensitive): `"Education"`,
#'   `"Commercial"`, `"Factory/workplace"`, or `"Other"`.
#' @param n Number of Monte Carlo draws.
#' @param pathway_probs Optional data frame from [load_pathway_probs()].
#' @param other_weights Numeric vector of length 3 giving mixture weights for
#'   `c("Education", "Commercial", "Factory/workplace")` when `setting == "Other"`
#'   (default: equal weights `c(1, 1, 1)`).
#' @param other_screen_dispersion Positive multiplier applied to the Beta
#'   concentration of `p_screen_incid` for `"Other"` (default `0.5` widens
#'   variance when all component settings share identical `p_screen_incid`).
#' @param seed Optional integer random seed.
#'
#' @return A `data.frame` with `n` rows and 5 numeric probability columns.
#' @export
sample_pathway_probs <- function(
  setting,
  n = 1000L,
  pathway_probs = NULL,
  other_weights = c(1, 1, 1),
  other_screen_dispersion = 0.5,
  seed = NULL
) {
  if (!is.null(seed)) {
    set.seed(seed)
  }

  if (is.null(pathway_probs)) {
    pathway_probs <- load_pathway_probs()
  }

  setting_clean <- tolower(trimws(setting))

  if (grepl("hospital|clinic|care|health", setting_clean)) {
    stop(
      "Hospital/clinic/care centre incidents are UKHSA/IPC-led and excluded ",
      "from TB Service pathway costing.",
      call. = FALSE
    )
  }

  if (setting_clean == "other") {
    components <- c("Education", "Commercial", "Factory/workplace")
    if (length(other_weights) != 3 || any(other_weights < 0) || sum(other_weights) <= 0) {
      stop("other_weights must be a non-negative numeric vector of length 3.", call. = FALSE)
    }

    comp_idx <- sample.int(3L, size = n, replace = TRUE, prob = other_weights)
    out <- data.frame(
      p_onsite_ra = numeric(n),
      p_second_visit_given_phone = numeric(n),
      p_screen_incid = numeric(n),
      p_onsite_screen = numeric(n),
      p_extended_screen = numeric(n)
    )

    for (k in seq_len(3L)) {
      idx_k <- which(comp_idx == k)
      if (length(idx_k) == 0) next
      sub_k <- pathway_probs[pathway_probs$setting == components[k], , drop = FALSE]
      # Widen p_screen_incid concentration for "Other"
      sc_row <- sub_k$parameter == "p_screen_incid"
      sub_k$alpha[sc_row] <- sub_k$alpha[sc_row] * other_screen_dispersion
      sub_k$beta[sc_row] <- sub_k$beta[sc_row] * other_screen_dispersion
      out[idx_k, ] <- sample_single_setting_probs(sub_k, length(idx_k))
    }
    return(out)
  }

  matched <- unique(pathway_probs$setting)[
    tolower(unique(pathway_probs$setting)) == setting_clean
  ]
  if (length(matched) != 1) {
    stop(
      "Unknown setting '", setting, "'. Expected one of: ",
      paste(c(unique(pathway_probs$setting), "Other"), collapse = ", "),
      call. = FALSE
    )
  }

  sub_df <- pathway_probs[pathway_probs$setting == matched, , drop = FALSE]
  sample_single_setting_probs(sub_df, n)
}

#' Get elicited mean pathway probabilities for point-value analysis
#'
#' Returns a named numeric vector of the five elicited mean pathway
#' probabilities (`p_onsite_ra`, `p_second_visit_given_phone`,
#' `p_screen_incid`, `p_onsite_screen`, `p_extended_screen`) for a given
#' setting. For `"Other"`, returns the weighted linear-pool mean across
#' `"Education"`, `"Commercial"`, and `"Factory/workplace"`.
#'
#' @param setting Setting name (case-insensitive): `"Education"`,
#'   `"Commercial"`, `"Factory/workplace"`, or `"Other"`.
#' @param pathway_probs Optional data frame from [load_pathway_probs()].
#' @param other_weights Numeric vector of length 3 giving mixture weights for
#'   `c("Education", "Commercial", "Factory/workplace")` when
#'   `setting == "Other"` (default: equal weights `c(1, 1, 1)`).
#'
#' @return Named numeric vector of length 5.
#' @export
get_pathway_means <- function(
  setting,
  pathway_probs = NULL,
  other_weights = c(1, 1, 1)
) {
  if (is.null(pathway_probs)) {
    pathway_probs <- load_pathway_probs()
  }

  param_order <- c(
    "p_onsite_ra",
    "p_second_visit_given_phone",
    "p_screen_incid",
    "p_onsite_screen",
    "p_extended_screen"
  )

  setting_clean <- tolower(trimws(setting))

  if (grepl("hospital|clinic|care|health", setting_clean)) {
    stop(
      "Hospital/clinic/care centre incidents are UKHSA/IPC-led and excluded ",
      "from TB Service pathway costing.",
      call. = FALSE
    )
  }

  if (setting_clean == "other") {
    components <- c("Education", "Commercial", "Factory/workplace")
    if (length(other_weights) != 3 || any(other_weights < 0) || sum(other_weights) <= 0) {
      stop("other_weights must be a non-negative numeric vector of length 3.", call. = FALSE)
    }
    w <- other_weights / sum(other_weights)
    mat <- vapply(
      components,
      function(comp) {
        sub_c <- pathway_probs[pathway_probs$setting == comp, , drop = FALSE]
        stats::setNames(sub_c$mean[match(param_order, sub_c$parameter)], param_order)
      },
      numeric(length(param_order))
    )
    return(stats::setNames(as.numeric(mat %*% w), param_order))
  }

  matched <- unique(pathway_probs$setting)[
    tolower(unique(pathway_probs$setting)) == setting_clean
  ]
  if (length(matched) != 1) {
    stop(
      "Unknown setting '", setting, "'. Expected one of: ",
      paste(c(unique(pathway_probs$setting), "Other"), collapse = ", "),
      call. = FALSE
    )
  }

  sub_df <- pathway_probs[pathway_probs$setting == matched, , drop = FALSE]
  stats::setNames(sub_df$mean[match(param_order, sub_df$parameter)], param_order)
}

# Internal helper to fetch a parameter with .GlobalEnv override support
get_param <- function(nm) {
  if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
    get(nm, envir = .GlobalEnv, inherits = FALSE)
  } else {
    get(nm, envir = pkg_env)
  }
}

# Helper function to get a parameter with global-env override
get_override <- function(nm, default_val) {
  if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
    get(nm, envir = .GlobalEnv, inherits = FALSE)
  } else {
    default_val
  }
}

# Per-staff adjusted hourly cost for the incident / review meeting team
meeting_team_hr_cost <- function() {
  ADJUSTED_SALARY(c_TBphys_outside_hr, c_TBphys_outside_yr) +
    ADJUSTED_SALARY(c_hpp_outside_hr, c_hpp_outside_yr) +
    ADJUSTED_SALARY(c_nurse_lead_outside_hr, c_nurse_lead_outside_yr) +
    2 * ADJUSTED_SALARY(c_nurse_6_outside_hr, c_nurse_6_outside_yr)
}

# Register active bindings at package load time so they remain live in installed
# builds (top-level makeActiveBinding calls are frozen during R CMD INSTALL).
register_parameter_bindings <- function(ns) {
  param_names <- load_parameters(pkg_env)

  for (name in param_names) {
    if (exists(name, envir = ns, inherits = FALSE)) {
      rm(list = name, envir = ns)
    }
    local({
      nm <- name
      makeActiveBinding(
        nm,
        function(v) {
          if (!missing(v)) {
            assign(nm, v, envir = pkg_env)
          }
          if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
            get(nm, envir = .GlobalEnv, inherits = FALSE)
          } else {
            get(nm, envir = pkg_env)
          }
        },
        ns
      )
    })
  }

  derived_names <- c(
    "c_inc_meet_BIRM",
    "c_meeting_review_BIRM",
    "p_invite",
    "odds_advise"
  )
  for (dnm in derived_names) {
    if (exists(dnm, envir = ns, inherits = FALSE)) {
      rm(list = dnm, envir = ns)
    }
  }

  makeActiveBinding(
    "c_inc_meet_BIRM",
    function(v) {
      get_override("c_inc_meet_BIRM", t_inc_meet * meeting_team_hr_cost())
    },
    ns
  )

  makeActiveBinding(
    "c_meeting_review_BIRM",
    function(v) {
      get_override("c_meeting_review_BIRM", t_rev_meet * meeting_team_hr_cost())
    },
    ns
  )

  makeActiveBinding(
    "p_invite",
    function(v) {
      get_override("p_invite", 1 - p_site_screen)
    },
    ns
  )

  makeActiveBinding(
    "odds_advise",
    function(v) {
      get_override("odds_advise", (1 - p_screen_incid) / p_screen_incid)
    },
    ns
  )
}

# Declare package-level parameter names for R CMD check codetools
utils::globalVariables(c(
  "NI_min", "c_TBphys_outside_hr", "c_TBphys_outside_yr", "c_Tx",
  "c_apptnurse", "c_blood", "c_drive", "c_fup_appt", "c_hpp_outside_hr",
  "c_hpp_outside_yr", "c_inc_meet_BIRM", "c_meeting_review_BIRM",
  "c_nurse_3_outside_hr", "c_nurse_3_outside_yr", "c_nurse_6_outside_hr",
  "c_nurse_6_outside_yr", "c_nurse_7_outside_hr", "c_nurse_7_outside_yr",
  "c_nurse_lead_outside_hr", "c_nurse_lead_outside_yr", "c_phleb",
  "d_actual_hrs", "d_site", "max_screen", "odds_advise", "p_ext_round_share",
  "p_extended_screen", "p_invite", "p_onsite_ra", "p_pensionNI",
  "p_screen_incid", "p_second_visit_given_phone", "p_site_screen",
  "t_admin_appt", "t_admin_id", "t_admin_post", "t_inc_meet", "t_inform",
  "t_inform_pp", "t_phoneRA", "t_phone_preRA", "t_rev_meet", "t_siteRA",
  "t_site_screen"
))

.onLoad <- function(libname, pkgname) {
  register_parameter_bindings(asNamespace(pkgname))
}
