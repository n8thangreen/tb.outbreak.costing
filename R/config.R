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
  "d_actual_hrs", "d_site", "max_screen", "odds_advise", "p_invite",
  "p_pensionNI", "p_screen_incid", "p_site_screen", "t_admin_appt",
  "t_admin_id", "t_admin_post", "t_inc_meet", "t_inform", "t_inform_pp",
  "t_phone_preRA", "t_rev_meet", "t_siteRA", "t_site_screen"
))

.onLoad <- function(libname, pkgname) {
  register_parameter_bindings(asNamespace(pkgname))
}
