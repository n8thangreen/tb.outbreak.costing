## Model parameter values loaded from modular CSV files
## (inst/extdata/operational_params.csv, salaries.csv, costs.csv)

rm(list = ls())

save_csv <- TRUE

if (requireNamespace("devtools", quietly = TRUE)) {
  devtools::load_all(here::here(), quiet = TRUE)
} else if (suppressWarnings(requireNamespace("tb.outbreak.costing", quietly = TRUE))) {
  library(tb.outbreak.costing)
} else {
  stop("Install tb.outbreak.costing or devtools to load model parameters.")
}

# Populate global environment for scripts that inspect or override parameters
load_parameters(globalenv())

# Derived parameters for Birmingham meeting team (per-person NI adjustment)
c_inc_meet_BIRM <<- t_inc_meet * (
  ADJUSTED_SALARY(c_TBphys_outside_hr, c_TBphys_outside_yr) +
    ADJUSTED_SALARY(c_hpp_outside_hr, c_hpp_outside_yr) +
    ADJUSTED_SALARY(c_nurse_lead_outside_hr, c_nurse_lead_outside_yr) +
    2 * ADJUSTED_SALARY(c_nurse_6_outside_hr, c_nurse_6_outside_yr)
)

c_meeting_review_BIRM <<- t_rev_meet * (
  ADJUSTED_SALARY(c_TBphys_outside_hr, c_TBphys_outside_yr) +
    ADJUSTED_SALARY(c_hpp_outside_hr, c_hpp_outside_yr) +
    ADJUSTED_SALARY(c_nurse_lead_outside_hr, c_nurse_lead_outside_yr) +
    2 * ADJUSTED_SALARY(c_nurse_6_outside_hr, c_nurse_6_outside_yr)
)

p_invite <<- 1 - p_site_screen
odds_advise <<- (1 - p_screen_incid) / p_screen_incid

# Save consolidated parameter table for reference
if (save_csv) {
  tab <- get_parameters_table()
  dir.create(here::here("input_data"), showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(
    tab,
    file = here::here("input_data/param_vals.csv"),
    row.names = FALSE
  )
}

rm(save_csv, tab)
