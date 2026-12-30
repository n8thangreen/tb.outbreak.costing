## Load modular parameter values into a plain list `params`
## (inst/extdata/operational_params.csv, salaries.csv, costs.csv)

save_csv <- TRUE

if (requireNamespace("devtools", quietly = TRUE)) {
  devtools::load_all(here::here(), quiet = TRUE)
} else if (suppressWarnings(requireNamespace("tb.outbreak.costing", quietly = TRUE))) {
  library(tb.outbreak.costing)
} else {
  stop("Install tb.outbreak.costing or devtools to load model parameters.")
}

params <- load_parameters()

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
