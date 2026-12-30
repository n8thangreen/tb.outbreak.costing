# =================================================================
# Deterministic Sensitivity Analysis (DSA) & Tornado Plots (Stan)
# Programmatically varies parameters around baseline values from
# inst/extdata/{costs,salaries,operational_params}.csv
# =================================================================

library(dplyr)
library(ggplot2)
library(patchwork)
library(cmdstanr)
library(posterior)
library(here)

devtools::load_all(here(), quiet = TRUE)
load_parameters(pkg_env)

fit_stan <- readRDS(here("output_data", "stan_fit.rds"))
stan_meta <- readRDS(here("output_data", "stan_data.rds"))
stan_data <- stan_meta$stan_data

setting_labels <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "Hospital/clinic/care centre",
  "Other"
)

# =================================================================
# 1. Posterior Mean Epidemiological Inputs per Setting
# =================================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_mat <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

n_settings <- stan_data$J
mean_inc <- colMeans(srate_inc_mat)
mean_id <- numeric(n_settings)
mean_screen <- numeric(n_settings)
mean_ltbi <- numeric(n_settings)

for (j in seq_len(n_settings)) {
  cols_j <- which(stan_data$S == j)
  mean_id[j] <- mean(rowMeans(Y_rep_mat[, cols_j, drop = FALSE]))
  mean_screen[j] <- mean(rowMeans(SCR_rep_mat[, cols_j, drop = FALSE]))
  mean_ltbi[j] <- mean(rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE]))
}

# =================================================================
# 2. Define One-Way DSA Parameter Bounds (+/- 20% around baseline)
# =================================================================

dsa_spec <- data.frame(
  parameter = c(
    "t_admin_id",
    "t_admin_appt",
    "t_admin_post",
    "t_siteRA",
    "t_phone_preRA",
    "max_screen",
    "d_site",
    "c_phleb",
    "c_blood",
    "c_apptnurse",
    "c_fup_appt",
    "p_site_screen"
  ),
  label = c(
    "Admin time / identified (h)",
    "Admin time / appointment (h)",
    "Admin time post-screen (h)",
    "Site RA duration (h)",
    "Pre-RA phone time (h)",
    "Max screened / day",
    "Distance to site (miles)",
    "Phlebotomy cost / day",
    "IGRA blood test cost",
    "Nurse appointment cost",
    "Follow-up appointment cost",
    "Prop. on-site screening"
  ),
  stringsAsFactors = FALSE
)

dsa_spec$base <- vapply(
  dsa_spec$parameter,
  function(nm) get(nm, envir = pkg_env),
  numeric(1)
)
dsa_spec$low <- pmax(0.01, dsa_spec$base * 0.8)
dsa_spec$high <- ifelse(
  dsa_spec$parameter == "p_site_screen",
  pmin(1.0, dsa_spec$base * 1.1),
  dsa_spec$base * 1.2
)

# Helper to compute annual cost across all settings with one parameter overridden
eval_setting_costs <- function(override_name = NULL, override_val = NULL) {
  if (!is.null(override_name)) {
    assign(override_name, override_val, envir = .GlobalEnv)
    on.exit(rm(list = override_name, envir = .GlobalEnv), add = TRUE)
  }

  vapply(
    seq_len(n_settings),
    function(s) {
      total_year_cost(
        inc_sample = mean_inc[s],
        id_per_inc = mean_id[s],
        screen_per_inc = mean_screen[s],
        ltbi_per_inc = mean_ltbi[s]
      )
    },
    numeric(1)
  )
}

baseline_costs <- eval_setting_costs()

# =================================================================
# 3. Run One-Way DSA
# =================================================================

dsa_rows <- list()

for (i in seq_len(nrow(dsa_spec))) {
  p_nm <- dsa_spec$parameter[i]
  c_low <- eval_setting_costs(p_nm, dsa_spec$low[i])
  c_high <- eval_setting_costs(p_nm, dsa_spec$high[i])

  for (s in seq_len(n_settings)) {
    dsa_rows[[length(dsa_rows) + 1]] <- data.frame(
      setting = setting_labels[s],
      parameter = p_nm,
      label = dsa_spec$label[i],
      base_cost = baseline_costs[s],
      low_cost = c_low[s],
      high_cost = c_high[s],
      swing = abs(c_high[s] - c_low[s]),
      stringsAsFactors = FALSE
    )
  }
}

dsa_df <- bind_rows(dsa_rows)
write.csv(dsa_df, file = here("output_data", "dsa_cost_summary.csv"), row.names = FALSE)

# =================================================================
# 4. Build Tornado Plots by Setting
# =================================================================

tornado_plots <- lapply(setting_labels, function(st) {
  sub_df <- dsa_df |>
    filter(setting == st) |>
    arrange(swing) |>
    mutate(label = factor(label, levels = label))

  base_val <- sub_df$base_cost[1]

  plot_long <- bind_rows(
    transmute(sub_df, label, Bound = "Low (-20%)", xmin = pmin(base_val, low_cost), xmax = pmax(base_val, low_cost)),
    transmute(sub_df, label, Bound = "High (+20%)", xmin = pmin(base_val, high_cost), xmax = pmax(base_val, high_cost))
  )

  ggplot(plot_long, aes(y = label, fill = Bound)) +
    geom_rect(
      aes(
        xmin = xmin,
        xmax = xmax,
        ymin = as.numeric(label) - 0.35,
        ymax = as.numeric(label) + 0.35
      ),
      alpha = 0.85
    ) +
    geom_vline(xintercept = base_val, linetype = "dashed", colour = "black") +
    scale_fill_manual(values = c("Low (-20%)" = "#4E79A7", "High (+20%)" = "#E15759")) +
    labs(
      title = st,
      x = "Expected Annual Total Cost (GBP)",
      y = NULL,
      fill = "Parameter Variation"
    ) +
    theme_bw(base_size = 11) +
    theme(panel.grid.minor = element_blank())
})

torn_grid <- wrap_plots(tornado_plots, ncol = 3, nrow = 2) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "tornado_plots.png"),
  plot = torn_grid,
  width = 18,
  height = 10,
  dpi = 300
)

cat("DSA summary table and tornado plots completed.\n")
