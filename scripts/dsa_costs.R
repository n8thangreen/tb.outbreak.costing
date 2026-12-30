# =================================================================
# Deterministic Sensitivity Analysis (DSA) & Tornado Plots (Stan)
# Uses setting-specific elicited pathway means as point baselines,
# varies pathway probabilities across their elicited 95% CrIs,
# varies p_ext_round_share across [0.20, 0.80], and varies unit
# costs / operational parameters by +/- 20%.
# Excludes Hospital/clinic/care centre (UKHSA/IPC-led).
# =================================================================

library(dplyr)
library(ggplot2)
library(patchwork)
library(cmdstanr)
library(posterior)
library(here)

devtools::load_all(here(), quiet = TRUE)
load_parameters(pkg_env)
pathway_probs_df <- load_pathway_probs()

fit_stan <- readRDS(here("output_data", "stan_fit.rds"))
stan_meta <- readRDS(here("output_data", "stan_data.rds"))
stan_data <- stan_meta$stan_data

all_setting_labels <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "Hospital/clinic/care centre",
  "Other"
)

# Exclude Hospital/clinic/care centre (index 4) from costing DSA
cost_setting_idx <- c(1L, 2L, 3L, 5L)
setting_labels <- all_setting_labels[cost_setting_idx]
n_settings <- length(cost_setting_idx)

# =================================================================
# 1. Posterior Mean Epidemiological Inputs per Costed Setting
# =================================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_all <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

mean_inc <- colMeans(srate_inc_all[, cost_setting_idx, drop = FALSE])
mean_id <- numeric(n_settings)
mean_screen <- numeric(n_settings)
mean_ltbi <- numeric(n_settings)

for (s in seq_len(n_settings)) {
  cols_j <- which(stan_data$S == cost_setting_idx[s])
  mean_id[s] <- mean(rowMeans(Y_rep_mat[, cols_j, drop = FALSE]))
  mean_screen[s] <- mean(rowMeans(SCR_rep_mat[, cols_j, drop = FALSE]))
  mean_ltbi[s] <- mean(rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE]))
}

# =================================================================
# 2. Helper to Get Setting-Specific Pathway Bounds (Mean & 95% CrI)
# =================================================================

get_pathway_bounds <- function(setting) {
  means <- get_pathway_means(setting, pathway_probs = pathway_probs_df)

  if (tolower(setting) == "other") {
    draws <- sample_pathway_probs("Other", n = 20000L, pathway_probs = pathway_probs_df, seed = 42L)
    low <- vapply(names(means), function(p) unname(quantile(draws[[p]], 0.025)), numeric(1))
    high <- vapply(names(means), function(p) unname(quantile(draws[[p]], 0.975)), numeric(1))
  } else {
    sub_df <- pathway_probs_df[pathway_probs_df$setting == setting, , drop = FALSE]
    low <- stats::setNames(sub_df$cri_lower[match(names(means), sub_df$parameter)], names(means))
    high <- stats::setNames(sub_df$cri_upper[match(names(means), sub_df$parameter)], names(means))
  }

  data.frame(
    parameter = names(means),
    base = unname(means),
    low = unname(low),
    high = unname(high),
    stringsAsFactors = FALSE
  )
}

pathway_labels <- c(
  p_onsite_ra = "P(Onsite RA | Incident)",
  p_second_visit_given_phone = "P(2nd Visit | Phone)",
  p_screen_incid = "P(Screen | Incident)",
  p_onsite_screen = "P(Onsite Screen | Screen)",
  p_extended_screen = "P(Extended Screen | Review)"
)

# Shared operational / unit-cost parameters varied +/- 20% (plus p_ext_round_share [0.20, 0.80])
op_dsa_spec <- data.frame(
  parameter = c(
    "p_ext_round_share",
    "t_admin_id",
    "t_admin_appt",
    "t_admin_post",
    "t_siteRA",
    "t_phoneRA",
    "t_phone_preRA",
    "max_screen",
    "d_site",
    "c_phleb",
    "c_blood",
    "c_apptnurse",
    "c_fup_appt"
  ),
  label = c(
    "Extended round share (Round 2)",
    "Admin time / identified (h)",
    "Admin time / appointment (h)",
    "Admin time post-screen (h)",
    "Site RA duration (h)",
    "Phone RA duration (h)",
    "Pre-RA phone time (h)",
    "Max screened / day",
    "Distance to site (miles)",
    "Phlebotomy cost / day",
    "IGRA blood test cost",
    "Nurse appointment cost",
    "Follow-up appointment cost"
  ),
  stringsAsFactors = FALSE
)

op_dsa_spec$base <- vapply(
  op_dsa_spec$parameter,
  function(nm) get(nm, envir = pkg_env),
  numeric(1)
)
op_dsa_spec$low <- ifelse(
  op_dsa_spec$parameter == "p_ext_round_share",
  0.20,
  pmax(0.01, op_dsa_spec$base * 0.8)
)
op_dsa_spec$high <- ifelse(
  op_dsa_spec$parameter == "p_ext_round_share",
  0.80,
  op_dsa_spec$base * 1.2
)

# =================================================================
# 3. Run One-Way DSA per Setting
# =================================================================

eval_setting_cost <- function(s_idx, pw_vals, override_name = NULL, override_val = NULL) {
  if (!is.null(override_name)) {
    assign(override_name, override_val, envir = .GlobalEnv)
    on.exit(rm(list = override_name, envir = .GlobalEnv), add = TRUE)
  }

  # Enforce valid ordering p_second_visit_given_phone <= p_onsite_ra
  ra_site <- pw_vals[["p_onsite_ra"]]
  ra_2nd <- min(pw_vals[["p_second_visit_given_phone"]], ra_site)

  total_year_cost(
    inc_sample = mean_inc[s_idx],
    id_per_inc = mean_id[s_idx],
    screen_per_inc = mean_screen[s_idx],
    ltbi_per_inc = mean_ltbi[s_idx],
    p_onsite_ra = ra_site,
    p_second_visit_given_phone = ra_2nd,
    p_screen_incid_val = pw_vals[["p_screen_incid"]],
    p_onsite_screen = pw_vals[["p_onsite_screen"]],
    p_extended_screen = pw_vals[["p_extended_screen"]]
  )
}

dsa_rows <- list()

for (s in seq_len(n_settings)) {
  st <- setting_labels[s]
  pw_bounds <- get_pathway_bounds(st)
  base_pw <- stats::setNames(pw_bounds$base, pw_bounds$parameter)
  base_cost <- eval_setting_cost(s, base_pw)

  # A. Elicited pathway probabilities varied over their 95% CrI
  for (i in seq_len(nrow(pw_bounds))) {
    p_nm <- pw_bounds$parameter[i]
    pw_low <- base_pw
    pw_high <- base_pw
    pw_low[[p_nm]] <- pw_bounds$low[i]
    pw_high[[p_nm]] <- pw_bounds$high[i]

    # When varying p_second_visit_given_phone up, keep <= base p_onsite_ra
    if (p_nm == "p_second_visit_given_phone") {
      pw_high[[p_nm]] <- min(pw_bounds$high[i], base_pw[["p_onsite_ra"]])
    }

    c_low <- eval_setting_cost(s, pw_low)
    c_high <- eval_setting_cost(s, pw_high)

    dsa_rows[[length(dsa_rows) + 1L]] <- data.frame(
      setting = st,
      parameter = p_nm,
      label = unname(pathway_labels[p_nm]),
      variation = "95% CrI",
      base_val = pw_bounds$base[i],
      low_val = pw_low[[p_nm]],
      high_val = pw_high[[p_nm]],
      base_cost = base_cost,
      low_cost = c_low,
      high_cost = c_high,
      swing = abs(c_high - c_low),
      stringsAsFactors = FALSE
    )
  }

  # B. Operational & unit-cost parameters (incl. p_ext_round_share [0.20, 0.80])
  for (i in seq_len(nrow(op_dsa_spec))) {
    p_nm <- op_dsa_spec$parameter[i]
    c_low <- eval_setting_cost(s, base_pw, p_nm, op_dsa_spec$low[i])
    c_high <- eval_setting_cost(s, base_pw, p_nm, op_dsa_spec$high[i])

    dsa_rows[[length(dsa_rows) + 1L]] <- data.frame(
      setting = st,
      parameter = p_nm,
      label = op_dsa_spec$label[i],
      variation = if (p_nm == "p_ext_round_share") "[0.20, 0.80]" else "+/- 20%",
      base_val = op_dsa_spec$base[i],
      low_val = op_dsa_spec$low[i],
      high_val = op_dsa_spec$high[i],
      base_cost = base_cost,
      low_cost = c_low,
      high_cost = c_high,
      swing = abs(c_high - c_low),
      stringsAsFactors = FALSE
    )
  }
}

dsa_df <- bind_rows(dsa_rows)
write.csv(dsa_df, file = here("output_data", "dsa_cost_summary.csv"), row.names = FALSE)

# =================================================================
# 4. Build Tornado Plots (Top 12 Most Influential Parameters per Setting)
# =================================================================

tornado_plots <- lapply(setting_labels, function(st) {
  sub_df <- dsa_df |>
    filter(setting == st) |>
    arrange(desc(swing)) |>
    slice_head(n = 12L) |>
    arrange(swing) |>
    mutate(label = factor(label, levels = label))

  base_cost_val <- sub_df$base_cost[1]

  plot_long <- bind_rows(
    transmute(sub_df, label, Bound = "Low", xmin = pmin(base_cost_val, low_cost), xmax = pmax(base_cost_val, low_cost)),
    transmute(sub_df, label, Bound = "High", xmin = pmin(base_cost_val, high_cost), xmax = pmax(base_cost_val, high_cost))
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
    geom_vline(xintercept = base_cost_val, linetype = "dashed", colour = "black") +
    scale_fill_manual(
      values = c("Low" = "#4E79A7", "High" = "#E15759"),
      labels = c("Low" = "Low bound", "High" = "High bound")
    ) +
    labs(
      title = st,
      x = "Expected Annual Total Cost (GBP)",
      y = NULL,
      fill = "Parameter Variation"
    ) +
    theme_bw(base_size = 11) +
    theme(panel.grid.minor = element_blank())
})

torn_grid <- wrap_plots(tornado_plots, ncol = 2, nrow = 2) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "One-Way Deterministic Sensitivity Analysis (Top 12 Parameters by Setting)",
    subtitle = "Pathway probabilities varied over elicited 95% CrI; Round 2 share over [0.20, 0.80]; unit costs & durations +/- 20% (Hospital excluded)"
  ) &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "tornado_plots.png"),
  plot = torn_grid,
  width = 16,
  height = 11,
  dpi = 300
)

cat("DSA summary table and tornado plots (4 non-hospital settings) completed.\n")
