# =================================================================
# Probabilistic Sensitivity Analysis & Costing (Stan OLRE Model)
# Uses setting-specific elicited pathway probability Beta draws
# (inst/extdata/pathway_probs.csv) and excludes Hospital/clinic/care
# centre (UKHSA/IPC-led) from TB Service costing.
# =================================================================

library(dplyr)
library(ggplot2)
library(tidyr)
library(cmdstanr)
library(posterior)
library(BCEA)
library(RColorBrewer)
library(knitr)
library(kableExtra)
library(here)

devtools::load_all(here(), quiet = TRUE)

# Load default modular parameter CSVs (costs.csv, salaries.csv, operational_params.csv).
# To run with updated drop-in cost/salary CSVs, pass costs_file = "..." and/or salaries_file = "...".
load_parameters(pkg_env)
pathway_probs_df <- load_pathway_probs()

fit_stan <- readRDS(here("output_data", "stan_fit.rds"))
stan_meta <- readRDS(here("output_data", "stan_data.rds"))
stan_data <- stan_meta$stan_data

# All 5 Stan epidemiological settings (indices 1..5 in stan_data$S)
all_setting_labels <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "Hospital/clinic/care centre",
  "Other"
)

# Exclude Hospital/clinic/care centre (index 4: UKHSA/IPC-led) from costing
cost_setting_idx <- c(1L, 2L, 3L, 5L)
setting_labels <- all_setting_labels[cost_setting_idx]
n_settings <- length(cost_setting_idx)

# =================================================================
# 1. Extract Stan Posterior Draws & Sample Elicited Pathway Probs
# =================================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_all <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

inc_new_all <- as.matrix(fit_stan$draws("inc_new", format = "draws_matrix"))
Y_new_all <- as.matrix(fit_stan$draws("Y_new", format = "draws_matrix"))
SCR_new_all <- as.matrix(fit_stan$draws("SCR_new", format = "draws_matrix"))
LTBI_new_all <- as.matrix(fit_stan$draws("LTBI_new", format = "draws_matrix"))

n_samples <- nrow(Y_rep_mat)

srate_inc_mat <- srate_inc_all[, cost_setting_idx, drop = FALSE]
inc_new_mat <- inc_new_all[, cost_setting_idx, drop = FALSE]
Y_new_mat <- Y_new_all[, cost_setting_idx, drop = FALSE]
SCR_new_mat <- SCR_new_all[, cost_setting_idx, drop = FALSE]
LTBI_new_mat <- LTBI_new_all[, cost_setting_idx, drop = FALSE]

srate_id_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pred_n_screen_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pred_n_ltbi_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

# Draw setting-specific elicited pathway probabilities jointly for all PSA samples
pathway_draws <- vector("list", n_settings)
names(pathway_draws) <- setting_labels

for (s in seq_len(n_settings)) {
  stan_j <- cost_setting_idx[s]
  cols_j <- which(stan_data$S == stan_j)
  srate_id_mat[, s] <- rowMeans(Y_rep_mat[, cols_j, drop = FALSE])
  pred_n_screen_mat[, s] <- rowMeans(SCR_rep_mat[, cols_j, drop = FALSE])
  pred_n_ltbi_mat[, s] <- rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE])

  pathway_draws[[s]] <- sample_pathway_probs(
    setting = setting_labels[s],
    n = n_samples,
    pathway_probs = pathway_probs_df,
    seed = 2026L + s
  )
}

# =================================================================
# 2. Diagnostic Plot of Elicited Pathway Distributions (incl. Other)
# =================================================================

param_labels <- c(
  p_onsite_ra = "P(Onsite RA | Incident)",
  p_second_visit_given_phone = "P(2nd Visit | Phone)",
  p_screen_incid = "P(Screen | Incident)",
  p_onsite_screen = "P(Onsite Screen | Screen)",
  p_extended_screen = "P(Extended Screen | Review)"
)

pathway_plot_df <- bind_rows(
  lapply(names(pathway_draws), function(st) {
    pathway_draws[[st]] |>
      pivot_longer(everything(), names_to = "parameter", values_to = "prob") |>
      mutate(setting = st)
  })
) |>
  mutate(
    parameter = factor(param_labels[parameter], levels = unname(param_labels)),
    setting = factor(setting, levels = setting_labels)
  )

p_elicit <- ggplot(pathway_plot_df, aes(x = prob, fill = setting, colour = setting)) +
  geom_density(alpha = 0.25, linewidth = 0.8) +
  facet_wrap(~parameter, scales = "free_y", ncol = 2) +
  scale_x_continuous(limits = c(0, 1)) +
  labs(
    title = "Elicited Setting-Specific Pathway Probability Distributions",
    subtitle = "Beta fits for Education, Commercial, Factory/workplace; equal-weight linear pool for Other (Hospital excluded)",
    x = "Probability",
    y = "Density",
    fill = "Setting",
    colour = "Setting"
  ) +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(
  here("plots", "elicited_pathway_probs.png"),
  plot = p_elicit,
  width = 12,
  height = 9,
  dpi = 300
)

# =================================================================
# 3. Calculate Marginal PSA Costs & Out-of-Sample Predictive Costs
# =================================================================

cost_total <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_per_inc <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_id <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_screen <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_ltbi <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

pp_cost_total <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pp_cost_per_inc <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

for (s in seq_len(n_settings)) {
  pw <- pathway_draws[[s]]

  cost_per_inc[, s] <- vtotal_year_cost(
    inc_sample = rep(1, n_samples),
    id_per_inc = srate_id_mat[, s],
    screen_per_inc = pred_n_screen_mat[, s],
    ltbi_per_inc = pred_n_ltbi_mat[, s],
    p_onsite_ra = pw$p_onsite_ra,
    p_second_visit_given_phone = pw$p_second_visit_given_phone,
    p_screen_incid_val = pw$p_screen_incid,
    p_onsite_screen = pw$p_onsite_screen,
    p_extended_screen = pw$p_extended_screen
  )
  cost_total[, s] <- srate_inc_mat[, s] * cost_per_inc[, s]

  cost_pp_id[, s] <- cost_per_inc[, s] / srate_id_mat[, s]
  cost_pp_screen[, s] <- cost_per_inc[, s] / pred_n_screen_mat[, s]
  cost_pp_ltbi[, s] <- ifelse(
    pred_n_ltbi_mat[, s] > 0,
    cost_per_inc[, s] / pred_n_ltbi_mat[, s],
    NA_real_
  )

  # Out-of-sample posterior predictive single-incident and annual costs
  pp_cost_per_inc[, s] <- vtotal_year_cost(
    inc_sample = rep(1, n_samples),
    id_per_inc = Y_new_mat[, s],
    screen_per_inc = SCR_new_mat[, s],
    ltbi_per_inc = LTBI_new_mat[, s],
    p_onsite_ra = pw$p_onsite_ra,
    p_second_visit_given_phone = pw$p_second_visit_given_phone,
    p_screen_incid_val = pw$p_screen_incid,
    p_onsite_screen = pw$p_onsite_screen,
    p_extended_screen = pw$p_extended_screen
  )
  pp_cost_total[, s] <- inc_new_mat[, s] * pp_cost_per_inc[, s]
}

colnames(cost_total) <- setting_labels
colnames(cost_per_inc) <- setting_labels
colnames(cost_pp_id) <- setting_labels
colnames(cost_pp_screen) <- setting_labels
colnames(cost_pp_ltbi) <- setting_labels
colnames(pp_cost_total) <- setting_labels
colnames(pp_cost_per_inc) <- setting_labels

saveRDS(
  list(
    cost_total = cost_total,
    cost_per_inc = cost_per_inc,
    cost_pp_id = cost_pp_id,
    cost_pp_screen = cost_pp_screen,
    cost_pp_ltbi = cost_pp_ltbi,
    pp_cost_total = pp_cost_total,
    pp_cost_per_inc = pp_cost_per_inc,
    pathway_draws = pathway_draws,
    srate_inc = srate_inc_mat,
    srate_id = srate_id_mat,
    pred_n_screen = pred_n_screen_mat,
    pred_n_ltbi = pred_n_ltbi_mat
  ),
  file = here("output_data", "cost_stan_results.rds")
)

# =================================================================
# 4. Cost Summary Tables (CSV & LaTeX)
# =================================================================

fmt_mean_cri <- function(mat) {
  m <- apply(mat, 2, mean, na.rm = TRUE)
  lo <- apply(mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  hi <- apply(mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  sprintf("%.0f (%.0f-%.0f)", m, lo, hi)
}

fmt_mean_cri_latex <- function(mat) {
  m <- apply(mat, 2, mean, na.rm = TRUE)
  lo <- apply(mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  hi <- apply(mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  paste0(
    "\\makecell{", sprintf("%.0f", m), " \\\\ {[",
    sprintf("%.0f", lo), "--", sprintf("%.0f", hi), "]}}"
  )
}

tab_cost_csv <- data.frame(
  setting = setting_labels,
  cost_total = fmt_mean_cri(cost_total),
  cost_per_inc = fmt_mean_cri(cost_per_inc),
  pp_id = fmt_mean_cri(cost_pp_id),
  pp_screen = fmt_mean_cri(cost_pp_screen),
  pp_ltbi = fmt_mean_cri(cost_pp_ltbi),
  pp_pred_per_inc = fmt_mean_cri(pp_cost_per_inc)
)

write.csv(
  tab_cost_csv,
  file = here("output_data", "cost_summary_table.csv"),
  row.names = FALSE
)

tab_cost_latex <- data.frame(
  Setting = setting_labels,
  cost_total = fmt_mean_cri_latex(cost_total),
  cost_per_inc = fmt_mean_cri_latex(cost_per_inc),
  pp_id = fmt_mean_cri_latex(cost_pp_id),
  pp_screen = fmt_mean_cri_latex(cost_pp_screen),
  pp_ltbi = fmt_mean_cri_latex(cost_pp_ltbi)
)

cost_col_names <- c(
  "\\textbf{Setting}",
  "\\textbf{\\makecell{Annual total \\\\ cost (\\pounds)}}",
  "\\textbf{\\makecell{Cost per \\\\ incident (\\pounds)}}",
  "\\textbf{\\makecell{Cost per \\\\ identified (\\pounds)}}",
  "\\textbf{\\makecell{Cost per \\\\ screened (\\pounds)}}",
  "\\textbf{\\makecell{Cost per LTBI \\\\ positive (\\pounds)}}"
)

latex_cost_table <- kable(
  tab_cost_latex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  col.names = cost_col_names,
  caption = "Posterior mean and 95\\% credible intervals (CrI) for TB incident contact investigation costs (GBP) by setting, incorporating elicited setting-specific pathway probabilities. Hospital/clinic/care centre incidents are excluded as they are UKHSA/IPC-led.",
  label = "posterior-costs",
  align = "lccccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_cost_table),
  here("output_data", "cost_summary_table.tex")
)

# =================================================================
# 5. Posterior Cost Distribution Histograms
# =================================================================

plot_cost_hist <- function(mat, x_label, title, filename) {
  df_long <- as.data.frame(mat) |>
    pivot_longer(everything(), names_to = "setting", values_to = "cost") |>
    filter(is.finite(cost))

  p <- ggplot(df_long, aes(x = cost)) +
    facet_wrap(~setting, scales = "free", ncol = 2) +
    geom_histogram(aes(y = after_stat(density)), colour = "grey30", fill = "white", bins = 30) +
    geom_density(colour = "#1C366B", linewidth = 0.8) +
    theme_bw() +
    labs(title = title, x = x_label, y = "Density")

  ggsave(here("plots", filename), plot = p, width = 20, height = 14, units = "cm", dpi = 300)
}

plot_cost_hist(
  cost_total,
  x_label = "Annual Total Cost (GBP)",
  title = "Posterior Distribution of Annual Total Cost by Setting",
  filename = "posterior_setting_cost_hist.png"
)

plot_cost_hist(
  cost_per_inc,
  x_label = "Cost per Incident (GBP)",
  title = "Posterior Distribution of Cost per Incident by Setting",
  filename = "posterior_setting_cost_hist_per_inc.png"
)

plot_cost_hist(
  cost_pp_ltbi,
  x_label = "Cost per LTBI Positive (GBP)",
  title = "Posterior Distribution of Cost per LTBI-Positive Contact by Setting",
  filename = "posterior_setting_cost_hist_per_ltbi.png"
)

# =================================================================
# 6. Cost-Effectiveness Plane (BCEA)
# =================================================================

bcea_per_inc <- bcea(
  e = as.matrix(cbind(0, -pred_n_ltbi_mat)),
  c = as.matrix(cbind(0, -cost_per_inc)),
  interventions = c("Baseline", setting_labels)
)

cols <- brewer.pal(n = n_settings, name = "Set2")

ceplane <- ceplane.plot(
  bcea_per_inc,
  graph = "ggplot2",
  currency = "\u00A3",
  point = list(color = cols, size = 1.5, shape = rep(19, n_settings)),
  icer = list(color = "red", size = 4),
  pos = "bottom",
  title = "Cost-Effectiveness Plane per Incident (Stan OLRE + Elicited Pathways)",
  ylab = "Cost per incident",
  xlab = "Number of LTBI positive",
  wtp = 1659
) +
  guides(colour = guide_legend(nrow = 2)) +
  theme(legend.text = element_text(size = 10))

ggsave(
  here("plots", "ce_plane_per_ltbi2.png"),
  plot = ceplane,
  dpi = 300,
  width = 20,
  height = 18,
  units = "cm"
)

cat("Stan costing PSA (4 non-hospital settings, elicited pathways) completed.\n")
print(tab_cost_csv)
