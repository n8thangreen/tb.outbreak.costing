# =================================================================
# Probabilistic Sensitivity Analysis & Costing (Stan OLRE Model)
# Replaces legacy costs_with_BUGS.R and posterior_predictive_analysis.R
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

# Load default modular parameter CSVs (inst/extdata/costs.csv, salaries.csv, operational_params.csv).
# To run with updated drop-in cost/salary CSVs, pass costs_file = "..." and/or salaries_file = "...".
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

setting_labels_latex <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "\\makecell[l]{Hospital/clinic/ \\\\ care centre}",
  "Other"
)

# =================================================================
# 1. Extract Stan Posterior Draws (Marginal Expected & Out-of-Sample Predictive)
# =================================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_mat <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

inc_new_mat <- as.matrix(fit_stan$draws("inc_new", format = "draws_matrix"))
Y_new_mat <- as.matrix(fit_stan$draws("Y_new", format = "draws_matrix"))
SCR_new_mat <- as.matrix(fit_stan$draws("SCR_new", format = "draws_matrix"))
LTBI_new_mat <- as.matrix(fit_stan$draws("LTBI_new", format = "draws_matrix"))

n_samples <- nrow(Y_rep_mat)
n_settings <- stan_data$J

srate_id_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pred_n_screen_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pred_n_ltbi_mat <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

for (j in seq_len(n_settings)) {
  cols_j <- which(stan_data$S == j)
  srate_id_mat[, j] <- rowMeans(Y_rep_mat[, cols_j, drop = FALSE])
  pred_n_screen_mat[, j] <- rowMeans(SCR_rep_mat[, cols_j, drop = FALSE])
  pred_n_ltbi_mat[, j] <- rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE])
}

# =================================================================
# 2. Calculate Marginal Expected-Value Costs & Posterior Predictive Costs
# =================================================================

cost_total <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_per_inc <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_id <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_screen <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
cost_pp_ltbi <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

pp_cost_total <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)
pp_cost_per_inc <- matrix(NA_real_, nrow = n_samples, ncol = n_settings)

for (s in seq_len(n_settings)) {
  cost_total[, s] <- vtotal_year_cost(
    inc_sample = srate_inc_mat[, s],
    id_per_inc = srate_id_mat[, s],
    screen_per_inc = pred_n_screen_mat[, s],
    ltbi_per_inc = pred_n_ltbi_mat[, s]
  )

  cost_per_inc[, s] <- vtotal_year_cost(
    inc_sample = rep(1, n_samples),
    id_per_inc = srate_id_mat[, s],
    screen_per_inc = pred_n_screen_mat[, s],
    ltbi_per_inc = pred_n_ltbi_mat[, s]
  )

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
    ltbi_per_inc = LTBI_new_mat[, s]
  )

  pp_cost_total[, s] <- vtotal_year_cost(
    inc_sample = inc_new_mat[, s],
    id_per_inc = Y_new_mat[, s],
    screen_per_inc = SCR_new_mat[, s],
    ltbi_per_inc = LTBI_new_mat[, s]
  )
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
    srate_inc = srate_inc_mat,
    srate_id = srate_id_mat,
    pred_n_screen = pred_n_screen_mat,
    pred_n_ltbi = pred_n_ltbi_mat
  ),
  file = here("output_data", "cost_stan_results.rds")
)

# =================================================================
# 3. Cost Summary Tables (CSV & LaTeX)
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
  Setting = setting_labels_latex,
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
  caption = "Posterior mean and 95\\% credible intervals (CrI) for TB incident contact investigation costs (GBP) by setting.",
  label = "posterior-costs",
  align = "lccccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_cost_table),
  here("output_data", "cost_summary_table.tex")
)

# =================================================================
# 4. Posterior Cost Distribution Histograms
# =================================================================

plot_cost_hist <- function(mat, x_label, title, filename) {
  df_long <- as.data.frame(mat) |>
    pivot_longer(everything(), names_to = "setting", values_to = "cost") |>
    filter(is.finite(cost))

  p <- ggplot(df_long, aes(x = cost)) +
    facet_wrap(~setting, scales = "free") +
    geom_histogram(aes(y = after_stat(density)), colour = "grey30", fill = "white", bins = 30) +
    geom_density(colour = "#1C366B", linewidth = 0.8) +
    theme_bw() +
    labs(title = title, x = x_label, y = "Density")

  ggsave(here("plots", filename), plot = p, width = 20, height = 16, units = "cm", dpi = 300)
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
# 5. Cost-Effectiveness Plane (BCEA)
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
  title = "Cost-Effectiveness Plane per Incident (Stan OLRE Model)",
  ylab = "Cost per incident",
  xlab = "Number of LTBI positive",
  wtp = 1659
)

ggsave(
  here("plots", "ce_plane_per_ltbi2.png"),
  plot = ceplane,
  dpi = 300,
  width = 20,
  height = 18,
  units = "cm"
)

cat("Stan costing PSA, summary tables, histograms, and CE-plane completed.\n")
print(tab_cost_csv)
