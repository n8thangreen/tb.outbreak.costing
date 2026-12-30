# =================================================================
# Posterior Predictive Checks and Paper Tables (Stan OLRE Model)
# =================================================================

library(ggplot2)
library(dplyr)
library(patchwork)
library(cmdstanr)
library(posterior)
library(knitr)
library(kableExtra)
library(here)

# =================================================================
# 1. Setup & Data Loading
# =================================================================

fit_stan <- readRDS(here("output_data", "stan_fit.rds"))
stan_meta <- readRDS(here("output_data", "stan_data.rds"))
stan_data <- stan_meta$stan_data
setting_levels <- stan_meta$setting_levels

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
# 2. Calculate Empirical Mean Counts and Standard Errors
# =================================================================

empirical_df <- data.frame(
  SettingIndex = stan_data$S,
  Y = stan_data$Y,
  SCR = stan_data$SCR,
  LTBI = stan_data$LTBI
) |>
  group_by(SettingIndex) |>
  summarize(
    n = n(),
    y_identify = mean(Y),
    se_identify = sd(Y) / sqrt(n),
    y_screen = mean(SCR),
    se_screen = sd(SCR) / sqrt(n),
    y_ltbi = mean(LTBI),
    se_ltbi = sd(LTBI) / sqrt(n),
    .groups = "drop"
  ) |>
  mutate(Setting = factor(setting_labels[SettingIndex], levels = rev(setting_labels)))

# =================================================================
# 3. Extract and Aggregate Generated Quantities
# =================================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_mat <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

n_iters <- nrow(Y_rep_mat)
n_settings <- stan_data$J

y_rep_setting <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
scr_rep_setting <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
ltbi_rep_setting <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
p_screen_rep <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
p_ltbi_rep <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)

for (j in seq_len(n_settings)) {
  cols_j <- which(stan_data$S == j)

  y_rep_setting[, j] <- rowMeans(Y_rep_mat[, cols_j, drop = FALSE])
  scr_rep_setting[, j] <- rowMeans(SCR_rep_mat[, cols_j, drop = FALSE])
  ltbi_rep_setting[, j] <- rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE])

  # Ratio of sums guarantees probabilities stay strictly in [0, 1]
  p_screen_rep[, j] <- rowSums(SCR_rep_mat[, cols_j, drop = FALSE]) /
    pmax(rowSums(Y_rep_mat[, cols_j, drop = FALSE]), 1e-9)
  p_ltbi_rep[, j] <- rowSums(LTBI_rep_mat[, cols_j, drop = FALSE]) /
    pmax(rowSums(SCR_rep_mat[, cols_j, drop = FALSE]), 1e-9)
}

# =================================================================
# 4. Generate PPC Forest Plot
# =================================================================

summarize_posterior_plot <- function(mat, prefix) {
  data.frame(
    SettingIndex = seq_len(ncol(mat)),
    med = apply(mat, 2, median),
    l95 = apply(mat, 2, quantile, probs = 0.025),
    u95 = apply(mat, 2, quantile, probs = 0.975),
    l50 = apply(mat, 2, quantile, probs = 0.25),
    u50 = apply(mat, 2, quantile, probs = 0.75)
  ) |>
    rename_with(~ paste0(prefix, "_", .), -SettingIndex)
}

post_identify <- summarize_posterior_plot(y_rep_setting, "identify")
post_screen <- summarize_posterior_plot(scr_rep_setting, "screen")
post_ltbi <- summarize_posterior_plot(ltbi_rep_setting, "ltbi")

plot_data <- empirical_df |>
  left_join(post_identify, by = "SettingIndex") |>
  left_join(post_screen, by = "SettingIndex") |>
  left_join(post_ltbi, by = "SettingIndex")

col_y <- "#1C366B"
col_yrep <- "#7BA0C7"

build_forest_plot <- function(
  data, x_emp, x_emp_se, x_med, x_l50, x_u50, x_l95, x_u95, title, x_label
) {
  nudge_emp <- position_nudge(y = 0.15)
  nudge_rep <- position_nudge(y = -0.15)

  ggplot(data, aes(y = Setting)) +
    geom_linerange(
      aes(xmin = .data[[x_l95]], xmax = .data[[x_u95]], color = "yrep"),
      linewidth = 0.6,
      position = nudge_rep
    ) +
    geom_linerange(
      aes(xmin = .data[[x_l50]], xmax = .data[[x_u50]], color = "yrep"),
      linewidth = 2,
      position = nudge_rep
    ) +
    geom_point(
      aes(x = .data[[x_med]], color = "yrep"),
      size = 3.5,
      position = nudge_rep
    ) +
    geom_linerange(
      aes(
        xmin = pmax(0, .data[[x_emp]] - 1.96 * .data[[x_emp_se]]),
        xmax = .data[[x_emp]] + 1.96 * .data[[x_emp_se]],
        color = "y"
      ),
      linewidth = 1,
      position = nudge_emp
    ) +
    geom_point(
      aes(x = .data[[x_emp]], color = "y"),
      size = 2,
      position = nudge_emp
    ) +
    scale_color_manual(
      name = NULL,
      values = c("y" = col_y, "yrep" = col_yrep),
      labels = c("y" = expression(y), "yrep" = expression(y[rep]))
    ) +
    labs(title = title, x = x_label, y = NULL) +
    theme_classic() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 12),
      axis.title = element_text(size = 11),
      plot.title = element_text(size = 12, face = "plain")
    )
}

p_identify <- build_forest_plot(
  plot_data, "y_identify", "se_identify", "identify_med",
  "identify_l50", "identify_u50", "identify_l95", "identify_u95",
  "Expected Eligible (Identified) per Incident by Setting", "Count Identified (Y)"
)

p_screen <- build_forest_plot(
  plot_data, "y_screen", "se_screen", "screen_med",
  "screen_l50", "screen_u50", "screen_l95", "screen_u95",
  "Expected Screened per Incident by Setting", "Count Screened (SCR)"
)

p_ltbi <- build_forest_plot(
  plot_data, "y_ltbi", "se_ltbi", "ltbi_med",
  "ltbi_l50", "ltbi_u50", "ltbi_l95", "ltbi_u95",
  "Expected LTBI Positive per Incident by Setting", "Count LTBI Positive"
)

final_plot <- (p_identify / p_screen / p_ltbi) + plot_layout(guides = "collect")

ggsave(
  here("plots", "posterior_predictive_counts_forest_plot.png"),
  plot = final_plot,
  width = 9,
  height = 10,
  dpi = 300
)

# =================================================================
# 5. Generate Per-Incident Summary Tables (CSV & LaTeX)
# =================================================================

format_csv_cell <- function(mat) {
  mean_val <- apply(mat, 2, mean, na.rm = TRUE)
  lower <- apply(mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  upper <- apply(mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  sprintf("%.2f (%.2f-%.2f)", mean_val, lower, upper)
}

format_latex_cell <- function(mat) {
  mean_val <- apply(mat, 2, mean, na.rm = TRUE)
  lower <- apply(mat, 2, quantile, probs = 0.025, na.rm = TRUE)
  upper <- apply(mat, 2, quantile, probs = 0.975, na.rm = TRUE)

  paste0(
    "\\makecell{", sprintf("%.2f", mean_val), " \\\\ {[",
    sprintf("%.2f", lower), "--", sprintf("%.2f", upper), "]}}"
  )
}

tab_pop_inc_csv <- data.frame(
  setting = setting_labels,
  n_identify = format_csv_cell(y_rep_setting),
  n_screen = format_csv_cell(scr_rep_setting),
  p_screen = format_csv_cell(p_screen_rep),
  n_ltbi = format_csv_cell(ltbi_rep_setting),
  p_ltbi = format_csv_cell(p_ltbi_rep)
)

write.csv(
  tab_pop_inc_csv,
  file = here("output_data", "pop_summary_table_per_inc.csv"),
  row.names = FALSE
)

tab_pop_inc_latex <- data.frame(
  Setting = setting_labels_latex,
  n_identify = format_latex_cell(y_rep_setting),
  n_screen = format_latex_cell(scr_rep_setting),
  p_screen = format_latex_cell(p_screen_rep),
  n_ltbi = format_latex_cell(ltbi_rep_setting),
  p_ltbi = format_latex_cell(p_ltbi_rep)
)

col_names_inc <- c(
  "\\textbf{Setting}",
  "\\textbf{\\makecell{No. eligible \\\\ (identified)}}",
  "\\textbf{\\makecell{No. \\\\ screened}}",
  "\\textbf{\\makecell{Proportion \\\\ screened}}",
  "\\textbf{\\makecell{No. LTBI \\\\ positive}}",
  "\\textbf{\\makecell{Proportion LTBI \\\\ positive}}"
)

latex_table_inc <- kable(
  tab_pop_inc_latex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  col.names = col_names_inc,
  caption = "Posterior expected (marginal) counts and 95\\% credible intervals (CrI) of individuals per TB incident contact investigation by setting.",
  label = "posterior-counts",
  align = "lccccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_table_inc),
  here("output_data", "pop_summary_table_per_inc.tex")
)

# =================================================================
# 6. Generate Annual Population Summary Tables (CSV & LaTeX)
# =================================================================

annual_id <- srate_inc_mat * y_rep_setting
annual_screen <- srate_inc_mat * scr_rep_setting
annual_ltbi <- srate_inc_mat * ltbi_rep_setting

tab_pop_annual_csv <- data.frame(
  setting = setting_labels,
  n_incidents = format_csv_cell(srate_inc_mat),
  n_identify = format_csv_cell(annual_id),
  n_screen = format_csv_cell(annual_screen),
  n_ltbi = format_csv_cell(annual_ltbi)
)

write.csv(
  tab_pop_annual_csv,
  file = here("output_data", "pop_summary_table.csv"),
  row.names = FALSE
)

tab_pop_annual_latex <- data.frame(
  Setting = setting_labels_latex,
  n_incidents = format_latex_cell(srate_inc_mat),
  n_identify = format_latex_cell(annual_id),
  n_screen = format_latex_cell(annual_screen),
  n_ltbi = format_latex_cell(annual_ltbi)
)

col_names_annual <- c(
  "\\textbf{Setting}",
  "\\textbf{\\makecell{No. incidents \\\\ per year}}",
  "\\textbf{\\makecell{No. eligible \\\\ per year}}",
  "\\textbf{\\makecell{No. screened \\\\ per year}}",
  "\\textbf{\\makecell{No. LTBI positive \\\\ per year}}"
)

latex_table_annual <- kable(
  tab_pop_annual_latex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  col.names = col_names_annual,
  caption = "Posterior expected annual TB incidents and cascade counts (mean and 95\\% CrI) by setting.",
  label = "posterior-annual-counts",
  align = "lcccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_table_annual),
  here("output_data", "pop_summary_table.tex")
)

cat("Stan summary tables and PPC forest plot written to output_data/ and plots/.\n")
