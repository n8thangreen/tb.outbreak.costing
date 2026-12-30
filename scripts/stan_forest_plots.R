# ================================
# Posterior Forest Plots (Stan OLRE Model)
# ================================

library(dplyr)
library(ggplot2)
library(bayesplot)
library(posterior)
library(patchwork)
library(here)

fit_stan <- readRDS(here("output_data", "stan_fit.rds"))
stan_meta <- readRDS(here("output_data", "stan_data.rds"))
stan_data <- stan_meta$stan_data
year_levels <- stan_meta$year_levels
set_levels <- stan_meta$setting_levels

setting_labels <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "Hospital/clinic/care centre",
  "Other"
)

# ==========================================================
# 1. Reconstruct Year x Setting Grid Parameters
# ==========================================================

mu <- as.numeric(fit_stan$draws("mu", format = "draws_matrix"))
a <- as.matrix(fit_stan$draws("a", format = "draws_matrix"))
b <- as.matrix(fit_stan$draws("b", format = "draws_matrix"))

mu_q <- as.numeric(fit_stan$draws("mu_q", format = "draws_matrix"))
a_q <- as.matrix(fit_stan$draws("a_q", format = "draws_matrix"))
b_q <- as.matrix(fit_stan$draws("b_q", format = "draws_matrix"))

mu_d <- as.numeric(fit_stan$draws("mu_d", format = "draws_matrix"))
a_d <- as.matrix(fit_stan$draws("a_d", format = "draws_matrix"))
b_d <- as.matrix(fit_stan$draws("b_d", format = "draws_matrix"))

mu_inc <- as.numeric(fit_stan$draws("mu_inc", format = "draws_matrix"))
a_inc <- as.matrix(fit_stan$draws("a_inc", format = "draws_matrix"))
b_inc <- as.matrix(fit_stan$draws("b_inc", format = "draws_matrix"))

grid <- expand.grid(year = year_levels, setting = setting_labels)
grid_names <- paste(grid$year, grid$setting)

n_iters <- nrow(a)
n_grid <- nrow(grid)

p_ltbi_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_grid)
p_screen_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_grid)
rate_id_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_grid)
rate_inc_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_grid)

colnames(p_ltbi_mat) <- grid_names
colnames(p_screen_mat) <- grid_names
colnames(rate_id_mat) <- grid_names
colnames(rate_inc_mat) <- grid_names

for (i in seq_len(n_grid)) {
  z <- match(grid$year[i], year_levels)
  s <- match(grid$setting[i], setting_labels)

  rate_inc_mat[, i] <- exp(mu_inc + a_inc[, z] + b_inc[, s])
  rate_id_mat[, i] <- exp(mu + a[, z] + b[, s])
  p_screen_mat[, i] <- plogis(mu_q + a_q[, z] + b_q[, s])
  p_ltbi_mat[, i] <- plogis(mu_d + a_d[, z] + b_d[, s])
}

# ==========================================================
# 2. Reconstruct Setting-Only Parameters (Marginalized)
# ==========================================================

Y_rep_mat <- as.matrix(fit_stan$draws("Y_rep", format = "draws_matrix"))
SCR_rep_mat <- as.matrix(fit_stan$draws("SCR_rep", format = "draws_matrix"))
LTBI_rep_mat <- as.matrix(fit_stan$draws("LTBI_rep", format = "draws_matrix"))
srate_inc_mat <- as.matrix(fit_stan$draws("srate_inc", format = "draws_matrix"))

n_settings <- stan_data$J

sp_ltbi_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
sp_screen_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
srate_id_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
pred_n_screen_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)
pred_n_ltbi_mat <- matrix(NA_real_, nrow = n_iters, ncol = n_settings)

colnames(sp_ltbi_mat) <- setting_labels
colnames(sp_screen_mat) <- setting_labels
colnames(srate_id_mat) <- setting_labels
colnames(srate_inc_mat) <- setting_labels
colnames(pred_n_screen_mat) <- setting_labels
colnames(pred_n_ltbi_mat) <- setting_labels

for (j in seq_len(n_settings)) {
  cols_j <- which(stan_data$S == j)

  srate_id_mat[, j] <- rowMeans(Y_rep_mat[, cols_j, drop = FALSE])
  pred_n_screen_mat[, j] <- rowMeans(SCR_rep_mat[, cols_j, drop = FALSE])
  pred_n_ltbi_mat[, j] <- rowMeans(LTBI_rep_mat[, cols_j, drop = FALSE])

  sp_screen_mat[, j] <- rowSums(SCR_rep_mat[, cols_j, drop = FALSE]) /
    pmax(rowSums(Y_rep_mat[, cols_j, drop = FALSE]), 1e-9)
  sp_ltbi_mat[, j] <- rowSums(LTBI_rep_mat[, cols_j, drop = FALSE]) /
    pmax(rowSums(SCR_rep_mat[, cols_j, drop = FALSE]), 1e-9)
}

# ==========================================================
# 3. Export Year x Setting Forest Plots
# ==========================================================

p_ltbi_fp <- mcmc_intervals(p_ltbi_mat) + ggtitle("Probability LTBI")
ggsave(here("plots", "p_ltbi_forest_plot.png"), plot = p_ltbi_fp, width = 30, height = 22, units = "cm", dpi = 300)

p_screen_fp <- mcmc_intervals(p_screen_mat) + ggtitle("Probability Screened")
ggsave(here("plots", "p_screen_forest_plot.png"), plot = p_screen_fp, width = 30, height = 22, units = "cm", dpi = 300)

rate_id_fp <- mcmc_intervals(rate_id_mat) + xlab("Number identified") + ggtitle("Identification Rate per Incident")
ggsave(here("plots", "rate_id_forest_plot.png"), plot = rate_id_fp, width = 30, height = 22, units = "cm", dpi = 300)

rate_inc_fp <- mcmc_intervals(rate_inc_mat) + xlab("Number of incidents") + ggtitle("Annual Incident Rate")
ggsave(here("plots", "rate_inc_forest_plot.png"), plot = rate_inc_fp, width = 30, height = 22, units = "cm", dpi = 300)

# ==========================================================
# 4. Publication-Ready 6-Panel Setting Forest Plot
# ==========================================================

build_pub_plot <- function(mat, title, x_limits = NULL) {
  plot_data <- data.frame(
    Setting = colnames(mat),
    med = apply(mat, 2, median, na.rm = TRUE),
    l95 = apply(mat, 2, quantile, probs = 0.025, na.rm = TRUE),
    u95 = apply(mat, 2, quantile, probs = 0.975, na.rm = TRUE)
  )

  plot_data$Setting <- factor(plot_data$Setting, levels = rev(colnames(mat)))

  p <- ggplot(plot_data, aes(x = med, y = Setting, color = Setting)) +
    geom_pointrange(aes(xmin = l95, xmax = u95), size = 0.6, linewidth = 1) +
    labs(title = title, x = NULL, y = NULL) +
    scale_color_discrete(name = "Setting") +
    theme_bw(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0, size = 16, margin = margin(b = 10)),
      axis.text.y = element_blank(),
      axis.ticks.y = element_line(color = "grey80"),
      panel.grid.major.y = element_line(color = "grey90", linetype = "dashed"),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )

  if (!is.null(x_limits)) {
    p <- p + coord_cartesian(xlim = x_limits)
  }

  p
}

fp_ltbi <- build_pub_plot(sp_ltbi_mat, "Probability LTBI", x_limits = c(0, 0.12))
fp_screen <- build_pub_plot(sp_screen_mat, "Probability Screened", x_limits = c(0.55, 1))
fp_id <- build_pub_plot(srate_id_mat, "Identification rate", x_limits = c(0, 120))
fp_inc <- build_pub_plot(srate_inc_mat, "Incident rate (per year)", x_limits = c(0, 12))
fp_nscreen <- build_pub_plot(pred_n_screen_mat, "Number screened", x_limits = c(0, 90))
fp_nltbi <- build_pub_plot(pred_n_ltbi_mat, "Number LTBI", x_limits = c(0, 6))

fp_combined <- wrap_plots(
  fp_ltbi, fp_screen, fp_id,
  fp_inc, fp_nscreen, fp_nltbi,
  nrow = 2, ncol = 3
) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 14),
    legend.text = element_text(size = 12)
  )

ggsave(
  here("plots", "forest_plot_setting.png"),
  plot = fp_combined,
  width = 16,
  height = 10,
  dpi = 300
)

cat("Stan forest plots written to plots/.\n")
