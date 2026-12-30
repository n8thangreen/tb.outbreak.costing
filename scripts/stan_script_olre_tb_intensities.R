# ============================================
# Unified Bayesian OLRE TB Outbreak Model
# Stan model compilation, fitting, and PPCs
# ============================================

library(dplyr)
library(here)
library(readr)
library(cmdstanr)
library(posterior)
library(bayesplot)
library(ggplot2)
library(patchwork)
library(scales)

dat <- read_csv(here("input_data", "cleaned_data.csv"), show_col_types = FALSE)

# Build ordered factors for years and settings
dat$setting_fac <- factor(dat$setting)
dat$year_fac <- factor(dat$year)

year_levels <- levels(dat$year_fac)
setting_levels <- levels(dat$setting_fac)

# Annual incident count matrix (L years x J settings)
inc_tab <- table(dat$year_fac, dat$setting_fac)
INC <- unclass(inc_tab)
storage.mode(INC) <- "integer"

stan_data <- list(
  M = nrow(dat),
  L = length(year_levels),
  J = length(setting_levels),
  INC = INC,
  Y = as.integer(dat$`Total No identified`),
  SCR = as.integer(dat$`Total No Screened`),
  LTBI = as.integer(dat$Latent),
  S = as.integer(dat$setting_fac),
  Z = as.integer(dat$year_fac)
)

# Compile standalone Stan model
stan_file <- here("inst", "stan", "olre_tb_intensities.stan")
mod_cross_olre <- cmdstan_model(stan_file)

n_cores <- max(1L, min(4L, parallel::detectCores(logical = FALSE)))

fit <- mod_cross_olre$sample(
  data = stan_data,
  seed = 42,
  chains = 4,
  parallel_chains = n_cores,
  iter_warmup = 2000,
  iter_sampling = 2000,
  adapt_delta = 0.97,
  max_treedepth = 12
)

# Diagnostics summary
cat("\n=== MCMC Diagnostics ===\n")
print(fit$diagnostic_summary())
key_vars <- c(
  "mu_inc", "sigma_a_inc", "sigma_b_inc",
  "mu", "sigma_a", "sigma_b", "sigma_obs",
  "mu_q", "sigma_a_q", "sigma_b_q", "sigma_obs_q",
  "mu_d", "sigma_a_d", "sigma_b_d", "sigma_obs_d",
  "srate_inc"
)
print(as.data.frame(fit$summary(variables = key_vars)))

# Save fit and metadata into output_data/ (kept out of package data/)
dir.create(here("output_data"), showWarnings = FALSE, recursive = TRUE)
fit$save_object(file = here("output_data", "stan_fit.rds"))
saveRDS(
  list(
    stan_data = stan_data,
    year_levels = year_levels,
    setting_levels = setting_levels
  ),
  file = here("output_data", "stan_data.rds")
)

# ==============================================================================
# POSTERIOR PREDICTIVE CHECKS (GLOBAL AND GROUPED)
# ==============================================================================

color_scheme_set("blue")
theme_set(theme_classic())

Y_rep <- as_draws_matrix(fit$draws("Y_rep"))
SCR_rep <- as_draws_matrix(fit$draws("SCR_rep"))
LTBI_rep <- as_draws_matrix(fit$draws("LTBI_rep"))
inc_rep <- as_draws_matrix(fit$draws("inc_rep"))

setting_group <- factor(
  setting_levels[stan_data$S],
  levels = setting_levels
)

# ==============================================================================
# PART A: GLOBAL DIAGNOSTICS
# ==============================================================================

# 1. Global Density Overlays & Bar Plots
p_global_y <- ppc_dens_overlay(y = stan_data$Y, yrep = Y_rep[1:100, ]) +
  ggtitle("Global PPC: Total Identified (Y)")

p_global_scr <- ppc_dens_overlay(y = stan_data$SCR, yrep = SCR_rep[1:100, ]) +
  ggtitle("Global PPC: Screened (SCR)")

p_global_ltbi <- ppc_bars(y = stan_data$LTBI, yrep = LTBI_rep[1:100, ]) +
  coord_cartesian(xlim = c(-0.5, 20)) +
  ggtitle("Global PPC: Latent TB (LTBI)")

p_global_counts <- p_global_y / p_global_scr / p_global_ltbi
ggsave(here("plots", "global_counts.png"), plot = p_global_counts, width = 8, height = 10)

# 2. Global Proportion of Zeros
prop_zero <- function(x) mean(x == 0)

p_global_prop_zero <- ppc_stat(y = stan_data$LTBI, yrep = LTBI_rep, stat = "prop_zero") +
  ggtitle("Global PPC: Proportion of Zeros in LTBI")
ggsave(here("plots", "global_prop_zero.png"), plot = p_global_prop_zero, width = 8, height = 6)

# 3. Global Predictive Intervals for LTBI Counts
p_global_intervals <- ppc_intervals(y = stan_data$LTBI, yrep = LTBI_rep) +
  ggtitle("Global PPC: Predictive Intervals for LTBI Counts") +
  coord_flip()
ggsave(here("plots", "global_intervals.png"), plot = p_global_intervals, width = 8, height = 8)

# 4. Global Probabilities (Histograms)
obs_global_screen <- sum(stan_data$SCR) / sum(stan_data$Y)
rep_global_screen <- rowSums(SCR_rep) / rowSums(Y_rep)

p_prob_screen <- ggplot(data.frame(Simulated_Rate = rep_global_screen), aes(x = Simulated_Rate)) +
  geom_histogram(fill = "lightblue", color = "white", bins = 30) +
  geom_vline(xintercept = obs_global_screen, color = "#002b5e", linewidth = 1.5) +
  labs(
    title = "Global PPC: Average Screening Rate",
    subtitle = "Dark blue line = Observed rate; Light blue bars = Model predictions",
    x = "Overall Screening Rate (SCR / Y)",
    y = "Frequency"
  )

obs_global_ltbi <- sum(stan_data$LTBI) / sum(stan_data$SCR)
rep_global_ltbi <- rowSums(LTBI_rep) / rowSums(SCR_rep)

p_prob_ltbi <- ggplot(data.frame(Simulated_Rate = rep_global_ltbi), aes(x = Simulated_Rate)) +
  geom_histogram(fill = "lightblue", color = "white", bins = 30) +
  geom_vline(xintercept = obs_global_ltbi, color = "#002b5e", linewidth = 1.5) +
  labs(
    title = "Global PPC: Average LTBI Positivity Rate",
    subtitle = "Dark blue line = Observed rate; Light blue bars = Model predictions",
    x = "Overall LTBI Positivity Rate (LTBI / SCR)",
    y = "Frequency"
  )

p_global_probs <- p_prob_screen / p_prob_ltbi
ggsave(here("plots", "global_probabilities.png"), plot = p_global_probs, width = 8, height = 8)

# 5. Annual Incident Count PPC (by Setting)
inc_obs_vec <- as.vector(stan_data$INC)
inc_setting_vec <- factor(
  rep(setting_levels, each = stan_data$L),
  levels = setting_levels
)
p_inc_ppc <- ppc_bars_grouped(
  y = inc_obs_vec,
  yrep = inc_rep[1:100, ],
  group = inc_setting_vec
) +
  ggtitle("Grouped PPC: Annual Incident Counts by Setting")
ggsave(here("plots", "ppc_incidents_by_setting.png"), plot = p_inc_ppc, width = 10, height = 8)

# ==============================================================================
# PART B: GROUPED DIAGNOSTICS (BY SETTING)
# ==============================================================================

p_grouped_y <- ppc_dens_overlay_grouped(y = stan_data$Y, yrep = Y_rep[1:100, ], group = setting_group) +
  ggtitle("Grouped PPC: Total Identified (Y) by Setting")
ggsave(here("plots", "grouped_y.png"), plot = p_grouped_y, width = 10, height = 8)

p_grouped_scr <- ppc_dens_overlay_grouped(y = stan_data$SCR, yrep = SCR_rep[1:100, ], group = setting_group) +
  ggtitle("Grouped PPC: Screened (SCR) by Setting")
ggsave(here("plots", "grouped_scr.png"), plot = p_grouped_scr, width = 10, height = 8)

p_grouped_ltbi <- ppc_bars_grouped(y = stan_data$LTBI, yrep = LTBI_rep[1:100, ], group = setting_group) +
  coord_cartesian(xlim = c(-0.5, 20)) +
  ggtitle("Grouped PPC: Latent TB (LTBI) by Setting")
ggsave(here("plots", "grouped_ltbi.png"), plot = p_grouped_ltbi, width = 10, height = 8)

p_grouped_prop_zero <- ppc_stat_grouped(
  y = stan_data$LTBI,
  yrep = LTBI_rep,
  group = setting_group,
  stat = "prop_zero"
) +
  ggtitle("Grouped PPC: Proportion of Zeros in LTBI by Setting")
ggsave(here("plots", "grouped_prop_zero.png"), plot = p_grouped_prop_zero, width = 10, height = 8)

# Grouped Probabilities (Caterpillar Plots)
J <- stan_data$J
obs_rate_screen <- numeric(J)
rep_rate_screen <- matrix(NA_real_, nrow = nrow(Y_rep), ncol = J)
obs_rate_ltbi <- numeric(J)
rep_rate_ltbi <- matrix(NA_real_, nrow = nrow(Y_rep), ncol = J)

for (j in seq_len(J)) {
  idx <- which(stan_data$S == j)
  obs_rate_screen[j] <- sum(stan_data$SCR[idx]) / sum(stan_data$Y[idx])
  rep_rate_screen[, j] <- rowSums(SCR_rep[, idx, drop = FALSE]) /
    pmax(rowSums(Y_rep[, idx, drop = FALSE]), 1e-9)

  obs_rate_ltbi[j] <- sum(stan_data$LTBI[idx]) / sum(stan_data$SCR[idx])
  rep_rate_ltbi[, j] <- rowSums(LTBI_rep[, idx, drop = FALSE]) /
    pmax(rowSums(SCR_rep[, idx, drop = FALSE]), 1e-9)
}

screen_group <- ppc_intervals(y = obs_rate_screen, yrep = rep_rate_screen) +
  ggtitle("Group Average: Screening Rate by Setting") +
  labs(x = "Setting Index", y = "Screening Rate (SCR/Y)") +
  coord_flip()

ltbi_group <- ppc_intervals(y = obs_rate_ltbi, yrep = rep_rate_ltbi) +
  ggtitle("Group Average: LTBI Positivity Rate by Setting") +
  labs(x = "Setting Index", y = "LTBI Positivity Rate (LTBI/SCR)") +
  coord_flip()

p_grouped_probs <- screen_group / ltbi_group
ggsave(here("plots", "grouped_probabilities.png"), plot = p_grouped_probs, width = 8, height = 10)

# ==============================================================================
# PART C: CASCADE PPC PLOT BY SETTING
# ==============================================================================

setting_labels <- c(
  "Commercial",
  "Education",
  "Factory/workplace",
  "Hospital/clinic/care centre",
  "Other"
)

df_ppc_cascade <- data.frame()

for (j in seq_len(J)) {
  idx <- which(stan_data$S == j)

  obs_y <- sum(stan_data$Y[idx])
  obs_scr <- sum(stan_data$SCR[idx])
  obs_ltbi <- sum(stan_data$LTBI[idx])

  pred_y_sums <- rowSums(Y_rep[, idx, drop = FALSE])
  pred_scr_sums <- rowSums(SCR_rep[, idx, drop = FALSE])
  pred_ltbi_sums <- rowSums(LTBI_rep[, idx, drop = FALSE])

  make_stage_row <- function(stage_name, obs, preds) {
    data.frame(
      Setting = setting_labels[j],
      Stage = stage_name,
      Observed = obs,
      Pred_Med = median(preds),
      Pred_Lo = quantile(preds, 0.025, na.rm = TRUE),
      Pred_Hi = quantile(preds, 0.975, na.rm = TRUE)
    )
  }

  df_ppc_cascade <- bind_rows(
    df_ppc_cascade,
    make_stage_row("Identified", obs_y, pred_y_sums),
    make_stage_row("Screened", obs_scr, pred_scr_sums),
    make_stage_row("Latent", obs_ltbi, pred_ltbi_sums)
  )
}

df_ppc_cascade$Stage <- factor(
  df_ppc_cascade$Stage,
  levels = c("Identified", "Screened", "Latent")
)

p_cascade_ppc <- ggplot(df_ppc_cascade, aes(x = Stage, group = Setting)) +
  geom_ribbon(aes(ymin = Pred_Lo, ymax = Pred_Hi), fill = "lightblue", alpha = 0.5) +
  geom_line(aes(y = Pred_Med), color = "blue", linetype = "dashed", linewidth = 1) +
  geom_point(aes(y = Pred_Med), color = "blue", shape = 1, size = 2) +
  geom_line(aes(y = Observed), color = "black", linewidth = 1.2) +
  geom_point(aes(y = Observed), color = "black", size = 2.5) +
  scale_y_log10(labels = scales::comma) +
  facet_wrap(~Setting) +
  theme_bw() +
  labs(
    title = "PPC: Cascade by Setting",
    subtitle = "Black Solid Line = Observed Data | Blue Dashed Line & Ribbon = Model Prediction (Median & 95% CrI)",
    x = "Cascade Stage",
    y = "Total Count (Log10 Scale)"
  ) +
  theme(
    strip.background = element_rect(fill = "#002b5e"),
    strip.text = element_text(color = "white", face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

ggsave(here("plots", "ppc_cascade_per_setting.png"), plot = p_cascade_ppc, width = 10, height = 8)
cat("\nStan fit and PPC plots completed successfully.\n")
