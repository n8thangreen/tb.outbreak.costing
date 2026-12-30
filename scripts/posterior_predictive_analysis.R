# ==============================================================================
# Posterior Predictive Value (PPV) Analysis for Future TB Outbreak Investigations
# Generates:
#   - output_data/ppv_stan_results.rds
#   - output_data/ppv_per_incident_table.{csv,tex}
#   - output_data/ppv_annual_table.{csv,tex}
#   - output_data/ppv_exceedance_table.{csv,tex}
#   - plots/forest_plot_setting_predictive_comparison.png (GitHub Issue #2)
#   - plots/ppv_cost_comparison_forest.png
#   - plots/ppv_per_incident_distributions.png
#   - plots/ppv_annual_distributions.png
#   - plots/ppv_cost_exceedance_curves.png
# ==============================================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(ggdist)
library(patchwork)
library(scales)
library(cmdstanr)
library(posterior)
library(knitr)
library(kableExtra)
library(here)

devtools::load_all(here(), quiet = TRUE)

# Load modular costing parameters & elicited pathway probabilities
params <- load_parameters()
pathway_probs_df <- load_pathway_probs()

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
cost_setting_idx <- c(1L, 2L, 3L, 5L)

# ==============================================================================
# 1. Run Out-of-Sample Posterior Predictive Simulation & Summaries
# ==============================================================================

ppv_res <- simulate_posterior_predictive(
  fit = fit_stan,
  stan_data = stan_data,
  setting_labels = setting_labels,
  cost_setting_idx = cost_setting_idx,
  pathway_probs = pathway_probs_df,
  params = params,
  seed = 2026L
)

ppv_summary <- summarize_ppv(
  ppv_res,
  inc_cost_thresholds = c(5000, 10000, 20000),
  annual_cost_thresholds = c(50000, 100000, 150000),
  outbreak_size_thresholds = c(50, 100)
)

dir.create(here("output_data"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("plots"), showWarnings = FALSE, recursive = TRUE)

saveRDS(
  list(ppv = ppv_res, summary = ppv_summary),
  file = here("output_data", "ppv_stan_results.rds")
)

cat("PPV simulation complete. Proportion of single-incident Y_new == 0:\n")
print(round(ppv_res$meta$prop_y_zero, 4))

# ==============================================================================
# 2. Helper Formatting Functions for CSV and Booktabs LaTeX Tables
# ==============================================================================

fmt_count_csv <- function(med, q25, q75, m, l95, u95, digits = 1) {
  fmt_num <- function(v, d) formatC(v, format = "f", digits = d, big.mark = ",")
  sprintf(
    "%s [%s-%s]; mean %s (%s-%s)",
    fmt_num(med, 0),
    fmt_num(q25, 0),
    fmt_num(q75, 0),
    fmt_num(m, digits),
    fmt_num(l95, 0),
    fmt_num(u95, 0)
  )
}

fmt_count_latex <- function(med, q25, q75, m, l95, u95, digits = 1) {
  fmt_num <- function(v, d) formatC(v, format = "f", digits = d, big.mark = ",")
  paste0(
    "\\makecell{",
    fmt_num(med, 0), " [", fmt_num(q25, 0), "--", fmt_num(q75, 0), "] \\\\ ",
    fmt_num(m, digits), " (", fmt_num(l95, 0), "--", fmt_num(u95, 0), ")}"
  )
}

fmt_cost_csv <- function(med, q25, q75, m, l95, u95) {
  ifelse(
    is.na(med),
    NA_character_,
    sprintf(
      "%s [%s-%s]; mean %s (%s-%s)",
      scales::comma(round(med)),
      scales::comma(round(q25)),
      scales::comma(round(q75)),
      scales::comma(round(m)),
      scales::comma(round(l95)),
      scales::comma(round(u95))
    )
  )
}

fmt_cost_latex <- function(med, q25, q75, m, l95, u95) {
  ifelse(
    is.na(med),
    "---",
    paste0(
      "\\makecell{",
      scales::comma(round(med)), " [",
      scales::comma(round(q25)), "--",
      scales::comma(round(q75)), "] \\\\ ",
      scales::comma(round(m)), " (",
      scales::comma(round(l95)), "--",
      scales::comma(round(u95)), ")}"
    )
  )
}

fmt_pct <- function(p, latex = FALSE) {
  if (latex) {
    ifelse(is.na(p), "---", sprintf("%.1f\\%%", 100 * p))
  } else {
    ifelse(is.na(p), NA_character_, sprintf("%.1f%%", 100 * p))
  }
}

setting_to_latex <- function(x) {
  dplyr::case_when(
    x == "Hospital/clinic/care centre" ~
      "\\makecell[l]{Hospital/clinic/ \\\\ care centre*}",
    x == "Overall (any incident)" ~
      "\\textbf{\\makecell[l]{Overall \\\\ (any incident)}}",
    x == "Total" ~ "\\textbf{Service-wide Total\\textdagger}",
    x == "New setting (hierarchical)" ~
      "\\textbf{\\makecell[l]{New setting \\\\ (hierarchical)}}",
    TRUE ~ x
  )
}

# ==============================================================================
# 3. Table A: Single Future Outbreak Investigation (Per-Incident PPV)
# ==============================================================================

inc_order <- c(
  setting_labels,
  "Overall (any incident)",
  "New setting (hierarchical)"
)

get_metric_slice <- function(df, metric_name, order_vec) {
  sub <- df[df$metric == metric_name, , drop = FALSE]
  idx <- match(order_vec, sub$setting)
  out <- sub[idx, , drop = FALSE]
  out$setting <- order_vec
  out
}

s_inc_y <- get_metric_slice(ppv_summary$per_incident, "Y", inc_order)
s_inc_scr <- get_metric_slice(ppv_summary$per_incident, "SCR", inc_order)
s_inc_ltbi <- get_metric_slice(ppv_summary$per_incident, "LTBI", inc_order)
s_inc_cost <- get_metric_slice(ppv_summary$per_incident, "cost", inc_order)
s_inc_exc <- ppv_summary$exceedance_per_incident[
  match(inc_order, ppv_summary$exceedance_per_incident$setting),
  ,
  drop = FALSE
]

tab_ppv_inc_csv <- data.frame(
  setting = inc_order,
  n_identify = fmt_count_csv(
    s_inc_y$median, s_inc_y$q25, s_inc_y$q75,
    s_inc_y$mean, s_inc_y$q025, s_inc_y$q975
  ),
  n_screen = fmt_count_csv(
    s_inc_scr$median, s_inc_scr$q25, s_inc_scr$q75,
    s_inc_scr$mean, s_inc_scr$q025, s_inc_scr$q975
  ),
  n_ltbi = fmt_count_csv(
    s_inc_ltbi$median, s_inc_ltbi$q25, s_inc_ltbi$q75,
    s_inc_ltbi$mean, s_inc_ltbi$q025, s_inc_ltbi$q975
  ),
  prob_ltbi_ge1 = fmt_pct(s_inc_exc$prob_ltbi_ge1, latex = FALSE),
  cost_per_incident_gbp = fmt_cost_csv(
    s_inc_cost$median, s_inc_cost$q25, s_inc_cost$q75,
    s_inc_cost$mean, s_inc_cost$q025, s_inc_cost$q975
  ),
  stringsAsFactors = FALSE
)

write.csv(
  tab_ppv_inc_csv,
  file = here("output_data", "ppv_per_incident_table.csv"),
  row.names = FALSE
)

tab_ppv_inc_latex <- data.frame(
  Setting = setting_to_latex(inc_order),
  n_identify = fmt_count_latex(
    s_inc_y$median, s_inc_y$q25, s_inc_y$q75,
    s_inc_y$mean, s_inc_y$q025, s_inc_y$q975
  ),
  n_screen = fmt_count_latex(
    s_inc_scr$median, s_inc_scr$q25, s_inc_scr$q75,
    s_inc_scr$mean, s_inc_scr$q025, s_inc_scr$q975
  ),
  n_ltbi = fmt_count_latex(
    s_inc_ltbi$median, s_inc_ltbi$q25, s_inc_ltbi$q75,
    s_inc_ltbi$mean, s_inc_ltbi$q025, s_inc_ltbi$q975
  ),
  prob_ltbi_ge1 = fmt_pct(s_inc_exc$prob_ltbi_ge1, latex = TRUE),
  cost_per_incident = fmt_cost_latex(
    s_inc_cost$median, s_inc_cost$q25, s_inc_cost$q75,
    s_inc_cost$mean, s_inc_cost$q025, s_inc_cost$q975
  ),
  stringsAsFactors = FALSE
)

latex_ppv_inc <- kable(
  tab_ppv_inc_latex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  linesep = c("", "", "", "", "\\midrule", "", ""),
  col.names = c(
    "\\textbf{Setting}",
    "\\textbf{\\makecell{No. eligible \\\\ (identified)}}",
    "\\textbf{\\makecell{No. \\\\ screened}}",
    "\\textbf{\\makecell{No. LTBI \\\\ positive}}",
    "\\textbf{\\makecell{$P(\\text{LTBI} \\ge 1)$}}",
    "\\textbf{\\makecell{Cost per \\\\ incident (\\pounds)}}"
  ),
  caption = paste(
    "Posterior predictive distributions for a single future TB outbreak",
    "contact investigation by setting, incidence-weighted overall mixture,",
    "and hierarchical new/unspecified setting. Top row of each cell reports",
    "median [IQR]; bottom row reports mean (95\\% prediction interval).",
    "*Hospital/clinic/care centre incidents are UKHSA/IPC-led and excluded",
    "from TB Service costing."
  ),
  label = "ppv-per-incident",
  align = "lccccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_ppv_inc),
  here("output_data", "ppv_per_incident_table.tex")
)

# ==============================================================================
# 4. Table B: Full Future Year Workload & Budget (Compound Annual PPV)
# ==============================================================================

ann_order <- c(
  setting_labels,
  "Total",
  "New setting (hierarchical)"
)

s_ann_inc <- get_metric_slice(ppv_summary$annual, "incidents", ann_order)
s_ann_y <- get_metric_slice(ppv_summary$annual, "Y", ann_order)
s_ann_scr <- get_metric_slice(ppv_summary$annual, "SCR", ann_order)
s_ann_ltbi <- get_metric_slice(ppv_summary$annual, "LTBI", ann_order)
s_ann_cost <- get_metric_slice(ppv_summary$annual, "cost", ann_order)

tab_ppv_ann_csv <- data.frame(
  setting = ann_order,
  n_incidents = fmt_count_csv(
    s_ann_inc$median, s_ann_inc$q25, s_ann_inc$q75,
    s_ann_inc$mean, s_ann_inc$q025, s_ann_inc$q975
  ),
  n_identify = fmt_count_csv(
    s_ann_y$median, s_ann_y$q25, s_ann_y$q75,
    s_ann_y$mean, s_ann_y$q025, s_ann_y$q975
  ),
  n_screen = fmt_count_csv(
    s_ann_scr$median, s_ann_scr$q25, s_ann_scr$q75,
    s_ann_scr$mean, s_ann_scr$q025, s_ann_scr$q975
  ),
  n_ltbi = fmt_count_csv(
    s_ann_ltbi$median, s_ann_ltbi$q25, s_ann_ltbi$q75,
    s_ann_ltbi$mean, s_ann_ltbi$q025, s_ann_ltbi$q975
  ),
  annual_cost_gbp = fmt_cost_csv(
    s_ann_cost$median, s_ann_cost$q25, s_ann_cost$q75,
    s_ann_cost$mean, s_ann_cost$q025, s_ann_cost$q975
  ),
  stringsAsFactors = FALSE
)

write.csv(
  tab_ppv_ann_csv,
  file = here("output_data", "ppv_annual_table.csv"),
  row.names = FALSE
)

tab_ppv_ann_latex <- data.frame(
  Setting = setting_to_latex(ann_order),
  n_incidents = fmt_count_latex(
    s_ann_inc$median, s_ann_inc$q25, s_ann_inc$q75,
    s_ann_inc$mean, s_ann_inc$q025, s_ann_inc$q975
  ),
  n_identify = fmt_count_latex(
    s_ann_y$median, s_ann_y$q25, s_ann_y$q75,
    s_ann_y$mean, s_ann_y$q025, s_ann_y$q975
  ),
  n_screen = fmt_count_latex(
    s_ann_scr$median, s_ann_scr$q25, s_ann_scr$q75,
    s_ann_scr$mean, s_ann_scr$q025, s_ann_scr$q975
  ),
  n_ltbi = fmt_count_latex(
    s_ann_ltbi$median, s_ann_ltbi$q25, s_ann_ltbi$q75,
    s_ann_ltbi$mean, s_ann_ltbi$q025, s_ann_ltbi$q975
  ),
  annual_cost = fmt_cost_latex(
    s_ann_cost$median, s_ann_cost$q25, s_ann_cost$q75,
    s_ann_cost$mean, s_ann_cost$q025, s_ann_cost$q975
  ),
  stringsAsFactors = FALSE
)

latex_ppv_ann <- kable(
  tab_ppv_ann_latex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  linesep = c("", "", "", "", "\\midrule", "", ""),
  col.names = c(
    "\\textbf{Setting}",
    "\\textbf{\\makecell{Annual \\\\ incidents}}",
    "\\textbf{\\makecell{Annual \\\\ eligible}}",
    "\\textbf{\\makecell{Annual \\\\ screened}}",
    "\\textbf{\\makecell{Annual LTBI \\\\ positive}}",
    "\\textbf{\\makecell{Annual total \\\\ cost (\\pounds)}}"
  ),
  caption = paste(
    "Compound annual posterior predictive distributions for a full future",
    "year (summing independent simulated incidents within a shared future",
    "year) by setting, service-wide total, and hierarchical new/unspecified",
    "setting. Top row reports median [IQR]; bottom row reports mean (95\\%",
    "prediction interval). *Hospital/clinic/care centre excluded from TB",
    "Service costing. \\textdagger Service-wide Total sums all 5 settings for",
    "epidemiology and the 4 non-hospital settings for TB Service cost."
  ),
  label = "ppv-annual",
  align = "lccccc"
) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_ppv_ann),
  here("output_data", "ppv_annual_table.tex")
)

# ==============================================================================
# 5. Table C: Tail Risk & Contingency Budget Planning
# ==============================================================================

exc_inc <- ppv_summary$exceedance_per_incident
exc_ann <- ppv_summary$exceedance_annual

tab_exc_csv <- bind_rows(
  exc_inc |>
    mutate(
      horizon = "Single future incident",
      q90_cost_gbp = round(cost_q90),
      q95_cost_gbp = round(cost_q95),
      prob_y_ge50 = round(100 * prob_y_ge50, 1),
      prob_y_ge100 = round(100 * prob_y_ge100, 1),
      prob_cost_gt5k = round(100 * prob_cost_gt5000, 1),
      prob_cost_gt10k = round(100 * prob_cost_gt10000, 1),
      prob_cost_gt20k = round(100 * prob_cost_gt20000, 1)
    ) |>
    select(
      horizon, setting, prob_y_ge50, prob_y_ge100,
      prob_cost_gt5k, prob_cost_gt10k, prob_cost_gt20k,
      q90_cost_gbp, q95_cost_gbp
    ),
  exc_ann |>
    mutate(
      horizon = "Full future year",
      q90_cost_gbp = round(annual_cost_q90),
      q95_cost_gbp = round(annual_cost_q95),
      prob_zero_incidents = round(100 * prob_zero_incidents, 1),
      prob_cost_gt50k = round(100 * prob_annual_cost_gt50000, 1),
      prob_cost_gt100k = round(100 * prob_annual_cost_gt100000, 1),
      prob_cost_gt150k = round(100 * prob_annual_cost_gt150000, 1)
    ) |>
    select(
      horizon, setting, prob_zero_incidents,
      prob_cost_gt50k, prob_cost_gt100k, prob_cost_gt150k,
      q90_cost_gbp, q95_cost_gbp
    )
)

write.csv(
  tab_exc_csv,
  file = here("output_data", "ppv_exceedance_table.csv"),
  row.names = FALSE
)

fmt_gbp_tex <- function(x) {
  ifelse(is.na(x), "---", scales::comma(round(x)))
}

exc_inc_tex <- data.frame(
  Setting = setting_to_latex(exc_inc$setting),
  col1 = fmt_pct(exc_inc$prob_y_ge50, latex = TRUE),
  col2 = fmt_pct(exc_inc$prob_y_ge100, latex = TRUE),
  col3 = fmt_pct(exc_inc$prob_cost_gt5000, latex = TRUE),
  col4 = fmt_pct(exc_inc$prob_cost_gt10000, latex = TRUE),
  col5 = fmt_pct(exc_inc$prob_cost_gt20000, latex = TRUE),
  col6 = paste0(
    fmt_gbp_tex(exc_inc$cost_q90), " / ", fmt_gbp_tex(exc_inc$cost_q95)
  ),
  stringsAsFactors = FALSE
)
exc_inc_tex$col6[is.na(exc_inc$cost_q90)] <- "---"

exc_ann_tex <- data.frame(
  Setting = setting_to_latex(exc_ann$setting),
  col1 = fmt_pct(exc_ann$prob_zero_incidents, latex = TRUE),
  col2 = "---",
  col3 = fmt_pct(exc_ann$prob_annual_cost_gt50000, latex = TRUE),
  col4 = fmt_pct(exc_ann$prob_annual_cost_gt100000, latex = TRUE),
  col5 = fmt_pct(exc_ann$prob_annual_cost_gt150000, latex = TRUE),
  col6 = paste0(
    fmt_gbp_tex(exc_ann$annual_cost_q90), " / ", fmt_gbp_tex(exc_ann$annual_cost_q95)
  ),
  stringsAsFactors = FALSE
)
exc_ann_tex$col6[is.na(exc_ann$annual_cost_q90)] <- "---"

exc_combined_tex <- rbind(exc_inc_tex, exc_ann_tex)

latex_ppv_exc <- kable(
  exc_combined_tex,
  format = "latex",
  escape = FALSE,
  booktabs = TRUE,
  col.names = c(
    "\\textbf{Setting}",
    "\\textbf{\\makecell{$P(Y \\ge 50)$ / \\\\ $P(\\text{Inc}=0)$}}",
    "\\textbf{\\makecell{$P(Y \\ge 100)$}}",
    "\\textbf{\\makecell{$P(C > \\pounds 5\\text{k})$ / \\\\ $P(C > \\pounds 50\\text{k})$}}",
    "\\textbf{\\makecell{$P(C > \\pounds 10\\text{k})$ / \\\\ $P(C > \\pounds 100\\text{k})$}}",
    "\\textbf{\\makecell{$P(C > \\pounds 20\\text{k})$ / \\\\ $P(C > \\pounds 150\\text{k})$}}",
    "\\textbf{\\makecell{90th / 95th \\\\ Cost (\\pounds)}}"
  ),
  caption = paste(
    "Posterior predictive tail risk and contingency planning thresholds.",
    "Panel A reports single future outbreak exceedance probabilities (cost",
    "thresholds \\pounds 5k, \\pounds 10k, \\pounds 20k) and upper cost",
    "percentiles. Panel B reports full future year probability of zero",
    "incidents and annual budget exceedance probabilities (\\pounds 50k,",
    "\\pounds 100k, \\pounds 150k). *Hospital/clinic/care centre excluded from",
    "TB Service costing. \\textdagger Service-wide Total sums all 5 settings",
    "for epidemiology and the 4 non-hospital settings for TB Service cost."
  ),
  label = "ppv-exceedance",
  align = "lcccccc"
) |>
  pack_rows("Panel A: Single Future Outbreak Investigation", 1, nrow(exc_inc_tex)) |>
  pack_rows(
    "Panel B: Full Future Year (Compound Annual)",
    nrow(exc_inc_tex) + 1,
    nrow(exc_combined_tex)
  ) |>
  kable_styling(latex_options = "hold_position")

writeLines(
  as.character(latex_ppv_exc),
  here("output_data", "ppv_exceedance_table.tex")
)

# ==============================================================================
# 6. Figure 1 (GitHub Issue #2): Posterior Expected vs. Posterior Predictive
#    6-Panel Setting + Pooled + Hierarchical Forest Comparison
# ==============================================================================

inc_plot_order <- c(
  "Overall (any incident)",
  "New setting (hierarchical)",
  setting_labels
)
ann_plot_order <- c(
  "Total",
  "New setting (hierarchical)",
  setting_labels
)

strip_y_axis <- theme(
  axis.text.y = element_blank(),
  axis.ticks.y = element_blank()
)

fp_y_inc <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$Y_per_inc,
  predictive_mat = ppv_res$per_incident$Y,
  title = "A. Identified per Incident",
  x_label = "Contacts (pseudo-log scale)",
  setting_order = inc_plot_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "pseudo_log",
    breaks = c(0, 5, 20, 50, 150, 300)
  )

fp_scr_inc <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$SCR_per_inc,
  predictive_mat = ppv_res$per_incident$SCR,
  title = "B. Screened per Incident",
  x_label = "Contacts (pseudo-log scale)",
  setting_order = inc_plot_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "pseudo_log",
    breaks = c(0, 5, 20, 50, 150, 300)
  ) +
  strip_y_axis

fp_ltbi_inc <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$LTBI_per_inc,
  predictive_mat = ppv_res$per_incident$LTBI,
  title = "C. LTBI Positive per Incident",
  x_label = "Contacts (pseudo-log scale)",
  setting_order = inc_plot_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "pseudo_log",
    breaks = c(0, 1, 5, 15, 50)
  ) +
  strip_y_axis

fp_inc_ann <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$incidents,
  predictive_mat = ppv_res$annual$incidents,
  title = "D. Annual Incidents",
  x_label = "Incidents per year",
  setting_order = ann_plot_order,
  point_stat = "both"
)

fp_scr_ann <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$SCR_annual,
  predictive_mat = ppv_res$annual$SCR,
  title = "E. Annual Screened",
  x_label = "Contacts per year (pseudo-log)",
  setting_order = ann_plot_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "pseudo_log",
    breaks = c(0, 20, 100, 500, 2000),
    labels = scales::comma
  ) +
  strip_y_axis

fp_ltbi_ann <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$LTBI_annual,
  predictive_mat = ppv_res$annual$LTBI,
  title = "F. Annual LTBI Positive",
  x_label = "LTBI cases per year (pseudo-log)",
  setting_order = ann_plot_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "pseudo_log",
    breaks = c(0, 2, 10, 50, 200)
  ) +
  strip_y_axis

fig_forest_comp <- (
  (fp_y_inc | fp_scr_inc | fp_ltbi_inc) /
    (fp_inc_ann | fp_scr_ann | fp_ltbi_ann)
) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Posterior Expected vs. Posterior Predictive TB Outbreak Cascade",
    subtitle = paste(
      "Circle = median; diamond = mean; thick bars = 50% interval (IQR); thin",
      "bars = 95% interval (CrI / PI). Top: single incident; bottom: full year."
    ),
    theme = theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 11, colour = "grey30"),
      legend.position = "bottom"
    )
  ) &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "forest_plot_setting_predictive_comparison.png"),
  plot = fig_forest_comp,
  width = 16,
  height = 10,
  dpi = 300
)

# ==============================================================================
# 7. Figure 2: Posterior Expected vs. Posterior Predictive Cost Comparison
# ==============================================================================

cost_inc_order <- c(
  "Overall (any incident)",
  "New setting (hierarchical)",
  setting_labels[cost_setting_idx]
)
cost_ann_order <- c(
  "Total",
  "New setting (hierarchical)",
  setting_labels[cost_setting_idx]
)

ann_cost_trans <- scales::transform_pseudo_log(sigma = 2500, base = 10)
gbp_short <- scales::label_dollar(
  prefix = "\u00A3",
  scale_cut = scales::cut_short_scale()
)

fp_cost_inc <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$cost_per_inc,
  predictive_mat = ppv_res$per_incident$cost,
  title = "A. Single Future Outbreak Cost",
  x_label = "Cost per incident (GBP, log10 scale)",
  setting_order = cost_inc_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = "log10",
    breaks = c(1000, 2000, 5000, 10000, 20000),
    labels = gbp_short
  )

fp_cost_ann <- stan_forest_plot_comparison(
  expected_mat = ppv_res$expected$cost_annual,
  predictive_mat = ppv_res$annual$cost,
  title = "B. Full Future Year Total Cost (Compound)",
  x_label = "Annual cost (GBP, pseudo-log scale)",
  setting_order = cost_ann_order,
  point_stat = "both"
) +
  scale_x_continuous(
    transform = ann_cost_trans,
    breaks = c(0, 5000, 20000, 50000, 100000, 200000),
    labels = gbp_short
  )

fig_cost_comp <- (fp_cost_inc | fp_cost_ann) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Posterior Expected vs. Posterior Predictive TB Service Cost",
    subtitle = paste(
      "Circle = median; diamond = mean; thick bars = 50% interval; thin bars =",
      "95% interval. Hospital/clinic/care centre excluded (UKHSA/IPC-led)."
    ),
    theme = theme(
      plot.title = element_text(size = 15, face = "bold"),
      plot.subtitle = element_text(size = 11, colour = "grey30"),
      legend.position = "bottom"
    )
  ) &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "ppv_cost_comparison_forest.png"),
  plot = fig_cost_comp,
  width = 14,
  height = 6.5,
  dpi = 300
)

# ==============================================================================
# 8. Figure 3: Single Future Outbreak Predictive Distributions (Half-Eye Plots)
# ==============================================================================

pivot_ppv_mat <- function(mat, order_vec) {
  as.data.frame(mat) |>
    pivot_longer(everything(), names_to = "Setting", values_to = "value") |>
    mutate(
      Group = case_when(
        Setting %in% c("Overall (any incident)", "Total") ~ "Pooled / Total",
        Setting == "New setting (hierarchical)" ~ "Hierarchical",
        TRUE ~ "Observed Setting"
      ),
      Setting = factor(Setting, levels = rev(order_vec))
    )
}

dist_fills <- c(
  "Observed Setting" = "#4E79A7",
  "Pooled / Total" = "#E15759",
  "Hierarchical" = "#76B7B2"
)

build_dist_panel <- function(
  mat, order_vec, title, x_label, x_breaks, x_labels = scales::comma,
  mode = c("hurdle_log10", "discrete_linear"),
  q_clip = 0.995, x_min_log = NULL, x_max_override = NULL, hide_y = FALSE,
  slab_adjust = 1.0
) {
  mode <- match.arg(mode)
  df <- pivot_ppv_mat(mat, order_vec)

  if (mode == "discrete_linear") {
    upper_clip <- if (!is.null(x_max_override)) {
      x_max_override
    } else {
      stats::quantile(df$value, q_clip, na.rm = TRUE)
    }

    mean_df <- df |>
      group_by(Setting, Group) |>
      summarise(mean_val = mean(value, na.rm = TRUE), .groups = "drop")

    p <- ggplot(df, aes(x = value, y = Setting, fill = Group)) +
      ggdist::stat_histinterval(
        .width = c(0.50, 0.95),
        point_interval = "median_qi",
        slab_alpha = 0.72,
        interval_colour = "#1A1A1A",
        point_colour = "#1A1A1A",
        point_size = 2.0,
        normalize = "groups",
        breaks = ggdist::breaks_fixed(width = 1),
        align = "center"
      ) +
      geom_point(
        data = mean_df,
        aes(x = mean_val, y = Setting),
        inherit.aes = FALSE,
        shape = 23,
        size = 2.4,
        fill = "white",
        colour = "#1A1A1A",
        stroke = 0.9
      ) +
      scale_fill_manual(values = dist_fills, name = NULL) +
      scale_x_continuous(breaks = x_breaks, labels = x_labels) +
      coord_cartesian(xlim = c(-0.5, upper_clip)) +
      labs(title = title, x = x_label, y = NULL) +
      theme_bw(base_size = 11) +
      theme(
        plot.title = element_text(size = 12, face = "bold"),
        panel.grid.minor = element_blank(),
        legend.position = "bottom"
      )

    if (hide_y) {
      p <- p + strip_y_axis
    }
    return(p)
  }

  # Hurdle log10 mode: smooth density slab & intervals on positive draws (value > 0),
  # with explicit P(0) label at left edge wherever P(value == 0) >= 0.5%
  df_pos <- df |> filter(value > 0)
  upper_clip <- if (!is.null(x_max_override)) {
    x_max_override
  } else {
    stats::quantile(df_pos$value, q_clip, na.rm = TRUE)
  }
  lower_lim <- if (!is.null(x_min_log)) {
    x_min_log
  } else {
    min(x_breaks[x_breaks > 0])
  }

  zero_df <- df |>
    group_by(Setting) |>
    summarise(p_zero = mean(value == 0, na.rm = TRUE), .groups = "drop") |>
    filter(p_zero >= 0.005) |>
    mutate(label = sprintf("P(0)=%.1f%%", 100 * p_zero))

  mean_df <- df_pos |>
    group_by(Setting, Group) |>
    summarise(mean_val = mean(value, na.rm = TRUE), .groups = "drop")

  p <- ggplot(df_pos, aes(x = value, y = Setting, fill = Group)) +
    ggdist::stat_halfeye(
      .width = c(0.50, 0.95),
      point_interval = "median_qi",
      density = "unbounded",
      adjust = slab_adjust,
      slab_alpha = 0.72,
      interval_colour = "#1A1A1A",
      point_colour = "#1A1A1A",
      point_size = 2.0,
      normalize = "groups"
    ) +
    geom_point(
      data = mean_df,
      aes(x = mean_val, y = Setting),
      inherit.aes = FALSE,
      shape = 23,
      size = 2.4,
      fill = "white",
      colour = "#1A1A1A",
      stroke = 0.9
    ) +
    scale_fill_manual(values = dist_fills, name = NULL) +
    scale_x_continuous(
      transform = "log10",
      breaks = x_breaks,
      labels = x_labels
    ) +
    coord_cartesian(xlim = c(lower_lim, upper_clip)) +
    labs(title = title, x = x_label, y = NULL) +
    theme_bw(base_size = 11) +
    theme(
      plot.title = element_text(size = 12, face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )

  if (nrow(zero_df) > 0L) {
    p <- p +
      geom_text(
        data = zero_df,
        aes(x = lower_lim, y = Setting, label = label),
        inherit.aes = FALSE,
        hjust = 0,
        vjust = -0.35,
        size = 2.8,
        colour = "grey30",
        fontface = "italic"
      )
  }

  if (hide_y) {
    p <- p + strip_y_axis
  }
  p
}

p_dist_y_inc <- build_dist_panel(
  ppv_res$per_incident$Y,
  inc_plot_order,
  title = "A. Contacts Identified per Outbreak (Y > 0)",
  x_label = "Identified contacts (log10 scale)",
  x_breaks = c(1, 5, 20, 50, 150, 400),
  mode = "hurdle_log10",
  x_min_log = 1,
  slab_adjust = 1.3
)

p_dist_scr_inc <- build_dist_panel(
  ppv_res$per_incident$SCR,
  inc_plot_order,
  title = "B. Contacts Screened per Outbreak (SCR > 0)",
  x_label = "Screened contacts (log10 scale)",
  x_breaks = c(1, 5, 20, 50, 150, 400),
  mode = "hurdle_log10",
  x_min_log = 1,
  hide_y = TRUE,
  slab_adjust = 1.3
)

p_dist_ltbi_inc <- build_dist_panel(
  ppv_res$per_incident$LTBI,
  inc_plot_order,
  title = "C. LTBI-Positive Contacts per Outbreak",
  x_label = "LTBI cases (discrete counts)",
  x_breaks = seq(0, 15, by = 3),
  mode = "discrete_linear",
  x_max_override = 15
)

p_dist_cost_inc <- build_dist_panel(
  ppv_res$per_incident$cost,
  cost_inc_order,
  title = "D. TB Service Cost per Outbreak",
  x_label = "Cost per incident (GBP, log10 scale)",
  x_breaks = c(1000, 2000, 5000, 10000, 25000),
  x_labels = gbp_short,
  mode = "hurdle_log10",
  x_min_log = 700
)

fig_inc_dist <- (
  (p_dist_y_inc | p_dist_scr_inc) /
    (p_dist_ltbi_inc | p_dist_cost_inc)
) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Posterior Predictive Distributions: Single Future TB Outbreak Investigation",
    subtitle = paste(
      "Circle = median; diamond = mean; thick/thin bars = 50%/95% intervals.",
      "Log-scale panels show positive realizations (>0) with P(0) annotated where >= 0.5%."
    ),
    theme = theme(
      plot.title = element_text(size = 15, face = "bold"),
      plot.subtitle = element_text(size = 10.5, colour = "grey30")
    )
  ) &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "ppv_per_incident_distributions.png"),
  plot = fig_inc_dist,
  width = 14,
  height = 10,
  dpi = 300
)

# ==============================================================================
# 9. Figure 4: Full Future Year Predictive Distributions (Compound Annual)
# ==============================================================================

p_dist_inc_ann <- build_dist_panel(
  ppv_res$annual$incidents,
  ann_plot_order,
  title = "A. Annual Incidents",
  x_label = "Incidents per year (discrete counts)",
  x_breaks = seq(0, 45, by = 10),
  mode = "discrete_linear"
)

p_dist_scr_ann <- build_dist_panel(
  ppv_res$annual$SCR,
  ann_plot_order,
  title = "B. Annual Contacts Screened (Active Years > 0)",
  x_label = "Screened contacts per year (log10 scale)",
  x_breaks = c(5, 20, 100, 400, 1500),
  mode = "hurdle_log10",
  x_min_log = 2,
  hide_y = TRUE
)

p_dist_ltbi_ann <- build_dist_panel(
  ppv_res$annual$LTBI,
  ann_plot_order,
  title = "C. Annual LTBI-Positive Contacts",
  x_label = "LTBI cases per year (discrete counts)",
  x_breaks = seq(0, 120, by = 20),
  mode = "discrete_linear",
  x_max_override = 110
)

tot_exp_mean <- mean(ppv_res$expected$cost_annual[, "Total"])
tot_q90 <- stats::quantile(ppv_res$annual$cost[, "Total"], 0.90)
tot_q95 <- stats::quantile(ppv_res$annual$cost[, "Total"], 0.95)

p_dist_cost_ann <- build_dist_panel(
  ppv_res$annual$cost,
  cost_ann_order,
  title = "D. Annual TB Service Budget (Active Years > £0)",
  x_label = "Annual cost (GBP, log10 scale)",
  x_breaks = c(2000, 5000, 15000, 50000, 100000, 200000),
  x_labels = gbp_short,
  mode = "hurdle_log10",
  x_min_log = 1200
) +
  geom_vline(
    xintercept = tot_exp_mean,
    linetype = "dashed",
    colour = "#1C366B",
    linewidth = 0.6
  ) +
  geom_vline(
    xintercept = tot_q90,
    linetype = "dotted",
    colour = "#B22222",
    linewidth = 0.7
  ) +
  labs(
    caption = sprintf(
      "Vertical lines (Service-wide Total, P(0)=0%%): dashed navy = Expected mean (\u00A3%s); dotted red = 90th pct (\u00A3%s; 95th = \u00A3%s).",
      scales::comma(round(tot_exp_mean)),
      scales::comma(round(tot_q90)),
      scales::comma(round(tot_q95))
    )
  )

fig_ann_dist <- (
  (p_dist_inc_ann | p_dist_scr_ann) /
    (p_dist_ltbi_ann | p_dist_cost_ann)
) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Posterior Predictive Distributions: Full Future Year (Compound Annual)",
    subtitle = paste(
      "Circle = median; diamond = mean; thick/thin bars = 50%/95% intervals.",
      "Log-scale panels show positive realizations (>0) with P(0) annotated where >= 0.5%."
    ),
    theme = theme(
      plot.title = element_text(size = 15, face = "bold"),
      plot.subtitle = element_text(size = 10.5, colour = "grey30")
    )
  ) &
  theme(legend.position = "bottom")

ggsave(
  here("plots", "ppv_annual_distributions.png"),
  plot = fig_ann_dist,
  width = 14,
  height = 10,
  dpi = 300
)

# ==============================================================================
# 10. Figure 5: Cost Exceedance Probability Curves (Contingency Planning)
# ==============================================================================

build_exceedance_df <- function(mat, grid_x) {
  bind_rows(lapply(colnames(mat), function(st) {
    vals <- mat[, st]
    data.frame(
      Setting = st,
      threshold = grid_x,
      prob_exceed = vapply(grid_x, function(t) mean(vals > t, na.rm = TRUE), numeric(1)),
      stringsAsFactors = FALSE
    )
  }))
}

exc_palette <- c(
  "Commercial" = "#1B9E77",
  "Education" = "#D95F02",
  "Factory/workplace" = "#7570B3",
  "Other" = "#E7298A",
  "Overall (any incident)" = "#1A1A1A",
  "Total" = "#1A1A1A",
  "New setting (hierarchical)" = "#666666"
)

exc_linetypes <- c(
  "Commercial" = "solid",
  "Education" = "solid",
  "Factory/workplace" = "solid",
  "Other" = "solid",
  "Overall (any incident)" = "solid",
  "Total" = "solid",
  "New setting (hierarchical)" = "dashed"
)

exc_linewidths <- c(
  "Commercial" = 0.9,
  "Education" = 0.9,
  "Factory/workplace" = 0.9,
  "Other" = 0.9,
  "Overall (any incident)" = 1.3,
  "Total" = 1.3,
  "New setting (hierarchical)" = 1.1
)

df_exc_inc <- build_exceedance_df(
  ppv_res$per_incident$cost,
  seq(0, 25000, by = 250)
) |>
  mutate(Setting = factor(Setting, levels = cost_inc_order))

p_exc_inc <- ggplot(
  df_exc_inc,
  aes(
    x = threshold,
    y = prob_exceed,
    colour = Setting,
    linetype = Setting,
    linewidth = Setting
  )
) +
  geom_line() +
  geom_hline(yintercept = c(0.10, 0.05), linetype = "dotted", colour = "grey50") +
  geom_vline(xintercept = c(5000, 10000, 20000), linetype = "dotted", colour = "grey75") +
  scale_colour_manual(values = exc_palette) +
  scale_linetype_manual(values = exc_linetypes) +
  scale_linewidth_manual(values = exc_linewidths) +
  scale_x_continuous(
    labels = scales::label_dollar(prefix = "\u00A3", accuracy = 1),
    breaks = seq(0, 25000, by = 5000)
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    title = "A. Single Future Outbreak Cost Exceedance",
    x = "Cost threshold per outbreak (GBP)",
    y = "Probability cost exceeds threshold",
    colour = NULL,
    linetype = NULL,
    linewidth = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    legend.position = "bottom"
  )

df_exc_ann <- build_exceedance_df(
  ppv_res$annual$cost,
  seq(0, 220000, by = 2000)
) |>
  mutate(Setting = factor(Setting, levels = cost_ann_order))

p_exc_ann <- ggplot(
  df_exc_ann,
  aes(
    x = threshold,
    y = prob_exceed,
    colour = Setting,
    linetype = Setting,
    linewidth = Setting
  )
) +
  geom_line() +
  geom_hline(yintercept = c(0.10, 0.05), linetype = "dotted", colour = "grey50") +
  geom_vline(xintercept = c(50000, 100000, 150000), linetype = "dotted", colour = "grey75") +
  scale_colour_manual(values = exc_palette) +
  scale_linetype_manual(values = exc_linetypes) +
  scale_linewidth_manual(values = exc_linewidths) +
  scale_x_continuous(
    labels = scales::label_dollar(prefix = "\u00A3", accuracy = 1),
    breaks = seq(0, 200000, by = 50000)
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    title = "B. Annual TB Service Budget Exceedance",
    x = "Annual budget threshold (GBP)",
    y = NULL,
    colour = NULL,
    linetype = NULL,
    linewidth = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    plot.title = element_text(size = 12, face = "bold"),
    legend.position = "bottom"
  )

fig_exceedance <- (p_exc_inc | p_exc_ann) +
  plot_annotation(
    title = "Posterior Predictive Cost Exceedance Curves for Contingency Planning",
    subtitle = paste(
      "Horizontal dotted lines mark 10% (90th percentile) and 5% (95th",
      "percentile) exceedance risk. Hospital/clinic/care centre excluded."
    ),
    theme = theme(
      plot.title = element_text(size = 15, face = "bold"),
      plot.subtitle = element_text(size = 11, colour = "grey30")
    )
  )

ggsave(
  here("plots", "ppv_cost_exceedance_curves.png"),
  plot = fig_exceedance,
  width = 14,
  height = 6.5,
  dpi = 300
)

cat("\nPosterior predictive tables and figures written to output_data/ and plots/.\n")
print(tab_ppv_inc_csv)
cat("\n")
print(tab_ppv_ann_csv)
