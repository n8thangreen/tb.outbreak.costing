## Bayesian TB Incident Contact Investigation Costing

[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

This repository contains the R package and analysis scripts for a Bayesian health-economic costing study of tuberculosis (TB) outbreak/incident contact investigations using data from the **Birmingham and Solihull TB Service** (2013–2020, 180 incidents across 5 settings).

### Quick Start

```bash
git clone https://github.com/n8thangreen/tb.outbreak.costing.git
```

In R:

```r
# Install core package dependencies
install.packages(c("devtools", "dplyr", "purrr", "ggplot2", "tidyr", "here",
                   "gridExtra", "tidybayes", "ggdist", "patchwork", "bayesplot",
                   "posterior", "scales", "knitr", "kableExtra", "BCEA", "RColorBrewer"))

# CmdStanR is required for fitting the Bayesian OLRE model
# install.packages("cmdstanr", repos = c("https://stan-dev.r-universe.dev", getOption("repos")))

# Load package for development
devtools::load_all(".")

# Run package unit tests
devtools::test()
```

---

### Overview

#### Background
Tuberculosis remains an important public health challenge in England. While most contact tracing involves small-scale household and social exposures, large-scale incident responses across commercial, educational, workplace, and healthcare settings require substantial public health resources.

#### Statistical & Costing Model
- **Epidemiology (`inst/stan/olre_tb_intensities.stan`)**: A unified Bayesian crossed random-effects (Year + Setting) model with Observation-Level Random Effects (OLRE) fit via CmdStanR, jointly modeling:
  1. Annual incident counts per year and setting (Poisson log-linear)
  2. Contacts identified per incident (Poisson log-linear + OLRE)
  3. Contacts screened conditional on identified (Binomial logit + OLRE)
  4. Contacts testing LTBI-positive conditional on screened (Binomial logit + OLRE)
- **Costing (`R/VBA_converted.R`, `R/config.R`, `R/functions.R`)**: Implements the 7-stage TB incident pathway (Stage 1 Phone/On-site Risk Assessment branching, Stage 2 Incident Management Meeting, Stage 3 On-site vs. Clinic-Invite Screening, Stage 4 Post-Screen Activities & LTBI Follow-up, Stage 5 Outcome Review Meeting, Stage 6 Extended Screening via clinic invite, and Inform & Advise responses) parameterized by setting-specific elicited pathway probability Beta distributions (`inst/extdata/pathway_probs.csv`).
  - `Hospital/clinic/care centre` incidents remain in the epidemiological Stan model and population count tables, but are **excluded from TB Service costing** because hospital outbreaks are led by UKHSA and Infection Prevention & Control (IPC).
  - Pathway probabilities for `Other` are modeled as an equal-weight linear pool (mixture) of `Education`, `Commercial`, and `Factory/workplace` (with widened concentration on `p_screen_incid`).

---

### Modular Drop-In Cost, Salary & Pathway CSVs

Parameters are separated into four focused CSV files under `inst/extdata/` so updated unit costs, NHS salaries, or elicited pathway distributions can be dropped in without editing R code:

| File | Contents |
|---|---|
| `inst/extdata/costs.csv` | Unit costs (IGRA blood test, nurse appointment, follow-up, phlebotomy, travel, TST, treatment) with `unit`, `year`, and `source` |
| `inst/extdata/salaries.csv` | Annual staff salaries (`*_outside_yr`) and employer pension/NI on-cost rates; hourly rates (`*_outside_hr`) are derived automatically from `d_actual_hrs` |
| `inst/extdata/operational_params.csv` | Working hours, staff activity durations (incl. `t_phone_preRA` and `t_phoneRA`), travel distance, daily screening capacity, `p_ext_round_share`, and fallback pathway defaults |
| `inst/extdata/pathway_probs.csv` | Setting-specific elicited pathway probabilities (`p_onsite_ra`, `p_second_visit_given_phone`, `p_screen_incid`, `p_onsite_screen`, `p_extended_screen`) with fitted `Beta(alpha, beta)` parameters |

To inspect active parameters, load drop-in CSVs, or run point-value / PSA pathway calculations:

```r
# View all current parameters with units and source years
get_parameters_table()

# Load custom drop-in unit costs / NHS salaries into a plain parameter list
params_2026 <- load_parameters(
  costs_file = "path/to/costs_2026.csv",
  salaries_file = "path/to/salaries_2026.csv"
)

# Inspect or sample setting-specific elicited pathway probabilities
load_pathway_probs()
get_pathway_means("Education")
sample_pathway_probs("Other", n = 1000, seed = 42)

# Point-value or vectorised costing using default or custom params
total_year_cost(1, 50, 40, 2, setting = "Commercial")
total_year_cost(1, 50, 40, 2, setting = "Commercial", params = params_2026)

# Out-of-sample posterior predictive simulation (single outbreak & compound annual)
fit_stan <- readRDS("output_data/stan_fit.rds")
stan_meta <- readRDS("output_data/stan_data.rds")
ppv_res <- simulate_posterior_predictive(fit_stan, stan_data = stan_meta$stan_data, seed = 2026L)
ppv_summary <- summarize_ppv(ppv_res)
stan_forest_plot_comparison(
  ppv_res$expected$cost_per_inc,
  ppv_res$per_incident$cost,
  title = "Single Future Outbreak Cost",
  x_label = "Cost (GBP)",
  point_stat = "both"
)
```

---

### Related Work

- **Original Excel / VBA model**: Originally implemented in Excel and VBA in [`tb_incident_contact_tracing_costing`](https://github.com/n8thangreen/tb_incident_contact_tracing_costing) and rewritten into R here for Bayesian modeling and extensibility.
- **Shiny app**: Interactive web app hosted at [incidentCostingShiny](https://n8thangreen.shinyapps.io/incidentCostingShiny/) (source: [`incidentCostingShiny`](https://github.com/n8thangreen/incidentCostingShiny)).

---

### Folder Structure

| Folder | Purpose |
|---|---|
| `R/` | Core R package costing functions, configuration loader, and plotting helpers |
| `inst/extdata/` | Modular drop-in CSVs (`costs.csv`, `salaries.csv`, `operational_params.csv`, `pathway_probs.csv`) |
| `inst/stan/` | Unified Stan OLRE model (`olre_tb_intensities.stan`) |
| `scripts/` | Reproducible Stan fitting, PPC, table, forest plot, PSA costing, and DSA scripts |
| `tests/` | `testthat` unit test suite |
| `input_data/` | Local cleaned datasets (`.gitignore`d; generated by `scripts/clean_raw_data.R`) |
| `output_data/` | Generated CSV/LaTeX summary tables and local `.rds` model outputs |
| `plots/` | Generated publication and PPC figures |
| `archive/` | Archived legacy Excel-era scripts and JAGS/BUGS model files |

---

### Reproducing the Stan Analysis Pipeline

From the project root in R (with `input_data/cleaned_data.csv` present):

1. **Fit the unified Stan OLRE model & generate PPC plots**:
   ```bash
   Rscript --vanilla scripts/stan_script_olre_tb_intensities.R
   ```
   Writes `output_data/stan_fit.rds`, `output_data/stan_data.rds`, and PPC figures in `plots/`.
2. **Generate paper population tables (per-incident & annual) and PPC forest plot**:
   ```bash
   Rscript --vanilla scripts/paper_main_stan_tables.R
   ```
3. **Generate posterior forest plots (year × setting & 6-panel setting summary)**:
   ```bash
   Rscript --vanilla scripts/stan_forest_plots.R
   ```
4. **Run Stan PSA costing, compound posterior predictive costing, cost tables, histograms, and CE-plane**:
   ```bash
   Rscript --vanilla scripts/costs_with_stan.R
   ```
5. **Run one-way deterministic sensitivity analysis (DSA) & tornado plots**:
   ```bash
   Rscript --vanilla scripts/dsa_costs.R
   ```
6. **Run out-of-sample posterior predictive (PPV) future outbreak analysis, tables, and plots**:
   ```bash
   Rscript --vanilla scripts/posterior_predictive_analysis.R
   ```
   Generates `output_data/ppv_stan_results.rds`, CSV/LaTeX tables (`ppv_per_incident_table`, `ppv_annual_table`, `ppv_exceedance_table`), and publication figures (`forest_plot_setting_predictive_comparison.png`, `ppv_cost_comparison_forest.png`, `ppv_per_incident_distributions.png`, `ppv_annual_distributions.png`, `ppv_cost_exceedance_curves.png`) across observed settings, service-wide pooled/total summaries, and hierarchical new-setting predictions.

---

### License

This repository is licensed under the GNU General Public License v3.0 (GPL-3.0). See the [LICENSE](LICENSE) file for details.

### Contact

For questions about the model or data, open an issue or contact `@n8thangreen` on GitHub.
