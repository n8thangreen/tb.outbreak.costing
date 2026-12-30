# Posterior Predictive Value (PPV) Analysis Plan

Branch: `stan-migration-and-cleanup`

- [x] Phase 1: Core posterior predictive simulation & summary engine (`R/posterior_predictive.R`), regenerated docs, and unit tests (`tests/testthat/test-posterior-predictive.R`)
- [x] Phase 2: Stan forest plot comparison helper (`stan_forest_plot_comparison()` in `R/stan_forest_plot.R`, GitHub Issue #2), regenerated docs, and unit tests (`tests/testthat/test-forest-plots.R`)
- [x] Phase 3: Reproducible PPV analysis script (`scripts/posterior_predictive_analysis.R`), CSV/LaTeX tables (`output_data/ppv_*.csv`, `.tex`), publication figures (`plots/forest_plot_setting_predictive_comparison.png`, `plots/ppv_*.png`), and compound annual PPV fix in `scripts/costs_with_stan.R`
- [x] Phase 4: Update `README.md` pipeline documentation, run full `devtools::document()`, `devtools::test()`, and `devtools::check()`, and create final walkthrough summary
