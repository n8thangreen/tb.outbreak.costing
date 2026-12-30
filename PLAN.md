# Costing Simplification Plan (Plain Parameter List & Single Vectorized Engine)

Branch: `stan-migration-and-cleanup`

- [x] Phase 1: Refactor `R/config.R` to return a plain `params` list (removing `pkg_env` and active bindings), consolidate and natively vectorize the 7-stage costing engine in `R/VBA_converted.R` (moving RA helpers out of `R/functions.R`), delete duplicate `cost_incidents_vec()` from `R/posterior_predictive.R`, regenerate docs, and update unit tests
- [x] Phase 2: Update `scripts/costs_with_stan.R`, `scripts/dsa_costs.R`, `scripts/posterior_predictive_analysis.R`, and `scripts/model_data.R` to use explicit `params` list and verify numerical equivalence against existing CSVs
- [x] Phase 3: Update `README.md` examples, run full `devtools::document()`, `devtools::test()`, and `devtools::check()`, and commit/push
