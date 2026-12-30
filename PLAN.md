# Pathway Elicitation Integration Plan

Branch: `stan-migration-and-cleanup`

- [x] Phase 1: Add elicited pathway probabilities CSV, loader/sampler, updated Stage 1 RA & Stage 6 Extended Screening costing engine, regenerated docs, and unit tests
- [x] Phase 2: Migrate Stan PSA costing (`scripts/costs_with_stan.R`) and DSA (`scripts/dsa_costs.R`, including `p_ext_round_share` in `[0.20, 0.80]` and elicited 95% CrIs) to setting-specific elicited distributions, excluding `Hospital/clinic/care centre` from costing
- [x] Phase 3: Update `README.md`, run full `devtools::check()`, and update walkthrough summary
