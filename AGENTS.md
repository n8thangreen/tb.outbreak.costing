# Global AGENTS.md

## R Conventions
- Follow tidyverse style (2-space indentation, `<-` for assignment, `snake_case`).
- Prefer explicit namespace calls (`pkg::fun()`) inside package code rather than `library()`.
- Use `testthat` edition 3; set explicit `tolerance` for floating-point or stochastic checks and fix seeds where needed.
- Never edit `NAMESPACE` or `man/*.Rd` by hand; regenerate via `devtools::document()`.
- Do not modify `DESCRIPTION` dependencies, version numbers, or public function signatures without flagging it first.

## Phased Execution & Commit Workflow
- Split multi-step plans into small, self-contained phases, each suitable for a single atomic git commit.
- For tasks with 3 or more phases, write the plan to `PLAN.md` using Markdown checkboxes (`- [ ] Phase 1: ...`) before editing code.
- **Execute one phase at a time.** After finishing a phase:
  1. Run relevant checks (`devtools::document()` if roxygen changed, plus targeted `devtools::test(filter = ...)`).
  2. Change that phase's checkbox in `PLAN.md` from `- [ ]` to `[-]` (ready for review).
  3. Summarise files changed and test results concisely, then **stop and wait for review**.
- Do not run `git commit` or begin the next phase until I explicitly confirm.
- Once I confirm a phase is committed, change its checkbox from `[-]` to `- [x]` in `PLAN.md` before starting the next phase.