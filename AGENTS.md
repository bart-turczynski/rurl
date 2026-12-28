# AGENTS.md

`rurl`: R package parsing, normalizing, cleaning, and joining URLs to WHATWG and RFC 3986 (`pslr` handles domains/PSL).

## Verification

Gate: local
Verify: .fleet-ci/gate auto
Hand tests: set `NOT_CRAN=true` (without it, `test_file()`/`test_dir()` skips 42 files and deletes `_snaps/`).

## Rules

- Standards execute literally; default `url_standard = "whatwg"` (ADR 0020): non-conformant output is a bug even if pinned by ADR, ruling, or test; conformance is not opt-in; compatibility covers API churn only.
- `NEWS.md`: user-visible changes only, one terse line (max 32 words), short standard clause, max one issue/MR ref, no housekeeping or `Internal` section (`news-terse` hook).
- `R/` text lookups: use `R/matching.R` (`match()`, `%in%`, `setdiff()`, `intersect()`); group with `.places_of_each()` or `match()` indices, not `factor()`, `split()`, `table()`, or `merge()`.
- Git follows the `agent-workflow` skill.
- Issues: [rurl GitLab Issues](https://gitlab.com/bart-turczynski/rurl/-/work_items) (cross-repo: `seor`); new issues `confidential=true`, label `status-todo` or `status-in-progress`; fp: read-only archive (moved issues keep fp ID).

For parse behavior, conformance posture, and rulings, see design/posture-card.md.
For parser internals, see ARCHITECTURE.md.
For workflow and frozen ADR constraints, see design/workflow.md.
For gates, CI tiers, lint deviations, and red-gate diagnosis, see design/verification.md.
For hook setup, reading a gate run, sibling-package tests, and known false alarms, see design/agent-workflow.md.
For the design tree, glossary, validation policy, release deltas, instrument traps, and oracle docs, see design/README.md.
