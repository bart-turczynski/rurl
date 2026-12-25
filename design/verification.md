# Verification: where each answer lives

This page is an index. The rationale lives in the header of each script, and is
not repeated here. Add a line when a new tool lands; do not summarize its header.
The one exception is the linter set, whose rationale is below because `.lintr`
cannot carry comments.

| Topic | Read |
|---|---|
| The tiers: what the local gate (T0, T1) and CI (T2, T3) run, the project settings CI needs, and the gaps the fleet-ci migration accepted | [`ci.md`](ci.md) |
| The local gate's steps, docs-tier exclusions, locales, test exclusions and allowed skips | `.fleet-ci.yml` |
| The manifest-gate runner's modes (`--gates`, `--list`, `--verbose`, `--release`), `watch = <regex>`, and what it does not cover | `tools/verify.R` header |
| Which manifest gates exist, and each gate's trigger and self-test | `tools/verify-manifest.yml` header |
| Which test files the gate also runs under `LC_ALL=C`, and why the rest wait for the weekly run | `.fleet-ci.yml`, the comment on `gate_locale_tests` |
| Why a new test file with non-ASCII text must be on that list | `tools/check-new-locale-tests.sh` header |
| The tests R CMD check skips because they read the source tree, run from it | `tools/check-source-tests.R` header |
| Why the gate rebuilds punycoder from source, and the libidn2 and fallback cells | `.fleet-ci.yml`, the comment on `variant`; [ci.md](ci.md), "Gaps accepted in the fleet-ci migration" |
| The pinned template, the package's switches and its `x-fossa` job | `.gitlab-ci.yml` header |
| Whether released dependencies can serve `DESCRIPTION` (needs the network; not in the gate) | `tools/dependency-resolvability-gate.R` header |
| `cran-comments.md`: offline half in the gate, `--online` half at release | `tools/cran-comments-gate.R` header |
| A red gate on an untouched tree | `scripts/check-toolchain.R` |
| Generated-docs drift (`man/`, `NAMESPACE` against roxygen), and why it runs on an export of the pushed commit | `scripts/check-docs-drift.R` header; the gate makes the export |
| The portable URL cases: the format, the independent verifier, the R adapter, and the generated pages | `spec/README.md`, `tools/spec-gate.R` and `tests/testthat/helper-spec-adapter.R` headers |
| Lint deviations | [The linter set](#the-linter-set), below (`.lintr` cannot carry a header) |

Facts that no header records:

- In the gate, `tools/verify.R --gates` runs on an export without git
  history, so it runs every self-test (46 steps). By hand in a clone, the
  count depends on the diff, because `[gate-self-tests]` runs only the
  self-tests whose manifest paths filter (or own script) the diff touched. A
  lower count is not evidence that a gate was bypassed.
- Run `tools/dependency-resolvability-gate.R --all` and
  `tools/cran-comments-gate.R --online` before every release, and the
  resolvability gate again after changing any floor, `Remotes:` entry, or
  `dep::symbol` call site.
- Records under `design/` that cite `.github/workflows/` are history. The
  determinism cell matrix now lives in `tools/determinism/gha/`.
- rOpenSci pre-submission inquiry software-review #781 (opened 2026-06-26) is
  open. It is a scope-and-fit question, not an active review.

## The linter set

`.lintr` is intentionally aligned with the linter set `goodpractice::gp()` runs
(`goodpractice:::linters_to_lint()`), so a local `lintr::lint_package()`
surfaces the same findings as the goodpractice report used in review and CI.
Regenerate the list after a goodpractice upgrade, comparing against
`names(goodpractice:::linters_to_lint())`.

**Keep `.lintr` free of `#` comments.** It is parsed with `read.dcf()`, which
only learned to skip comment lines in R 4.6. On R 4.5 and older a single comment
makes `lint_package()` abort with `Invalid DCF format`, so this package got no
lint at all there; the rationale lives here instead. Keep it ASCII too: a
non-ASCII byte in `.lintr` comes back `bytes`-encoded on older R and makes any
config error surface as a confusing `sprintf()` failure instead of the real
message.

Documented deviations from the goodpractice set (test-idiom and public-API
reasons):

- `object_name_linter` / `object_usage_linter`: not part of the goodpractice set
  and deliberately NOT added. `canonical_join()`'s `data_A`/`col_A`/`suffix_A`/
  `name_A` (and `_B`) parameters are published API whose mixed-case suffixes
  would trip `object_name_linter`, as would the `._`-prefixed internal helpers
  and the testthat DSL; `object_usage_linter` misreads the `expect_*` DSL.
- `expect_identical_linter`: off. The suite relies on `expect_equal()`'s numeric
  tolerance (`expect_equal(nrow(x), 2)` compares integer vs double) and its
  string-encoding normalization for IDN output, both of which `identical()`
  rejects. A wholesale swap would mean retyping every literal for no behavioral
  gain.
- `implicit_assignment_linter`: off. Tests use the standard
  `expect_warning(res <- f(), "msg")` idiom to capture both the warning and the
  return value (`expect_warning()` returns the condition, not the value).
- `library_require_linter`: off. `tests/testthat.R` and the vignette setup chunk
  legitimately call `library()`.
- `undesirable_operator_linter`: configured to keep flagging `<<-`/`->>` but
  allow `:::`, which tests use to reach internal (unexported) functions.

`strings_as_factors_linter` is off, as in goodpractice, which dropped it in
1.2.0 (ropensci-review-tools/goodpractice#321). It only guarded the pre-R-4.0
`data.frame()` default, and this package Depends on R >= 4.0.0. The existing
`stringsAsFactors = FALSE` arguments stay: harmless here, and load-bearing on
`expand.grid()`.
