# rurl design docs

Durable, tracked design documentation for `rurl`. Unlike the working-tree
`_scratch/` directory (gitignored — never on a fresh clone or in CI), everything
here is committed. The whole `design/` tree is excluded from the package build
via `.Rbuildignore`, so it never affects `R CMD check` or the pkgdown site.

## Layout

- [`adr/`](adr/) — Architecture Decision Records: one file per load-bearing
  decision, capturing the *why* and a status (accepted / superseded). Start
  from [`adr/0000-adr-template.md`](adr/0000-adr-template.md).
- [`prd/`](prd/) — accepted Product Requirement Documents that an epic or
  shipped feature depends on, graduated out of `_scratch/` so they survive.
- [`posture-card.md`](posture-card.md) — **read first** before any parse or
  conformance change: the argument recipe per posture, the traps, and the
  definition of done.
- [`work/`](work/) — records for the v3 program. Since
  [ADR 0014](adr/0014-retire-the-v3-control-plane.md) a record is accepted
  when it is merged to `main`; new records copy
  [`work/url-v3/0000-record-template.md`](work/url-v3/0000-record-template.md).
  Only `contracts/`, `verification/`, `registers/`, `schema/` and
  `protocol-review-reconciliation.md` are read by gates. **`decisions/`,
  `evidence/` and `worklog/` are archival** (banner in each file): read them
  for history, never update them, and never cite them as the current
  authority for a behavior — the ADR or the shipped test is.
  [`work/url-v3/registers/rulings.md`](work/url-v3/registers/rulings.md) is
  the one home for rulings, with the rule for which an agent may take.
- [`goodpractice-triage.md`](goodpractice-triage.md) — standing triage for
  `goodpractice::gp()` findings that are intentionally retained or queued as
  scoped cleanup debt.
- [`backup-mirror.md`](backup-mirror.md) — the `refs/archive/` anchors; the
  local mirror it once described is retired.
- [`measurement-traps.md`](measurement-traps.md) — cross-cutting method note on
  how a green test, gate or harness returns a plausible wrong number. Read
  before building or extending any instrument.
- [`parser-benchmark-baseline.md`](parser-benchmark-baseline.md) — a dated
  snapshot: what parsing and serializing cost, the noise floor, and the
  optimization candidates that evidence supports.
- [`oracle-pinning.md`](oracle-pinning.md) — the standing method behind the
  oracle record's pins: verification precedes the pin string, anchors beat
  section numbers, network checks stay out of the gate list.
- [`oracle-fixtures.md`](oracle-fixtures.md) — how to read and edit
  `tests/testthat/fixtures/external-url-vectors.csv`: which columns are
  posture-scoped claims, and which are characterization.
- [`release-chain.md`](release-chain.md) — the eight-package CRAN submission
  order and the sibling-pinning rule that protects it.
- [`release-deltas.md`](release-deltas.md) — rurl's deltas to the fleet CRAN
  release checklist.
- [`workflow.md`](workflow.md) — the contribution workflow and the protected
  areas.
- [`validation.md`](validation.md) — the validation policy: the local gate,
  when to run it, and what the whitespace fixers must skip.
- [`ci.md`](ci.md) — the verification tiers (the local gate, T2, T3), the
  project settings CI depends on, and the gaps the fleet-ci migration
  accepted.
- [`standards-literal-audit-2026-10-28.md`](standards-literal-audit-2026-10-28.md)
  — a dated snapshot: the ADR 0020 audit of ADRs, rulings, tests and dials
  against the standards' text (RURL-ongkcidw), one ticket per finding.
- [`stringi-inventory.md`](stringi-inventory.md) — a snapshot of every
  `stringi::` reference in `R/` at `80d4f0e`, with its operation family, where
  ICU and byte-mode PCRE differ for it, and the slice that migrates it
  ([ADR 0019](adr/0019-string-operations-run-in-base-r.md)). The live list is
  `tools/stringi-call-allowlist.csv`.

**Design docs cannot live in `docs/`.** That directory is pkgdown's **output**
(`build_site_github_pages`, `clean = TRUE`), so anything written there is
deleted on the next site build. Source design documents therefore live
top-level and under `design/`, both `.Rbuildignore`d.

The portable URL cases that [`prd/portable-url-spec.md`](prd/portable-url-spec.md)
describes are in [`../spec/`](../spec/README.md), not here: they are data that
another implementation can run.

See also [`../ARCHITECTURE.md`](../ARCHITECTURE.md) for the structural overview
(load order, file map, data flow, seams, caches).

## PRD graduation policy (ADR 0008)

PRDs are drafted and iterated in gitignored `_scratch/`. Once a PRD is
**accepted and an epic/feature depends on it**, it graduates into `prd/` with a
short provenance header so the durable spec travels with the code. Research
notes, brainstorms, and handoffs stay ephemeral in `_scratch/`; active process
controls that must survive a handoff live in `work/`; the ADRs are the durable
distillate of *why*, and the graduated PRD is the durable *what*.

## Writing an ADR

1. Copy `adr/0000-adr-template.md` to `adr/NNNN-short-slug.md` (next number).
2. Fill in Context / Decision / Consequences; set Status to `Accepted`.
3. When a later ADR overturns it, set this one's Status to
   `Superseded by ADR-NNNN` rather than deleting it — the history is the point.
4. Link the ADR from `ARCHITECTURE.md` where the structure it governs is
   described.

## Other references

- [`GLOSSARY.md`](../GLOSSARY.md) — terms for parsed outputs, options, routes,
  refusals, components, and row facts.
- [`verification.md`](verification.md) — index of gates, lint deviations, and
  red-gate checks.
- [`agent-workflow.md`](agent-workflow.md) — hook setup, reading a gate run,
  sibling-package tests, and known false alarms.
