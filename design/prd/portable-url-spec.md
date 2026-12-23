# Executable URL behavior and a faster R parser

Graduated from the portable URL specification and delivery drafts in `_scratch/` on 2026-12-14 under ADR 0008. The maintainer approved staged planning and, on 2026-12-22, released both first deliverables. Except where a candidate says otherwise, the candidates below remain unapproved.

| Outcome | Epic | First deliverable |
|---|---|---|
| Portable reference | RURL-uiuvdtzw | RURL-hsqzmkiv · Presence pilot |
| Measured R parser improvements | RURL-nrbiralp | RURL-xbmloonm · Benchmark baseline |

Only these four issues were filed at graduation. GitLab Issues own current status (search the `RURL-*` id; Fiberplane until 2026-12-20). The two initial deliverables can proceed independently. The benchmark results are in [the parser benchmark baseline](../parser-benchmark-baseline.md).

## What survives a rewrite

A developer with only the specification should be able to explain a URL, implement a compatible operation and find the smallest example of a disagreement. An R maintainer should be able to replace a parsing algorithm without rewriting the expectations or hand-editing examples in a guide. rurl stays in R. The design borrows three ideas from the ipfacts proposal — an independent contract, two sizes of examples and a strict adapter. No shared backend, port, second repository or generic framework is needed.

Ship two independently useful outcomes in order of need. A portable suite and generated reference can succeed even if parser internals never change. The R refactor uses it for evidence, with additional R-specific guarantees. Keep the two contracts separately versionable.

## What owns the answer

1. The governing standard wins, including over an existing ADR, test or ruling. Cite the applicable clause and date or revision for moving sources. Distinguish normative derivation, external observations, product policy and characterization. Divergence from a peer triggers investigation. A peer majority cannot decide an answer.
2. The portable suite encodes our reviewable interpretation. Rule families own stable IDs, short obligations, scope, exclusions, clause links and small teaching examples. Bulk vectors retain upstream IDs, licenses, provenance and links to the rules they exercise. An imported row need not repeat an essay.
3. Keep observations and generated comparisons disposable. Never refresh expected values from rurl. Retain the independent verifier direction of tools/oracle/README.md. Track upstream pins where they establish evidence. Derive inventories from the actual source set, without reintroducing ADR 0014's seals or approval machinery.
4. R tests own factors, names, NA, bytes-marked strings, encoding, conditions, result shape, vector order, cache transparency, allocations and internal seams. Product rules for cleaning, keys and joins have their own scope. Neither clean_url nor parse_status determines conformance.
5. Generate behavior tables, cross-standard comparisons, case links and coverage from the suite. Keep tutorials, API usage, ADR rationale and non-obvious algorithm constraints authored. Retire duplicated prose or assertions only after demonstrating equivalent coverage, including the ability to detect a wrong answer.

## A first page that also runs

Start with query and fragment presence. Use a hierarchical special URL and a general-route URL. Include absent, empty, nonempty, both delimiters and delimiters as data. For example, WHATWG URL record query and fragment, and URL serializer, https://url.spec.whatwg.org/#concept-url-serializer.

| Input | Query | Fragment | Serialized |
|---|---|---|---|
| foo:///x | null | null | foo:///x |
| foo:///x? | "" | null | foo:///x? |
| foo:///x# | null | "" | foo:///x# |
| foo:///x?# | "" | "" | foo:///x?# |
| foo:///x?q#f | "q" | "f" | foo:///x?q#f |

Illustrative case, subject to schema design (the shipped format is in [`spec/README.md`](../../spec/README.md))

    {"id":"query.presence.empty","rule":"query.presence","profile":"whatwg.parse","input":{"url":"foo:///x?"},"expect":{"success":true,"query":"","fragment":null},"why":"The question mark starts a zero-length query."}

An omitted expectation asserts nothing. An explicit null requires an observed field whose value is null. A missing observed field fails. Empty string is a third case. Parse failure is a distinct outcome. A recoverable WHATWG validation error can accompany success. Compare exact values without tidy-up by the adapter. Test serialization independently and reparse, since a correct string can hide a wrong intermediate state. Never fill missing state from the expected column or infer a parser field by reparsing the input in the adapter.

The current public safe_parse_urls columns collapse some distinctions to NA. Document that projection separately and respect ADR 0006. See tests/testthat/test-g4-state-presence.R and RURL-unciiosw for the separate accessor issue. Demonstrate a red test by collapsing empty to absent, even when the serialized spelling still looks correct.

For the pilot, read the general parser's `query_kind` and `fragment_kind` directly. On the special route, capture presence from the parser's own `query` and `fragment` slices before `norm_opt()` in R/parse-web.R collapses empty and absent to NULL. Expose those observations privately for successful parses only. The serializer's source lexer cannot establish what the parser retained. B3 owns carrying these facts through Stage A and the cache.

## Portable boundary

Keep spec/ consumable without loading the package. Use JSON schemas for requests, responses and cases, JSONL for streaming vectors and ordinary structured data for rules. One discoverable file per family avoids a common append point. Choose how R tests access the same authoritative bytes in a built package and check a clean source archive. Avoid runtime dependencies on development tools.

- Profiles identify operation and interpretation. Start with WHATWG parse and serialize, RFC 3986 syntax and source serialization. Distinguish references, resolution with an explicit base, and named normalization steps. Keep scheme-specific RFCs, IDNA processing, PSL annotation and rurl policy within their own scopes. A generic RFC parser does not imply IRI support. Read design/posture-card.md for exact R recipes. Never rely on convenience defaults.
- Request carries ID, profile, input, optional base and any explicitly specified parameters. Define Unicode and escaped controls precisely. Raw bytes need an explicit representation and capability. Never silently substitute for an unrepresentable R input.
- Response carries ID and observed outcome only. Define a minimal semantic vocabulary for scheme, authority, credentials, host type and value, port, path kind and value, query, fragment, source distinctions and validation events as needed. Limit mandatory fields to the operation. Diagnostic codes require a defined source and scope.
- Independent runner sends requests only, verifies selected IDs in order, rejects malformed, duplicate, missing, reordered, extra and silently skipped responses, and fails an empty selection. Report unsupported and unrepresentable cases separately, never as passes. Present minimal failures first with clause, ID, field, expected, actual and a focused rerun. Test the verifier using deliberately bad adapters independent of rurl.
- Version wire compatibility separately from evidence revisions. Record supported profiles, upstream revisions and changes to expectations. Demonstrate a standalone run from a clean copy with a canned adapter and then the R adapter. A suite pass is evidence bounded by selected cases and revisions.

## Teaching and discovery

Provide rule, case, profile and input lookup in human and JSON forms. Extend tools/posture-probe.R where practical. Show exact profile, clause, contrasting example, linked tests, implementation location from an R-only map, and focused verification. Use generated cross-profile tables for encoded dots, reserved slashes, unusual IPv4, credentials and empty ports. Distinguish source, normalized and browser serialization in headings.

Port the normative portion of url-standard-conformance.csv, external-url-vectors.csv, rfc3986-abnf-fixtures.csv and wpt-url-base-relative.json by family. Keep characterization and paper claims separate. Account for every old ID, exclusion and previously asserted field. Preserve tools/oracle independent derivations. Use parse-corpus.csv for inputs, never to invent answers. Compare old and new failure sets before retiring a check.

Exercise fixed points where representable, component isolation under valid transformations, resolution examples, octet boundaries, paired counterexamples and deterministic generated witnesses. State preconditions and preserve minimized failures. Use a few named relationships with witnesses before considering any property language. Prove instruments red per design/measurement-traps.md. Report rules without witnesses, unexecuted cases and disagreements separately from counts of passing rows.

## R architecture enabled by this evidence

Input preparation → unique prepared inputs and gather index → standards-specific interpretation → typed columnar record → independent consumers. Keep original input per row. Separate standards, acceptance, presentation and cleaning options. Cache only facts whose determining inputs are represented in the key. Retain syntax, policy and annotation separation in R/verdicts.R.

Carry parser-known facts through Stage A and cache hits. Preserve source spelling where required, delimiter presence, authority, path and host kinds, and intervention facts. Avoid a list allocation per URL. R/serialize.R re-ran general parsing to recover kinds until issue #33. Remove reconstruction only when direct state is proved equivalent or a standards correction is explained. Preserve R/domain.R delegation and the frozen ADR seams. Compute optional domain and display enrichment for the consumers that require it, retaining multi-profile reuse.

Move standard-specific sequencing into separately readable paths. Share demonstrably identical scanning and encoding primitives. Retire obsolete curl-shaped interfaces and duplicate scalar logic only after checking callers and moving unique tests. Maintain DESCRIPTION Collate and ARCHITECTURE.md together. Favor named responsibilities over arbitrary file sizes. No new public object, parser flags, native backend or speculative fast path in the first delivery.

## Performance evidence

Exploratory local dev-tree timings on 2,000 simple HTTPS inputs, three samples, medians in ms. Cold/warm parse for 2,000 unique was 483/31 and for 50 unique 15/3. Serialization was 416/411 and 581/437 respectively. A separate duplicate-heavy comparison gave 611 versus 17 with unique plus match, identical output on that sample. Noisy, synthetic, no general speed guarantee. Deduplicate after safe preparation. Do not copy the prototype directly.

Expand inst/bench/parse-bench.R across scalar, small and large batches, distinct URLs sharing hosts, duplicates, Unicode, invalid and long inputs, mixed routes, multi-accessor and corpus workloads. Record dataset, R build, locale, machine, cache state, warmup, distributions, allocations, GC and scaling. Compare paired runs and output equality. Investigate 10× duplicate serialization, 2× cold unique parsing, 3–5× repeated access and 30–50% allocation savings as hypotheses only. Publish regressions and reject ineffective complexity. Avoid noisy wall-clock merge thresholds.


## When to expand the backlog

The pilot should expose mistakes in the schema, review process and file boundaries while they are cheap to change. A scout can find a renamed function and still miss an entire backlog organized around a mistaken abstraction. Keep later outcomes here until those assumptions have evidence.

Before closing the pilot, record the results below, revise the candidate boundaries and recommend proceeding, revising or stopping. File only approved follow-ons. If a decision remains open, record the hold in the owning issue. Keep parent scope aligned with agreed children. No automatic dispatch.

- Run independent cases through the R adapter to a reproducible reference page in the project gate. Validate the interchange with a separate non-R tool. This checks readability without building another parser.
- Try a small contrasting family such as encoded dots. Record any breaking schema changes and repeat the trial after resolving them. Leave the R record layout to its own implementation decision.
- Record who checks expected answers, the time required and the evidence they need. Check whether an agent can deliver one family from a ticket with review alone. Document any intervention before scaling up.
- Confirm that adding families does not require competing edits to shared schemas or registries. Assign a single owner to any necessary shared change before consumers start.
- Separately, review benchmark repeatability and variance before scheduling optimization. For each parser change, identify and verify the affected rule families before dispatch. A narrow optimization need not wait for unrelated coverage.

## Presence pilot: results and recommendation

Recorded 2026-12-22 for issue #18. The pilot is in [`spec/`](../../spec/README.md): 21 presence cases and 7 encoded-dot cases when recorded, 23 and 8 since the maintainer's review, their schemas, a Python verifier and one generated page per family. The R adapter is `tests/testthat/helper-spec-adapter.R` and the gate is `tools/spec-gate.R`.

**Recommendation: revise, then expand one family at a time.** This was an agent's recommendation. The maintainer accepted it on 2026-12-23, reviewed the expectations the same day, and approved one further family: encoded slashes, the rest of A2 (issue #36). After reviewing that family too, on the same day, the maintainer chose to stop there. The other candidates for this suite, A3 to A7, stay on hold: none is approved, filed or started. The B candidates are tracked in their own issues.

### Against the criteria above

| Criterion | State | Evidence |
|---|---|---|
| Cases run through R to a reproducible page in the project gate | Met | `tools/spec-gate.R` is a manifest gate. A clean export of the commit gives the same pages. |
| A separate non-R tool validates the interchange | Met | `spec/runner/verify.py`, standard library only, also a host gate in `.fleet-ci.yml` |
| A small contrasting family, with schema changes recorded | Met | Encoded dots, below |
| Who checks the expected answers, the time and the evidence needed | Met | The maintainer, on 2026-12-23, in about 30 minutes; see the review below |
| An agent can deliver one family from a ticket with review alone | Met, with a caveat | One agent built the format and the first two families, from a brief far longer than a ticket. A fresh agent then built encoded slashes from an ordinary ticket. The review found no wrong answer, but it added two cases that the ticket's scope had ruled out. See the third family below |
| Adding a family needs no competing edit to a shared file | Partly met | True of a family that uses existing fields, as the third one did; see the shared files below |
| Benchmark repeatability | Outside this pilot | [Parser benchmark baseline](../parser-benchmark-baseline.md) |

### What was found

- All 28 cases (31 since the review) agree with rurl except one that R cannot hold: U+0000 in the input. It is reported as a gap and never as a pass. The expectations were written from the clauses before rurl ran on them, and none was changed afterwards, by the maintainer's review included.
- A parser that collapses empty to absent fails both verifiers while every serialized string is still right. This was run on a copy of `R/parse-web.R` with the observation moved past the collapse, and is kept as a test with mocked parsers.
- The special route reports presence through a private argument of `.parse_web_url_one()`. No package code passed it when the pilot was recorded. Since issue #32 Stage A passes it and caches both facts for every route, in the field `parse_state`.
- The built package holds the case data as ordinary files, byte for byte, through the link `tests/testthat/spec`. `spec/` itself, the runner and the pages are not shipped. `R CMD check --as-cran` raised no note about them.

### What the second family changed

Encoded dots needed a `path` field on two profiles and the new profile `rfc3986.normalized`, all in `spec/profiles.json`. The three JSON Schemas and the wire version did not change. The adapter from before the change still passed every presence check and failed only the new cases, so the addition is compatible. The trial did force two changes to the renderer. A single reference page made each family rewrite a shared file, so there is now one page per family. Rows had also begun to list the other family's fields as "not asserted".

### The third family, from a ticket

Encoded slashes (issue #36), built 2026-12-23 by an agent that had no part in the pilot. It was delivered with 8 cases under 3 rules, and holds 10 since the maintainer's review.

- No shared file changed: not `spec/profiles.json`, the schemas, the adapter or a runner. The family is its own directory, plus this record.
- The expected values were committed before rurl ran on them, the two from the review included. rurl agrees with all 10, so there was no disagreement to file.
- A parser that decodes `%2F` in a path fails all of the first 8. One that decodes only in opaque paths, only under a non-special scheme in the WHATWG profile, or only one hex case still fails at least one. The same fault put into each of rurl's two path routes fails 6 cases and 2 cases, which together are all 8. No case in the other two families would have caught it.
- The agent reported one gap that the ticket kept it from closing: a parser that splits at `%2F` and writes the triplet back passed all 8, because the path is observed as one string. A literal `..` after the encoded slash shows the split, but the ticket had ruled out literal dot segments. The review added `/x/a%2Fb/../c` under the WHATWG parser and under RFC 3986 normalization. An adapter with that fault passes the first 8 cases and fails both new ones.
- What it still cannot catch: a wrong split under `rfc3986.syntax`, which removes no dot segment. A list of segments is a non-string value, which A3 must settle first. A wrong split that happens only under a non-special scheme, or only at the lowercase `%2f`, passes too, because both new cases use https and `%2F`. The page lists both under "Not covered".
- Interventions by a person during the build: none. The agent was started with a brief of working limits (what to run, where to commit), which added nothing about the cases.
- The maintainer's review took about 11 minutes, from 13:23 to 13:34 on 2026-12-23, the agent's checking and writing between rounds included. It was run by the same method as the first one, in three rounds instead of six. All 8 expectations were accepted unchanged. It added the two cases above and corrected one explanation, which said that only a literal slash ends a segment, though a backslash does too under a special scheme.
- What it shows: none of the agent's answers needed correcting. The two missing cases trace to the ticket, whose exclusions ruled out a case that its own rule needed. A later ticket should leave room for such a case.

### Shared files

A family owns its directory under `spec/families/`. Two files are shared: `spec/profiles.json`, and the adapter's recipe table when a family needs a new field or profile. One owner should land those before any family that needs them starts.

### Review and cost

- Owner of the expected data: the maintainer, as reviewer. The derivation was an agent's. `reviewed_by` in each `family.json` is null until a person signs it; all three families are signed.
- What a reviewer needs: the family's page, and the cited clauses at the revisions in `spec/suite.json`. There were 28 expectations and 4 reparse expectations, under 8 rules.
- Interventions by a person during the build: none. The agent reworked the page layout and the renderer, as above.
- One review round of the finished branch, before any merge, found one major, seven minor and two smaller faults. The major one: the R verifier passed an observed `[]` or `{}` against any expectation. Others: the R verifier was laxer than the Python one it claimed to match, most checks had no test that failed without them, and one encoded-dot rule covered single-dot segments without citing their clause or testing one. No expected value was wrong. The fixes added one case and `spec/faults.json`. A second round, over those fixes only, found three more minor gaps between the verifiers' claims and what they refused. A format written by one agent needed a second reader.
- The maintainer's review took about 30 minutes, from 11:43 to 12:12 on 2026-12-23, the agent's checking and writing between rounds included. An agent checked each case against the pinned clause text first, then presented the rules in six rounds in plain language. All 28 expectations and 4 reparse expectations were accepted unchanged.
- That review found gaps around the answers. No `rfc3986.syntax` case expected an absent query, and no `rfc3986.source` case a recomposition without delimiters, so an implementation that invented an empty query would have passed both. Those two cases were added, with a third on normalization inside a segment, and the maintainer accepted all three and the added reparse expectation. Two encoded-dot rules stated WHATWG behavior as if it were general. Some clauses were not cited, and `success` could be read as "a usable URL", as with `https://?#`.

### Assumptions that remain

- Observed values are strings or null. Ports, host kinds and structured paths may need more, which would change the schemas.
- A request has no base URL. An adapter that ignored one would give a wrong answer silently, so A4 needs a new wire version.
- Input that is not Unicode text has no form yet.
- The adapter reads presence from Stage A's `parse_state` (since issue #32; the pilot's adapter repeated the routing), and stops if it and the public column disagree. `file:` URLs under WHATWG are now observable, but no case covers them yet.
- The R and Python verifiers state the same protocol rules twice. Both run every entry of `spec/faults.json` and must give its listed result, so their agreement is tested for those entries and no further. The header of the R verifier lists the differences known beyond them.
- `tests/testthat/spec` is a symbolic link, so a Windows checkout needs symbolic links turned on in git. The built package does not.

### Before anything expands

1. Done 2026-12-23: the maintainer reviewed the 28 expectations. They stand, and three cases were added.
2. Done 2026-12-23: one further family, encoded slashes, by a fresh agent from an ordinary ticket (issue #36), and the maintainer's review of it. It needed no edit to a shared file. The maintainer decided to add no other family for now.
3. The candidates' boundaries change as follows. A2 is complete: both halves are built and reviewed. A3 must first settle non-string values, with one owner. A4 starts with the wire change. A6 loses the generated tables and contrasts, and A7 loses the clean export and the gate wiring; both now exist in small form.

## Eleven candidate outcomes

These are design options and provisional prerequisites, not active instructions or filed tickets. A1 refers to the presence pilot and B1 to the benchmark baseline. Recheck paths and assumptions on main before turning a candidate into an issue. The local keys below express relationships only.

### A2 · Encoded dots and reserved slashes have contrasting examples

Status: done, both halves built and reviewed. The encoded-slash half was built under issue #36, whose narrower scope replaces the one below.

Why — distinguish traversal from data and separate parsing from normalization. Own path family rules, examples, witnesses and local tests only. No path-column fix. Verify literal and encoded dots, mixed case, reserved slash and opaque exclusions across applicable profiles. Show a wrong decode order fails. Depends on A1. Coordinate RURL-gapugljr.

### A3 · Authority and host examples explain divergent readings

Why — expose disagreements hidden by presentation. Own authority and host family data and local tests. Cover empty versus absent authority, credentials, empty ports, numeric hosts and a domain example with independent references. Verify wrong host kind and lost delimiter fail. No dependency upgrades, PSL policy or fixes to existing IPvFuture or IDNA tickets. Depends on A1.

### A4 · Base resolution has independent, runnable evidence

Why — distinguish a reference from an absolute URL. Own resolution examples, base-bearing inputs and profile-specific adapter module. Preserve RFC §5.4 normal and abnormal cases and selected pinned WPT base examples. Verify a missing base, query inheritance, fragment handling and a wrong merge. No changes to R/resolve.R. Depends on A1. Reserve the WPT base fixture for this issue.

### A5 · Existing oracle evidence can be audited without package observations

Why — broad vectors currently mix answers and observations. Own tools/oracle/ and corpus import mapping for external-url-vectors, url-standard-conformance and RFC ABNF fixtures. Leave upstream inputs and old gates intact during comparison. Exclude A4's fixture. Preserve IDs, licenses, provenance, runnable scope, distinctions between peer claims and normative expectations. Reconcile all source rows and fields, compare failure sets and prove a dropped row and altered expectation fail. Depends on A1.

### A6 · A contributor can find a rule and reproduce a failure

Why — replace repeated documentation searches. Own tools/posture-probe.R extensions, renderer, focused verification interface and R-only location map. Produce clause-linked tables, exact R recipe, expected versus observed, case lookup and human/JSON reports. Keep observed output out of source documentation. Verify deterministic rendering, a deliberately wrong answer and unknown selectors. Depends on A1. Work against the pilot without editing sibling data.

### A7 · A clean export verifies the declared scope and builds the reference

Why — make portability and coverage testable beyond the original checkout. Own export/version metadata, integration gates, package build wiring and documentation entry points. Verify a clean export with a canned adapter, then the real R adapter. Reject empty, partial and malformed runs. Report unsupported inputs, missing witnesses, exclusions and upstream revisions. Confirm generated pages cover all selected families and identify independent R-only checks before retiring duplicates. Depends on A2–A6. No publication or external release.

### B2 · Serialize distinct prepared inputs once per batch

Why — duplicate-heavy serialization repeats work. Own R/serialize.R batch boundary and dedicated tests. Preserve coercion, encoding preparation, missing rows, order and both RFC forms. Verify mixed invalid rows, names, factors, duplicate and all-unique workloads, single-row equivalence and exact outputs. Demonstrate reduced repeated work and report overhead. Depends on A1 and B1.

### B3 · Preserve semantic state through Stage A and cache hits

Why — consumers cannot recover every fact from public columns. Own R/parse.R, R/parse-state.R, relevant R/parse-phases.R producers and cache schema. Preserve original per-row inputs and null-row flags. No serializer rewrite. Verify direct, cold, warm, reordered and duplicated results across both routes, distinguish absent and empty, measure memory cost. Depends on A1 and B1. Coordinate B2 on the input contract.

### B4 · Serialization consumes recorded state directly

Why — R/serialize.R re-runs general parsing and reconstructs authority. Own record consumption, formatting and key compatibility tests. Eliminate redundant classification while preserving necessary source spelling. Verify no second general parse, source and normalized forms, backslash and scheme-relative cases, plus key parity and benchmarks. Depends on B2, B3, A2 and A3.

Status — delivered by issue #33, without A2 and A3: its own tests cover the encoded-dot, reserved-slash, authority and host families it touches. The serializer record reads Stage A's cached rows, so a warm call runs neither Stage A nor the general parser. The key's path kinds and `//` stay the record's own readings outside the general route, because the recorded values differ there and would change keys.

### B5 · Consumers pay only for required domain enrichment

Why — Stage A derives both domain spellings even for unrelated consumers. Own enrichment placement, option dependencies, accessors and cache behavior. Keep pslr delegation, diagnostics, acceptance and full results intact. Verify skipped calls, cache isolation, IDNA and shared-host workloads, multi-profile reuse and memory trade-offs. Depends on B4. Coordinate RURL-hypxlsyn.

### B6 · Standard-specific sequencing has one readable owner per decision

Why — policy arguments and legacy scalar paths obscure the active grammar. Own routing and option resolution in R/parse*.R, with Collate and architecture map. Preserve shared primitives. Trace callers before retiring duplicate code. Do not mix in default changes. Verify both profiles, explicit option conflicts, resolution, source preservation, original regression tests, portable suite and B1 comparisons. Depends on B5 and A7. Re-scope at scouting if this requires a broad rewrite. Inspect RURL-pymkwqqu and RURL-ghdkisxb first.


## Parallel delivery constraints

For an approved Claude burndown-v2 run, scope to explicitly released leaf IDs. Use the installed skill's current scouting, routing, review and stop rules. Include paths, consumed interfaces, exclusions, minimal failing witnesses, positive controls and focused checks in each ticket. Keep live scheduling in Fiberplane.

After the pilot lands, A2 through A6 could own distinct families or tools. B2 and B3 can overlap only if scouts confirm no common edits or evolving input contract. A7 may overlap with B4 or B5 if evidence and gate paths are stable. Reassess B6 last. Verify ownership against actual files and symbols before each wave.

Expected data, generated artifacts and broad changes may need human review. Keep unrelated work available across review stops. A producer awaiting review cannot supply a landed interface. Preserve the project's local gate and standards reading list. Prove a wrong answer fails before retiring any redundant assertion.

Before filing more issues, re-read open standards-audit issues RURL-cmguuxyh, RURL-ldazocru, RURL-xknfcxwq, RURL-gapugljr and RURL-hypxlsyn. They own changing defaults and public behavior. Recheck RURL-tjfcuoic, RURL-jptcjafm, RURL-unciiosw and gated dependency issues. Use explicit profiles to avoid artificial blockers. Encode a real dependency only where a missing result blocks acceptance. Do not alter unrelated backlog structure.

Leave future fast paths, a public reusable S3 object, additional schemes, shared tooling across projects and external publication outside both completion criteria. Revisit only with evidence and separate authorization.
