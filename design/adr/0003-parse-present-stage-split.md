# ADR 0003: Split parsing into a cacheable Stage A and a presentation Stage B

- **Status:** Accepted, amended for host cleaning (#5) and the clean URL (#39)
- **Date:** 2026 (rurl performance refactor)
- **Tracking:** RURL-dkwrebdt, epic RURL-gvlqokul

## Context

`safe_parse_url()` had grown to interleave the expensive, option-independent
work (curl parse, IP detection, `pslr` domain/TLD derivation) with cheap,
option-dependent presentation work (case folding, host encoding, path/query
rendering, port/clean_url assembly). Memoizing the whole thing keyed on *every*
option meant each new editorial knob (`port_handling`, `query_handling`, …)
multiplied the cache key space, and the hot path re-did the expensive parse for
callers that differed only in presentation.

## Decision

Split the pipeline in two:

- **Stage A** (`._parse_stage_a_vec`): option-independent, cacheable, keyed by
  `.parse_cache_keys()` — the URL plus only the options that change *what is
  parsed* (notably `url_standard`, which is Stage-A-affecting; see ADR 0007).
- **Stage B** (`._parse_stage_b_vec`): presentation, recomputed on every call,
  never cached — case policy, host encoding, www/subdomain policy, path
  normalization/encoding, query filtering, port rendering, `clean_url`
  assembly.

## Consequences

- Adding a presentation-only knob is cheap and cannot bloat the cache: it lives
  in Stage B (as `port_handling` and `query_handling` do).
- Adding a knob that changes *what is parsed* must enter `.parse_cache_keys()`
  or the cache will return stale results across differing values. Decide Stage A
  vs Stage B per feature — do not copy a prior "no cache-key change" conclusion
  blindly.
- The libcurl-drift snapshot lives behind `.blank_to_na` so a curl version bump
  that changes empty-vs-NULL component behavior is normalized at the seam.

## Amendment for host cleaning (#5, owner decision 2026-11-19)

Stage A derives the registered domain and suffix from the parsed host.
Stage B applies `www_handling` and then `subdomain_levels_to_keep` only to
`clean_url` (ADR 0017 D2 row 4). Neither belongs in the cache key. This
supersedes any reading that lets either option rewrite a component or
change the parse verdict (WHATWG URL host parser, RFC 3986 §3.2.2).

Following RUL-033, a component accessor errors if the combined cleaning
would change its result for any row. Compare the returned component,
including the effect of `include_www` for `get_subdomain()`. Stripping
`www.` changes the host of `www.example.com` but leaves its registered
domain intact. On `www.com` it changes both.

## Amendment for the clean URL (#39, maintainer decision 2026-12-23)

Stage B built the parsed columns and `clean_url` in one pass that shared
working values, so an option meant for `clean_url` could change a column. It
now builds two siblings from Stage A's columns and the row facts: the parsed
columns (`R/parse.R`) and the clean URL (`R/clean-url.R`). `GLOSSARY.md` defines
the terms.

- Neither sibling reads a value the other rendered. Both start from one host
  and one path rendered without any cleaning option, because each needs them
  and resolving dot segments is the costly part of a warm call.
- The clean URL is built only for a caller that returns it: `safe_parse_url()`,
  `safe_parse_urls()` and `get_clean_url()`, and what is built on them. Every
  other accessor, the verdicts and the `url_*_join()` family leave it out.
- The RUL-033 check needs only the host-cleaning step, so that is all it calls.
- Nothing about the cache changes. Both siblings are Stage B, and neither is
  cached.
