# rurl architecture

This is the durable, tracked description of how `rurl` is put together: the
load order, the file/responsibility map, the parse data flow, the delegation
seams, and the caches. It is the reference `AGENTS.md` and new contributors
point at, so it survives on a fresh clone and in CI (unlike the working-tree
`_scratch/` notes).

For *why* a load-bearing decision was made — as opposed to *what* the structure
is — see the Architecture Decision Records under [`design/adr/`](design/adr/).
Accepted product specs live under [`design/prd/`](design/prd/). This file is
excluded from the package build (`.Rbuildignore`), so it never affects
`R CMD check` or the pkgdown site.

## Overview

`rurl` parses, normalizes, cleans, and joins URLs with vectorized,
pipe-friendly functions. Domain/TLD extraction is delegated to the `pslr`
package (Public Suffix List); Punycode/IDNA to `punycoder`. The underlying
syntactic parse is **in-tree** (`R/parse-web.R`) — it used to be `curl`'s, and
that dependency is gone. `rurl` owns the normalization policy, the cleaned
`clean_url`, the comparison key, the reversible host rendering, and the standards-profile
(`url_standard`) behavior on top of those libraries.

## The model

Every function answers from one reading of the URL. The user documentation
(README, `?rurl_options`, the guides) explains rurl by this picture, so keep the
two in step:

```
a string → what to let in → read by one standard → one reading
                                                      │
          ┌───────────────┬──────────────────┬────────┴────────┐
        parts         the whole URL     a tidy label      a comparison key
  get_host() etc.,   serialize_url(),  tidy_url(),        get_url_key(),
  safe_parse_urls()  resolve_url()     get_clean_url()    url_*_join()
```

- **What to let in**: `missing_scheme` and `scheme_acceptance`, and the older
  `scheme_policy` and `scheme_relative_handling` that the parse functions and
  `get_clean_url()` still take. They decide whether a string is read at all.
- **The standard**: `url_standard`, `"whatwg"` by default (ADR 0020). It alone
  decides what the parts are.
- **Cleaning**: the options that change `clean_url` and nothing else, such as
  `www_handling`, `trailing_slash_handling`, `query_handling` and
  `port_handling`. The functions for one part don't take them
  ([ADR 0021](design/adr/0021-one-function-per-question.md)). The exception is
  `profile = "rfc-syntax"`, under which `case_handling` and `path_normalization`
  shape the parts too.
- **Display**: `host_encoding` and `path_encoding`. They choose between
  spellings of the same name or path, in the parts and in `clean_url`.
- **Domain list**: `tld_source` (`source` in `get_clean_url()`) and `engine`. They
  decide `domain`, `tld` and the status.

`profile` is a name for a set of these. `serialize_url()` and `get_url_key()` take
no cleaning or display options. `clean_url` is a label and not an identity: two
different pages can share one. In the code the reading is Stage A and the
cleaning Stage B (see [Data flow](#data-flow-the-parse-pipeline)).

## Load order

The `Collate:` field in `DESCRIPTION` is authoritative. The load order is:

```
rurl-package.R → matching.R → status-constants.R → strings-base.R →
input-boundary.R → cache.R → time-limit.R → utils.R → percent-coding.R → inner-login.R →
parse-state.R → query-denylist.R → domain.R → path-query.R → parse-web.R →
parse-phases.R → route.R → clean-url.R → options.R → parse.R → tidy-url.R →
old-options.R → verdicts.R → profiles.R → diagnostics.R →
accessors.R → email-diagnostics.R → host-policy.R → scheme-policy.R →
resolve.R → serialize.R → format.R → url-readings.R → url-key.R →
url-join.R → zzz.R
```

Most calls go to an earlier file (e.g. `resolve.R` composes `parse.R`'s
`safe_parse_urls()` and `path-query.R`'s `._remove_dot_segments()`, and
`format.R` reads the serializer-input record `serialize.R` builds). The general
text and cache helpers load before every file that calls them. A few parser
functions do call a later file, such as `parse-state.R` calling
`parse-phases.R`'s `.host_ends_in_number_vec()`; R looks a function up when it is
called, so the order binds only what a file runs as it loads. Keep
`Collate:` in sync when adding a file — it is hand-maintained, and
`devtools::load_all()` ignores it, so an omitted file passes the test suite and
fails `R CMD build`. This block is checked against `Collate:`, order included,
by `tools/architecture-map-gate.R` — see [Gates on this
file](#gates-on-this-file).

## File / responsibility map

Every file in `Collate:` has an entry here, and `tools/architecture-map-gate.R`
checks that — see [Gates on this file](#gates-on-this-file) below.

- **R/rurl-package.R** — two help topics and no code: the package page and
  `?rurl_options`, which explains the options of `safe_parse_urls()` and
  `get_clean_url()` by group. It comes first in `Collate:` so the block is in place
  before anything documents against it.
- **R/parse.R** / **R/parse-phases.R** — the parsing engine. `parse.R` holds
  `safe_parse_url()` (scalar) and `safe_parse_urls()` (vector), and the
  Stage-A/Stage-B split
  (`._parse_stage_a_vec` / `._parse_stage_b_vec`) plus the cache-key derivation
  (`.parse_cache_keys()`). `parse-phases.R` holds the decomposed per-phase
  helpers `.classify_input_host_vec()` … `.assemble_parse_result_vec()`, including
  the host model (`.apply_host_standard_model_vec()`), the WHATWG pre-parse
  transforms (`.rewrite_whatwg_backslashes_vec()`,
  `.rewrite_bare_backslashes_vec()`,
  `.strip_whatwg_control_chars_vec()`, `.map_whatwg_domain_separators_vec()`).
  The libcurl **compensation layer** that used to sit
  in that family is **gone** (RURL-ezhzpkhg; ADR 0013 supersedes ADR 0009). Each
  of its five members decided a *parsing* question in front of the parser, and
  each is now a column of `.WEB_READING_RULES` (R/parse-web.R), which holds one
  complete row per standard: `host_charset` (which literal bytes a host may hold),
  `host_pct` (how a host that parsed is spelled back), `last_at_userinfo` (where
  the authority splits), `pqf_bytes` (an unwritable byte outside the authority)
  and `host_ipv4` (which tokens are IPv4 addresses). Phase 1 rewrites the input;
  it no longer decides acceptance. `.encode_userinfo_charset_vec()` is the one
  survivor — it writes the spelling WHATWG *stores*, which the parser cannot
  infer because `rfc3986` must stay source-preserving.
- **R/parse-web.R** — the in-tree syntactic parser for the web/special-scheme
  route (http/https/ftp, plus ws/wss under `whatwg` and ftps under `rfc3986`). `.parse_web_url_one()`
  is the drop-in replacement for the `curl::curl_parse_url()` call Phase 2 used
  to make: it takes ONE already-prepared URL and returns either `NULL` (parse
  error) or the nine components libcurl returned, so every downstream
  `.if_null(x, NA_character_)` keeps working. The selected standard governs
  component spelling. `$url` is the prepared input verbatim, unused by rurl.
  Beside them stand the parts as written that the nine lose: the port
  (`port_token`), the undivided credentials (`userinfo`) and the path before
  its dot segments are resolved (`raw_path`).
  The file header carries the original comparison with libcurl. How each
  standard reads a web URL is one table, `.WEB_READING_RULES`: one complete row
  per standard, one column per question. `.read_web_rows()` (R/route.R) hands the
  parser the selected standard's row. The parser has no defaults, so a call
  without a complete row is an error. The file also holds the host parser
  (`.web_parse_host()`) and the IPv4/IPv6 canonicalizers. The
  narrow (libcurl-style) IPv4 reading for `rfc3986` is in tree; the
  WHATWG IPv4 reading is `raddr::addr_whatwg()` behind `.whatwg_ipv4_read()`
  (ADR 0018, amended 2026-10-09).
- **R/parse-state.R** — the non-web parse routes and the state model they share
  (ADR 0012 Layers 3a/3c/4a/4b). Its sections: the internal enum vocabularies
  (`.PATH_KIND`, `.HOST_KIND`, `.AUTHORITY_KIND`, `.WHATWG_HOST_FORM`,
  `.RFC_HOST_FORM`, …) and their pure classifiers; the Stage-B eligibility
  matrix (`.stage_b_eligibility()`); the RFC 3986 generic-URI grammar gate
  (`.RFC3986_*` regex constants, `.rfc3986_generic_uri_ok()`,
  `.rfc3986_uniform_gate_ok()`); the posture host/opaque parsers
  (`.parse_opaque_urls_vec()`, `.parse_rfc_file_urls_vec()`); the
  general parser that runs them (`.general_parse_vec()`); the recorded parse
  state (`.pack_parse_state()`, `.unpack_parse_state()`); and the row facts
  (`.row_facts_vec()`). Why the vocabulary is
  richer than one `opaque` flag: ADR 0012 D2 shows a single boolean cannot
  round-trip `foo:bar` / `foo:/bar` / `foo:///bar` / `foo://[::1]/bar`, so
  `authority_delimiter_present`, `authority_payload_kind` and `host_kind` are
  all retained. The vocabulary is internal state only — empty and absent hosts
  still both surface as `NA` publicly.
- **R/route.R** — which parser owns each row, or why none does, and what the owner
  read. The only file that calls the parsers.
  `.route_urls()` gives every row one route (web, WHATWG `file:` or general) or
  one refusal with its reason, plus the one string that its parser and the RFC
  3986 grammar gate both read. The settings are asked first and can refuse any
  row; the checks on what the web parser can read count for web rows only. The
  reason stays internal: `.derive_verdict_layers_vec()` reads it to tell a scheme
  the settings refuse from a syntax failure. `.read_components()` runs each row's
  parser and returns one table: route, refusal, whether the row parsed (the
  grammar gate included) and its components, the same columns whichever parser
  read them. The table ends before the host is interpreted: the numeric-host
  rules and the domain lookup are Stage A's. Failed rows keep their components for
  `get_mailto_recipients()` (RUL-031); Stage A drops those of failed general rows.
- **R/clean-url.R** — the clean URL
  ([ADR 0017](design/adr/0017-clean-url-is-a-lossy-policy-projection.md)).
  `.clean_url_vec()` takes Stage A's columns, the row facts, the `domain`
  column, the parse status and the options. It writes each row once, by the
  route that owns it: the web builder, the selected standard's serializer, or
  neither, which leaves `NA`. The policies only it uses live beside it:
  `www_handling` and `subdomain_levels_to_keep` (`.cleaned_host_vec()`) and the
  query filter.
- **R/options.R** — the parse options (#45). `.OPTIONS` is the one table of
  them, with each option's allowed values and default; `.parse_options()` checks
  a set of values against it and adds what the standard sets. `.caller_args()`
  reads what a call of `safe_parse_url()`, `safe_parse_urls()` or
  `get_clean_url()` names: the British alias, which options were
  supplied, the profile (`.URL_PROFILES`, `.resolve_profile()`) and the conflict
  checks (`.URL_STANDARD_PROFILES`, `.check_url_standard_conflicts()`).
  `.standard_parse_options()` gives the serializer and the key the posture of
  their standard. A new option is a row of the table and an argument of the
  functions that offer it.
- **R/old-options.R** — the `...` of every other function that reads URLs (#106,
  [ADR 0021](design/adr/0021-one-function-per-question.md)). `.call_options()` and
  `.call_args()` read it: a rare option, or a name of rurl 3.1.0, which
  `.OLD_OPTIONS` lets stop, warn or work in silence. The rest of the file writes the
  advice that such an error or warning gives.
- **R/tidy-url.R** — `tidy_url()` (#105): the `clean_url` of `profile = "seo"`
  through `.parse_options()`, with its own short list of options. The rare ones
  stand behind `...`, which `.checked_dots()` reads. After the parse it says
  which parameters and ports the defaults dropped, once per call.
- **R/verdicts.R** — the layered validation verdicts: the L1 syntax / L2 policy
  / L3 annotation vocabularies, their derivation
  (`.derive_verdict_layers_vec()`), the projection back to the legacy
  `parse_status` (`.project_parse_status_vec()`, "π"), and the public companion
  `get_parse_verdicts()`. Phase 12 **is** π ∘ layer-derivation, so there is one
  status-deciding path and the companion cannot drift from the column.
- **R/profiles.R** — the exported profile inspector `url_profile()` and nothing
  else (ADR 0012 Layer 6 / D6). The resolution machinery (`.URL_PROFILES`,
  `.validate_profile()`, `.resolve_profile()`) stays in `options.R` next to the
  knobs it bundles; the inspector calls that same `.resolve_profile()`, so
  "what does this profile do" and "what does the parse path do" cannot diverge.
  Explicit arguments always override a profile (the iron rule), and the result
  is flagged `customized = TRUE` when they do.
- **R/accessors.R** — public `get_*()` accessors, all built on the shared
  `.extract_from_urls()` helper over the cached engine. It takes any option of
  `.parse_options()` and passes it on.
- **R/domain.R** — Punycode helpers (`.normalize_and_punycode()`,
  `.punycode_to_unicode()`) and the `pslr` query seam
  (`.psl_registered_domain()`, `.psl_public_suffix()`, `.psl_suffix_extract()`,
  `.host_is_ace()`).
- **R/path-query.R** — low-level path normalization
  (`._collapse_path_slashes()`, `._remove_dot_segments()`,
  `._strip_index_page()`, and the per-standard
  `.rfc_unreserved_normalize()` / `.whatwg_preserve_normalize()`), the
  per-standard `path_encoding = "encode"` serializers
  (`.rfc3986_path_percent_encode()` / `.whatwg_path_percent_encode()`) and
  query-string parsing (`._parse_query_string()`). `._query_occurrences()` is
  the one place the filter args are applied to a query's parameters: the
  cleaner, `get_query()` where a filter arg is active, and the preview in
  `query_param_summary()` all read its decisions. Which URLs the filter applies
  to is a row fact, not decided here.
- **R/matching.R** — the package's own `match()`, `%in%`, `setdiff()` and
  `intersect()`, which every file here uses, and `.places_of_each()` to group by
  text. `factor()` and `split()` get numbers, not text.
- **R/time-limit.R** — tells R's own error for a caller's time limit from every
  other one, so that a handler which turns errors into `NA` passes it on.
- **R/inner-login.R** — the logins the parse does not report, since they stand
  inside an opaque path, a path, a query or a fragment: two byte patterns and a
  closed list of schemes, read by R/clean-url.R and R/format.R only (ADR 0017,
  row 12).
- **R/percent-coding.R** — the in-tree percent-coding primitives `.pct_escape()`
  / `.pct_unescape()`, byte-exact replacements for `curl::curl_escape()` /
  `curl::curl_unescape()` on every reachable input (two deviations, both
  strictly local improvements, are documented on each function). The escape set
  is a static 256-entry byte→chunk table, so it is not locale-dependent the way
  a naive `isalnum()` would be. These are **not** the WHATWG component
  serializers — `.whatwg_component_percent_encode()`, in the same file, preserves
  existing spellings and encodes a per-component set; these two are the plain
  RFC 3986 unreserved-set escape and the permissive decode rurl's presentation
  paths have always used. Do not merge them.
- **R/diagnostics.R** — `url_standard` diagnostics + `host_type`
  infrastructure: the vocab constants (`.URL_DIAGNOSTICS`, `.HOST_TYPES`), the
  per-URL diagnostics accumulator (`.diag_new()` / `.diag_add()`), the functions
  that read each family of facts (`.derive_url_metadata_vec()` calls them), and
  the companion-helper engine (`._url_metadata_vec()`). It reads Stage A's cached
  rows and the row facts, and parses nothing but the repaired twin of a failed
  `rfc3986` row, to say why that row failed. Metadata is surfaced ONLY through
  `get_host_type()` / `get_url_diagnostics()` / `get_scheme_class()` — never as
  widened parse columns/fields (see ADR 0006).
- **R/email-diagnostics.R** — the email/userinfo diagnostic vocabulary behind
  `get_mailto_recipients()`, the one surface that reads a `mailto:` recipient
  (RUL-037: the host accessors give a `mailto:` URL no host or user, ADR 0012
  D7's recipient decomposition withdrawn). Structural **facts** only, never a
  gate (D5) and never a new `safe_parse_url()` column (ADR 0006): each fact
  names the grammar it was judged against, and the same recipient is projected
  independently as RFC 6068 `mailto_*` vocabulary and as an RFC 5321 `smtp_*`
  wire candidate. The provenance rule is load-bearing — the positional `to`
  arrives still percent-encoded, so recipients are **tokenized before
  decoding** (a `%2C` is never a separator, an encoded quote or bracket still
  protects a raw comma) and each field is then decoded exactly once.
- **R/host-policy.R** — practical host-validation **policy** on top of
  standards-correct parsing: `is_valid_host()`, `check_hosts()`, and the
  `.HOST_POLICY_RULES` vocabulary (`url` / `dns` / `web` / `registrable` /
  `seo`). It never changes how a URL parses, never touches `parse_status`, and
  never widens the parse fields — it is a companion helper that reads the facts
  behind `get_host_type()`, `get_url_diagnostics()` and `get_host()` from one read
  of the cached parse (ADR 0006). It is
  also not a conformance oracle (ADR 0012 D5): `web = TRUE` means "no practical
  footgun rurl checks for", and the absence of a `reasons` token is not a
  conformance claim. The one fact the parser cannot express is the underscore
  split (`domain-std3-violation` bundles `_` with `+`), so the web/dns
  char-class checks run their own regex over the ASCII host form; everything
  else is read from facts the parser already surfaces.
- **R/scheme-policy.R** — the scheme-axis counterpart of `host-policy.R`:
  `check_schemes()`, which reports the scheme facts for a URL vector and, given
  a caller-supplied `allowed_schemes`, scores them against it. Like its host
  sibling it is a **policy** layer, not parser conformance — it never changes
  how a URL parses, and rejecting a conformant scheme at parse time is
  deliberately not offered, because that would make `parse_status` a function
  of a caller's local policy rather than of the standard (RUL-021, ADR 0006).
  The `reasons` vocabulary is descriptive by ruling and carries no risk label.
  It takes every fact from one read of the cached parse, never from the URL text,
  and classes a scheme as `get_scheme_class()` does.
- **R/url-readings.R** — `url_readings()`: the WHATWG and RFC 3986 readings of
  a URL side by side, and how they differ. It has no reading of its own: each
  address comes from `serialize_url()` and each host from `get_host()`.
- **R/url-key.R** — output surface **(e)**, the comparison key: `get_url_key()`,
  `url_key_policy()`, their print/format/`as.character` methods, and the engine
  under them. The key is derived from the canonical **identity** state — after
  standard interpretation, before any cleaning or display transform — and never
  from `clean_url`, which is why it shares `.fsss_record_vec()` with
  `serialize.R` rather than building its own record. No presentation dial can
  reach it: `path_encoding`, `host_encoding`, `www_handling`, case, query
  cleaning, `port_handling`, index/trailing-slash and every profile bundle are
  pinned to their identity values, so they are structurally incapable of moving
  a key byte. Framing is injective by construction, not delimiter
  concatenation. The key is not a URL and must never be rendered as one.
- **R/url-join.R** — the identity-keyed join family: `url_inner_join()`,
  `url_left_join()`, `url_right_join()`, `url_full_join()`, `url_semi_join()`,
  `url_anti_join()`, and the shared engine. It consumes
  `.url_key_compute_vec()` and compares framed bytes — it never touches
  `clean_url` and never re-derives identity. One immutable, symmetric policy is
  applied to both sides (side-specific rules are prohibited, because equality
  must stay symmetric and transitive), and row order is pinned per join rather
  than inherited: the family builds index vectors instead of calling `merge()`,
  whose docs call its order unspecified.
- **R/resolve.R** — `resolve_url()`, reference resolution composed over
  `safe_parse_urls()` (ADR 0007); the merge is standard-*aware* (see Invariants).
  It gives the resolved absolute string to `serialize_url()`.
- **R/serialize.R** — output surface **(b)**, the full-string standard
  serializer: `serialize_url()` and `.fsss_record_vec()`, the *lossless*
  serializer-input record the two spec-exact serializers
  (`.serialize_whatwg_full_vec()` / `.serialize_rfc_full_vec()`) take as their
  one argument. The record is deliberately not the 18-field public
  projection, which `.blank_to_na()` has already collapsed. It is built from
  Stage A's cached rows (`._stage_a_rows_cached()`): it never parses a URL whose
  row is cached, and never reads the URL's text (`test-one-reader.R`). The query
  and fragment kinds, the port's spelling and a general-routed row's other kinds
  come from `parse_state`, the other spellings from the `source_*` columns.
  `.fsss_encode_record_vec()` then percent-encodes the path and the query, once,
  for the serializer and the URL key alike. The key frames an authority for a
  WHATWG `file:\p`, which the parser records as having none.
- **R/format.R** — output surface **(d)**, safe human display: `format_url()`
  and its escape engine. The escaped code-point set is enumerated as static
  range matrices (`.FORMAT_IMMUTABLE_BLOCKS` / `.FORMAT_HAZARD_BLOCKS` /
  `.FORMAT_ESCAPE_BLOCKS`) with **no runtime Unicode general-category lookup**,
  so the rule is Unicode-version-invariant by construction; a test meta-guard
  deparses the namespace objects to enforce it. `.format_read_cp()` decodes UTF-8
  itself instead of handing the string to `stringi`, because an invalid octet
  must be *emitted* as `%XX` rather than throw or be replaced. It reads
  `serialize.R`'s record, so it is loaded after it.
- **R/status-constants.R** — the `.STATUS_*` parse-status constants and the
  `.is_*_status()` predicates that a documentation check reads.
- **R/utils.R** — the `.if_null()` NULL-default helper, the scheme tables
  (`.WHATWG_SPECIAL_SCHEMES`, `.SCHEME_DEFAULT_PORTS`, `.SUPPORTED_SCHEMES`),
  and `.spu_result_fields` (the single source of truth for parse result
  columns).
- **R/strings-base.R** — the byte-mode base-R string layer that
  [ADR 0019](design/adr/0019-string-operations-run-in-base-r.md) moves string
  operations onto: `.bytes_detect()`, `.bytes_replace()`, `.bytes_locate()`,
  `.bytes_capture()`, `.bytes_cut()` and `.bytes_split_fixed()`. They run
  `perl = TRUE, useBytes = TRUE`, so a leading U+FEFF is data, an
  invalid-UTF-8 row gets its own result, and positions and cuts are both in
  bytes. Each result is declared UTF-8 again. `.bytes_check_pattern()` refuses
  regex constructs whose byte-mode meaning depends on the locale. It reads each
  regex once a session; `.bytes_checked` holds those that passed.
- **R/input-boundary.R** — how rurl reads a caller's string:
  `.prepare_url_input()`, the one input boundary, and the helpers it is made of
  (`.latin1_input_to_utf8()`, `.neutralize_bytes_input()`), plus
  `.mark_host_utf8()`.
- **R/cache.R** — the cache registry (`.CACHE_REGISTRY`), the memoization caches
  and the internal helpers that read and write them, `.cache_key_ascii()`
  included.
- **R/query-denylist.R** — the built-in tracker-parameter denylist for
  `query_handling = "filter"`.
- **R/zzz.R** — package init (`.onLoad`), the default cache bound and the public
  cache API.

## Key internal functions

- `.normalize_and_punycode()` (R/domain.R) — IDNA/Punycode encoding with NFC
  normalization, for host reconstruction (`host_encoding = "idna"`).
- `.punycode_to_unicode()` (R/domain.R) — per-label Punycode decoding to
  Unicode (lenient `puny_decode` + `iconv` sanitization; `host_encoding =
  "unicode"` and `get_host()`). See ADR 0002 for why these two helpers are
  kept rather than replaced by `punycoder::host_normalize()`.
- `.uts46_error_vec()` / `.host_to_unicode_vec()` (R/domain.R) — whether UTS
  #46 processing records an error for a host, and the Unicode host, which is
  the ASCII one where it does (WHATWG "domain to Unicode").
- `.psl_registered_domain()` / `.psl_public_suffix()` (R/domain.R) — thin
  wrappers over `pslr::registrable_domain()` / `pslr::public_suffix()`.
- `.psl_suffix_extract()` (R/domain.R) — full canonical decomposition
  (subdomain / domain / suffix / registrable_domain) via
  `pslr::suffix_extract()`, used for STRUCTURAL policy decisions (www-prefix,
  subdomain-trim) on one canonical spelling.
- `.host_is_ace()` (R/domain.R) — TRUE if any host label is an `xn--` A-label;
  drives the `rfc3986` `host_encoding = "keep"` spelling choice. Under
  `whatwg`, `"keep"` is the ASCII host the host parser records, as `"idna"`
  (RUL-034).
- `.apply_host_standard_model_vec()` (R/parse-phases.R) — the `url_standard`
  host IPv4/reg-name model. Stage-A-affecting (`url_standard` enters the parse
  cache key). See ADR 0007; [ADR 0020](design/adr/0020-literal-execution-of-the-standards.md)
  makes `"whatwg"` the default and reads `NULL` as `"whatwg"`, so there is no
  unmodelled arm (RURL-mbhuhwzk). Under `whatwg`
  a host that ends in a number (`.host_ends_in_number_vec()`) is read by
  `.whatwg_ipv4_read()` (R/parse-web.R), the adapter over
  `raddr::addr_whatwg()`; an `NA` there is IPv4 failure and fails the URL.

## PSL delegation contract (R/domain.R)

`rurl` no longer ships or matches the Public Suffix List; `pslr` owns it (see
ADR 0001). `rurl` calls `pslr` with a fixed contract:

- `source` `"all"` / `"icann"` / `"private"` maps 1:1 onto `pslr` `section`.
- `output = "unicode"` by default (preserves rurl's historical decoded-IDN
  output; pslr defaults to ASCII A-labels). Structural/decision callers keep
  this default; the emitted domain/TLD path (`.derive_domain_tld_vec()`) instead
  selects the spelling from `host_encoding`, so
  `get_domain()`/`get_tld()`/`get_subdomain()` mirror `get_host()` (ASCII
  under the default `whatwg` `"keep"`, RUL-034).
- `unknown = "na"` so an unknown TLD yields `NA` rather than pslr's implicit
  `*`.
- pslr is queried on the **annotation candidate**, never on the identity host
  (`.psl_annotation_host_vec()`, R/parse-phases.R). The two differ only for a
  percent-encoded `rfc3986` reg-name, which keeps its source spelling in the
  host identity and so cannot be read by the PSL at all. The candidate is that
  host decoded **exactly once** as UTF-8 — legitimate because RFC 3986 §3.2.2
  admits percent-encoded UTF-8 in `reg-name` and requires IDNA transformation
  before a DNS lookup, while §6.2.2.2 authorizes only unreserved decoding for
  URI normalization. The decode reaches domain/TLD and nothing else: acceptance,
  `final_host` and serialization are untouched, and an invalid-UTF-8 or
  non-domain result is the `unknown` annotation. Because everything after the
  decode is the ordinary pslr path, an `rfc3986` host's annotation agrees with
  the one `whatwg` computes for the same decoded host (RURL-jhsbzmsj).
- `invalid = "na"` so malformed hosts yield `NA` instead of erroring.
- Never use pslr session-global list switching (`psl_use()`) for per-request
  behavior (pslr PRD §12). Per-request list selection instead flows through the
  optional `engine` argument (RURL-mhibnqbd): the public functions accept a
  `pslr::psl_engine()` snapshot, `.parse_options()` stores it on `opts`, and the
  three wrappers thread it into `pslr::*(..., engine = engine)`. `engine = NULL`
  (the default) OMITS the argument so pslr resolves against its session-global
  default — byte-identical to the pre-engine behavior. (A `psl_engine()` holds a
  C++ external pointer that does not serialize across sessions/workers; it is
  never cached or sent to a worker — rebuild per process.)

## Data flow: the parse pipeline

`safe_parse_url()` is the workhorse; every `get_*()` accessor and
`resolve_url()` is built on it. The pipeline is split into two stages
(ADR 0003):

- **Stage A (`._parse_stage_a_vec`)** — the option-*independent*, cacheable
  parse: route the URL and read its components (`.read_components()`), detect IP
  hosts, apply the `url_standard` host model, derive domain/TLD via `pslr`. Its output is keyed by `.parse_cache_keys()` (the URL
  plus the small set of options that change *what is parsed*, notably
  `url_standard` and `scheme_policy`, plus the per-request `engine` identity so
  two engines over different lists never share a memoized domain/TLD —
  `.engine_cache_token()`; `NULL` → the identity of the session's list,
  `.psl_default_identity()`, or `""` with a `pslr` that has no
  `psl_identity()`). `scheme_policy` (ADR 0010) defaults
  to `"require"`. Only explicit inference or the browser profile supplies
  HTTP for bare hosts. Without a base, WHATWG rejects them. RFC 3986 general
  admission routes them through `.rfc3986_uri_reference_ok()` and splits
  the path, query and fragment without inventing an authority. The separate
  `scheme_relative_handling` policy still governs `//host`.
  One field, `parse_state`, records what the parser that owned the row knew
  and the other columns cannot say: the route, empty against absent query and
  fragment, the path and host kinds, whether a `//` introduces the authority,
  and the port's spelling. `.pack_parse_state()` writes it for every route.
  `.unpack_parse_state()` reads all of it and `.recorded_presence()` the query's
  or the fragment's kind alone. It is `NA` for a null row, whose route or refusal
  has a field of its own.
  Three more fields keep how the source spelled a part, only where the parse
  folded it: `source_scheme`, `source_host` (under `rfc3986`) and
  `source_userinfo`. `NA` there means "as the parsed column says";
  `.as_spelled()` puts the two together. For `profile = "rfc-syntax"`,
  `.parts_as_written()` puts the scheme and the general parser's hosts back
  before Stage B reads them. `scheme_inferred` tells an `http`
  that inference supplied from a written one, which the URL key frames.
  `._stage_a_rows_cached()` is the one door to the cached rows. The parse
  surface, the serializer record (`serialize_url()`, `format_url()`,
  `get_url_key()`) and the diagnostics all use it, so each one warms the cache
  for the others where their Stage A options agree, as they do by default for all
  but the key, which is parsed with scheme inference. Six of the fields serve the
  diagnostics alone, such as the host as written. A host type is the one fact not
  read off the row: it asks `pslr` each time, so it follows `pslr::psl_use()`.
- **Stage B (`._parse_stage_b_vec`)** — the presentation layer. It never
  parses: the kinds it dispatches on come from `parse_state`. It starts with
  the row facts (`.row_facts_vec()`, `R/parse-state.R`): each row's route, path
  kind, host kind and eligibility, derived once from Stage A's columns, so no
  later step works out again which options may touch a row. From these it
  builds two siblings that never see each other's working values: the parsed
  columns (`.parsed_columns_vec()`) and the clean URL (`.clean_url_vec()`), with
  the parse status between them. Both start from one host and path rendered
  without cleaning options (`.rendered_parts_vec()`). A cleaning option is read
  on the clean URL's side only, so it cannot change a column (`GLOSSARY.md`),
  and that side is built only for a caller that returns `clean_url`. Stage B is
  recomputed on every call and never cached, so editorial knobs
  (`port_handling`, `query_handling`, `case_handling`, …) do not multiply the
  cache key space.

`clean_url` is the cleaned label, not the comparison key, which is
`get_url_key()`'s. It excludes fragment and userinfo, includes the query only under `query_handling != "drop"` and the port
only under `port_handling != "exclude"`.

## Caches

- **Memoization**: Stage A and the Punycode encode/decode
  round-trips are cached in rurl; `pslr` caches its own PSL query results.
- **Registry**: caches are registered in `.CACHE_REGISTRY` (R/cache.R) and
  initialized in `.onLoad`; they persist for the R session.
- **Public API**: `rurl_clear_caches()` frees memory; `rurl_cache_info()`
  inspects; `rurl_cache_config()` covers `full_parse`, `puny_encode`,
  `puny_decode`.

## Invariants worth knowing

- **Accessor symmetry**: every `get_*()` accessor is a thin wrapper over
  `safe_parse_url()` reading one field; a test oracle enforces that the two
  agree, so accessors cannot silently drift from the parse result.
- **Diagnostics are companion-only** (ADR 0006): host/scheme/validation
  metadata is exposed through `get_host_type()` / `get_scheme_class()` /
  `get_url_diagnostics()`, never as new parse columns/fields.
- **`clean_url` is the contract**: callers merge on it and `tidy_url()` returns
  it, so any change to `clean_url` assembly changes which rows they match. The
  `url_*_join()` family keys on `get_url_key()` instead.
  `resolve_url()` returns `serialize_url()`'s full standard string (surface (b)
  — fragment and credentials preserved) under `url_standard`, `"whatwg"` by
  default. Up to 3.1.0 it returned `clean_url`.
  Surface (b) is the conformance substrate; surface (c) is a lossy SEO product
  and never carries a standards claim (P2.2 §1, P5.3 CLAIM-1).
- **No output surface substitutes for another** (P2.2 §5.1). The full-string
  surfaces are distinct products of the same parse and are not interchangeable:
  **(a)** source reproduction (`original_url`), **(b)** standard serialization
  (`serialize_url()`), **(c)** clean output (`get_clean_url()`), **(d)** safe
  display (`format_url()`), **(e)** the comparison key (`get_url_key()`, a
  non-URL projection). Credentials are reproduced only by (a)/(b), dropped by
  (c) and **redacted** by (d); a (d) string is display-only and must never
  re-enter serialization, a mutation baseline or a key. The rule that keeps this
  checkable is that (b) and (d) both consume the *lossless* serializer-input
  record, never a cleaned or formatted component (P2.2 §5.2).
- **Reference resolution is standard-aware** (P2.7 D-B, retiring PRD v2 D6):
  under `url_standard = "whatwg"` the WHATWG reference-*parsing* rules run
  before the RFC 3986 §5 merge — a reference carrying the base's own special
  scheme is relative, `\` reads as `/`, leading slash runs are skipped, and
  leading/trailing C0-or-space is stripped. Under `"rfc3986"` the merge is RFC
  3986 §5.2–§5.3. `NULL` reads as `"whatwg"`, the default
  ([ADR 0020](design/adr/0020-literal-execution-of-the-standards.md),
  RURL-mbhuhwzk). Only the scheme
  production (RFC 3986 §3.1) is shared by both named profiles, because the two
  standards agree on it. Measured over the WHATWG's own base-carrying corpus
  (`tests/testthat/test-wpt-base-relative.R`): all 274 rows exact. That is a **separate** population from the base-null
  WPT headline (336/336, `tests/testthat/test-wpt-full-suite.R`); the two are
  never summed and the 274/274 figure is not quoted as a conformance rate.

  **Which conformance numbers may be quoted.** Every figure here is
  dial-dependent, so measure at the canonical bundle and never at the defaults.
  Quotable: `scheme_acceptance = "general"` at **538/538** on the widened WPT
  oracle (336 success rows spanning 54 distinct schemes, plus 202 must-fail rows
  correctly rejected); the `rfc3986` profile at **519/519** on
  `tools/rfc3986-conformance-sweep.R`; and the acceptance split over the 257
  fixture rows carrying an RFC 3986 oracle — **164 conforming, 93 departing**
  *on the `clean_url` baseline*, each departure naming the ADR or ticket that
  owns it. That split is surface-dependent and the surface is part of the
  number: the same 257 rows re-baselined onto `serialize_url()` (P5.4) read
  **179 / 78**, and the current 325-runnable corpus reads **235 / 90**. All
  three are the acceptance axis and none of them is the serialization
  headline. An acceptance split quoted without naming its surface is this
  invariant's own trap in miniature — name the surface, or do not quote the
  number. Not quotable: the `web`
  posture's **176/336**, because the other 160 are ADR 0004 allowlist rejections
  and not conformance misses; any RFC percentage out of
  `inst/bench/standard-parity.R`, whose oracle is 37 hand-authored probes and
  cannot cover a grammar; and the base-relative 274/274 above. `analysis/` is
  read by no test, so nothing catches a stale figure there — re-derive from the
  harness before citing one.

- **Cut by byte position at the host and authority seams.** Locale-dependent
  parse verdicts come from mixing two index units in one walk: `stri_*` indexes
  **code points** (stringi decodes first) while base `substring()` / `nchar()`
  index **native characters**, so on `"unknown"`-marked multibyte input a
  position taken from one mis-slices the other. Worse, stringi marks every
  capture UTF-8 unconditionally, so `substring()` on a captured authority throws
  `invalid multibyte string` and aborts the whole vectorized call rather than
  the row. Locate and cut in the same unit — bytes — using the
  `R/strings-base.R` wrappers (`.bytes_locate()`, `.bytes_cut()`; ADR 0019),
  plus `.last_byte_index()` and `.byte_length()` in `R/utils.R` (the old
  `.byte_substring*()` and `.first_byte_index*()` were folded into the
  wrappers, ADR 0019 decision 5),
  with `.grepl_decodable()` at an acceptance seam; declare native-marked input
  UTF-8 with `Encoding<-` (never `enc2utf8()`) and validate with
  `validUTF8()`.
  `useBytes = TRUE` on a host-charset grep looks like the obvious fix and is
  not: it **widens acceptance**, because an ASCII pattern then matches inside an
  undecodable host and routes that row past a rejection it currently gets.

- **No re-parse of a rewritten input.** Acceptance and spelling are separate
  axes, and retry-on-failure conflates them by construction — the failure is its
  trigger and the rewrite is its payload, so one component's bytes end up
  deciding another component's spelling. The deleted `pqf` fallback is the worked
  example: whether a `<` in the *path* was stored raw or as `%3C` depended on
  whether the *query* happened to hold a space, under the very
  `path_encoding = "keep"` the function claimed to protect. Put accept/reject in
  the parser as a dial and leave rendering to the serializer, escaping only the
  bytes whose **acceptance** the dial changes.

- **One scheme production, RFC 3986 §3.1's.** `.split_uri_ref()`
  (`R/resolve.R`) and `.split_after_scheme()` both read
  `ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )`, on which the two standards
  agree. The frozen `NULL` profile kept RFC 3986 Appendix B's self-described
  non-validating `[^:/?#]+` group, which reads `10.0.0.7:8080/x` as a scheme
  and discards the base; [ADR 0020](design/adr/0020-literal-execution-of-the-standards.md)
  retired that profile and RURL-mbhuhwzk removed the carve-out, with every
  other `NULL`-only path: the RFC 8089 `file:` overlay's `NULL` reading
  (`localhost` emptied, a port rejected, the RUL-030 ASCII gate off), the
  undecodable-path-octet escape (RUL-029), and the `NULL` arms of the
  web parser's settings. `.validate_url_standard()` reads `NULL` as
  `"whatwg"`, so no code below a public entry point sees a `NULL` selector.

- **`rfc3986` means the generic syntax, scheme-agnostic.** Scheme-specific RFC
  constraints — RFC 9110 §4.2.1's empty-host MUST-reject, RFC 8089's file
  narrowing — belong to the `scheme_acceptance` / web-profile axis, not to
  `url_standard`, per ADR 0007's own one-axis-one-question rule. 29 of 519
  grammar-valid corpus rows turn on this reading, so it is not a wording
  preference. Settled from the same text: RFC 3986 §6.2.3's empty-path-equals-`/`
  equivalence sits under *Normalization and Comparison*, not parsing — the parsed
  path of `https://example.com` is **empty**, and `/` is correct only under
  `form = "normalized"`.

- **The `rfc3986` reject theme is routing, not grammar.** Every one of the 23
  residual rejections closed at 519/519 was a lower-layer or scheme-specific rule
  gating the scheme-agnostic selector, and four of the five fixes routed the row
  to the parser already right about it — the general/opaque parser — rather than
  teaching the web route a grammar it never modeled.

- **Two curl-guidance findings that are not bugs.** Both have been filed as bugs
  on sight. A raw space surviving in `mailto:a b@c.example` is conformant:
  opaque paths use the WHATWG **C0-control** percent-encode set only
  (`.whatwg_opaque_path_encode()`, `R/path-query.R`), and C0 controls *are*
  encoded. And the absence of
  loopback / private / link-local classification is settled layering, not an
  oversight — see [ADR 0018](design/adr/0018-ip-literals-belong-to-raddr.md).

## Dependencies

- `utils` — base-R helpers: `URLdecode()` on the host-decode path,
  `head()`/`tail()` for label slicing, `capture.output()` for engine identity.
- `stringi` — mainly Unicode tables (NFC before Punycode, full case mapping,
  the case-insensitive glob, the U+FFFD decode), at the calls
  `tools/stringi-call-allowlist.csv` names; that list is authoritative and
  still holds a few non-table calls the close-out has not moved (the host-label
  split, the URL-key byte count, the WHATWG leading strip). Other string
  operations run in base R; see
  [ADR 0019](design/adr/0019-string-operations-run-in-base-r.md). The guards
  kept around the remaining `stringi` calls, U+FEFF as data with its U+200B
  twin, and the explicit-`last` `substring()` rule are in
  [ADR 0005](design/adr/0005-intentional-base-r-string-exceptions.md).
- `punycoder` (>= 1.3.0) — Punycode encoding/decoding.
- `pslr` (>= 1.2.2) — Public Suffix List matching.
- `raddr` (>= 0.1.2) — IP address facts: the `ipv6-embedded-ipv4` diagnostic
  projects `addr_embedded_kind()`, and under `url_standard = "whatwg"`
  `addr_whatwg()` is the IPv4 host reading (ADR 0018 and its amendments). It
  brings in `rlang` and `vctrs`.

The syntactic URL parse is in-tree (`R/parse-web.R`); `curl` is no longer a
dependency.

## Gates on this file

`tools/architecture-map-gate.R` checks the three sections above that are exact
enumerations of a DESCRIPTION field — the load-order block, the
file/responsibility map, and the dependency list. It asserts four things, with
DESCRIPTION as the authority throughout:

1. the load-order block lists exactly `Collate:`, **in the same order** — the
   block's whole subject is the order, so a set comparison would let it lie
   about the thing it is for;
2. every `Collate:` file has a `**R/<file>**` entry in the file map;
3. no map entry names a file that is not in `Collate:` — the direction a rename
   or a deletion breaks;
4. `## Dependencies` names exactly the packages in `Imports:`, each carrying the
   same version floor. Compared as a **set**, unlike the load order: that
   section groups by importance and has no order to be wrong about.

Nothing else in this file is gated, and deliberately so: the rest is prose that
a checker could only pretend to judge. These three sections are different in
kind, and all three had drifted. Measured 2026-08-12, the load-order block
listed 14 of 24 files, the map documented 15 of 24 — including no entry for
`R/parse-web.R`, which holds the parser this file exists to explain — and the
dependency list named three of the four imports, missing `utils`. Every gap
arrived the same way: a slice edited DESCRIPTION because `R CMD build` or `R CMD
check` forced it, and had no reason to open this document. That is also why the
gate's CI trigger is `DESCRIPTION` rather than `R/**`.

Property 4 gates the version floors rather than banning them (RURL-rnwfclja).
Forbidding version numbers in this prose would remove the drift surface instead
of policing it, and would be marginally cheaper to check — but it also removes
the answer to what the section is asked most, "which packages, at what minimum",
and the gate makes the transcription safe anyway. The coupling is the intended
one: a floor bump now touches DESCRIPTION and this file in one commit.

`## Key internal functions` is **not** gated and should stay that way. It is a
curated selection, not an enumeration; a bijection against `R/` would buy stub
entries for several hundred internal functions and nothing else.

The cost of the rule is one paragraph per new R file. That is the trade being
made knowingly: a stub entry is worse than honest silence in a package with
hundreds of files, and better than silence in one with twenty-four, where every
file is a subsystem with a header comment already explaining itself.

Run it directly, or let `tools/verify.R` run it:

```sh
Rscript tools/architecture-map-gate.R             # scan, exit 1 on a gap
Rscript tools/architecture-map-gate.R --self-test # 3 positive + 17 negative cases
```
