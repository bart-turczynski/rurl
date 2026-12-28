# Posture card — read before touching parse behavior or a conformance test

One page. Every recipe below was read from `R/options.R` (`.URL_PROFILES`,
`.URL_STANDARD_PROFILES`) on 2026-09-03; when a value here disagrees with the
tree, the tree wins and this card is the file to fix.

## Three questions, in this order

1. **Which standard?** `url_standard = "whatwg"` (the default) | `"rfc3986"`.
   `NULL` is accepted wherever `url_standard` is a parameter and means
   `"whatwg"` ([ADR 0020](adr/0020-literal-execution-of-the-standards.md)
   D3/D4); the frozen pre-selector profile is retired, and the companion
   helpers answer under `"whatwg"` too. Under `"whatwg"` an explicit
   `case_handling = "lower"`/`"upper"` or `path_normalization = "both"`
   shapes `clean_url` only; `"keep"`, `"none"` and `"collapse_slashes"` are an
   error that names `profile = "rfc-syntax"` (D4a).
2. **Which acceptance?** `scheme_policy = "require"` (default) supplies no
   scheme. Without a base, WHATWG fails and RFC 3986 general admission
   accepts relative references. Explicit `"infer"` and the browser profile
   add HTTP to bare hosts ([ADR 0010](adr/0010-scheme-policy-acceptance-axis.md)).
   `scheme_acceptance` defaults to `"general"` (any valid scheme token).
   `"web"` restricts admission to five schemes, as does the `seo` profile
   (ADR 0012, 4.0 amendment).
3. **Which substrate?** A conformance claim is made on `serialize_url()`.
   Identity is made on `safe_parse_urls()` components or `get_url_key()`.
   **`clean_url` is never a conformance oracle** — it is a lossy policy
   projection ([ADR 0017](adr/0017-clean-url-is-a-lossy-policy-projection.md)).

## The recipes (copy them; do not paraphrase)

| Posture | Exact arguments | Serialize with |
|---|---|---|
| **WHATWG** | `profile = "whatwg"` — equals `url_standard = "whatwg", scheme_policy = "require", scheme_acceptance = "general", scheme_relative_handling = "error"` | `serialize_url(x, url_standard = "whatwg")` |
| **RFC 3986, normalizing** | `url_standard = "rfc3986", scheme_policy = "require", scheme_acceptance = "general"` (governed: `path_normalization = "dot_segments"`, `case_handling = "lower_host"`) | `serialize_url(x, url_standard = "rfc3986", form = "normalized")` |
| **RFC 3986, syntax only** | `profile = "rfc-syntax"` — `url_standard = "rfc3986"` with `path_normalization = "none"`, `case_handling = "keep"`, `scheme_relative_handling = "keep"` | `serialize_url(x, url_standard = "rfc3986", form = "source")` |

`Rscript tools/posture-probe.R <url>` prints the postures side by side with the
oracle's expected value where a fixture row exists. `url_profile("whatwg")`
prints exactly what a profile bundles.

## Where posture gets lost (each one has cost a ticket)

- **The default differs by function.** Every function with a `url_standard`
  parameter defaults to `"whatwg"` — the parse surface, the accessors, the
  three companion helpers, `get_parse_verdicts`, `resolve_url`,
  `check_hosts`/`check_schemes`/`is_valid_host` — except
  `get_mailto_recipients`, which defaults to `"rfc3986"`. `NULL` means
  `"whatwg"` everywhere, so `get_mailto_recipients(x, url_standard = NULL)`
  is not `get_mailto_recipients(x)`. The default parser matches the WHATWG
  recipe above. Name the posture even when it equals the default.
- **The axis has an old name.** `serialize_url()` and `url_key_policy()` take
  `url_standard` like every other function since 4.0.0, and still take the
  older `standard` (#105). `url_standard = NULL` reads as `"whatwg"`, and
  `standard = NULL` stays an error there (RURL-ouorolhb).
- **Check the profile's other settings.** `profile = "rfc-syntax"` turns
  normalization off. `url_standard = "rfc3986"` turns it on for URIs.
  Neither one removes dot segments from unresolved relative paths.
- **`rfc3986` is US-ASCII.** A raw code point above U+007F in any component
  is a parse error there (RFC 3986 §2, §2.5, §3.2.2; RUL-030); only its
  percent-encoded UTF-8 spelling parses. Unicode input belongs to `whatwg`;
  there is no IRI mode. RUL-031:
  `get_mailto_recipients()` still yields a rejected URL's recipients, each
  row carrying the URL's `parse_status` and `url_diagnostics`; and
  `host_encoding = "unicode"` (like `path_encoding = "decode"`) is a display
  form of a URL that parsed, which need not re-parse.
- **Ungoverned is not selector-independent.** `host_encoding` decodes only
  under `rfc3986`; `path_encoding` switches encoder under WHATWG.
  (`port_handling` shapes `clean_url` only; the WHATWG `port` column nulls a
  default port whatever its value, RURL-eglhowqo.) A test comment once assumed otherwise
  ([ADR 0016](adr/0016-null-freeze-binds-selector-caused-drift.md), now
  superseded by ADR 0020).
- **The frame vs the payload.** A test that varies the input while holding
  `url_standard` fixed cannot reach code gated on the other arm. When a
  behavior is claimed invariant across arms, loop the selector.

## Which layer does the rule belong to?

Before fixing, name the layer; three tickets were reverted for mixing them.

| Layer | Example | Belongs in |
|---|---|---|
| Generic syntax | RFC 3986 §3 grammar, §6.2.2 normalization | the `rfc3986` arm |
| WHATWG parser | host parser, UTS-46, backslash, special schemes | the `whatwg` arm |
| Scheme overlay | RFC 8089 `file:` no-port, RFC 9110 non-empty host | a reportable fact / `web` acceptance, never the generic grammar |
| Transport | 16-bit port ceiling | never a syntax gate under `rfc3986` |
| Presentation | `host_encoding`, `path_encoding`, `format_url` | an orthogonal dial (ADR 0011), never the parse record |

Exception to the transport row: the `port` column is an R integer, so under `rfc3986` a port above 2147483647 is a parse error on every route, a representation limit the `port-out-of-integer-range` diagnostic names (RUL-036).

## Definition of done for a conformance change

- The new test is shown **red at the pre-fix baseline** under the named posture.
- The named suite passes: `testthat::test_local(filter = "<suite>")` — WPT:
  `wpt-full-suite`, `wpt-base-relative`; RFC 3986: `rfc3986-grammar`,
  `rfc3986-appendix-b`, `url-standard-conformance`; vectors:
  `external-url-vectors`.
- Oracle fixture edits touch only the columns scoped to the posture
  ([oracle-fixtures.md](oracle-fixtures.md)); a flipped row re-pins the sha256
  in **both** `oracle-provenance.json` and the register row.
- A `NEWS.md` bullet cites the standard as a short clause, such as "(RFC 3986 §3.2.2)".
- `.fleet-ci/gate auto` passes (its full tier runs the manifest gates
  through `Rscript tools/verify.R --gates`, which reports `0 failed`).
- No ADR, decision record or worklog unless the change flips a contract claim
  or changes a user-visible default with no governing ADR.

Rulings no gate derives live in
[work/url-v3/registers/rulings.md](work/url-v3/registers/rulings.md).
