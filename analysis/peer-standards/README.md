# Which reading does each parser result support?

This is a no-base study of rurl 3.1.0.9000 at
`6ecc01357e881a14309970adf2574a565fc7a630` (2026-12-22). It covers the first
frozen comparison and timing qualification subsets. Missing interfaces
and unresolved evidence keep the investigation open. The unit is a
**field difference**. Counts repeat inputs across calls, fields, cache
states and profiles. They do not measure error rates.

## Results

| Study | rurl | Peer | Neither | Presentation | Unspecified | Incomparable | Dependent | Unresolved | Total |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Comparison | 7139 | 4 | 3 | 4356 | 140 | 664 | 0 | 90 | 12396 |
| Qualification | 448 | 0 | 0 | 0 | 0 | 0 | 256 | 0 | 704 |

Support refers to the **exact selected field or serialization**. A peer can
legitimately offer a different form. In particular, a source path can
remain valid URI syntax when a normalized form removes dot segments.
Neither side gets credit for a missing measurement. For comparable
differences the target is single-valued, so no two distinct spellings
both equal it. Read the reason column before attributing a defect.

- **Admission and serialization** agree with the independent derivations
  across the four rurl postures, including the 392 inputs under each.
  RFC relative references have no absolute serialization. The study
  compares only their admission and parse facts.
- **Syntax host** has two deviations across seven comparisons, tracked
  in [#28](https://gitlab.com/bart-turczynski/rurl/-/issues/28). For
  `https://%43%7C/` and `https://n.pr%2ee.gg` the host column gives
  `C%7C` and `n.pr.e.gg`. The two source serializers retain the input.
  Python and httr preserve each host. httr2 and both curl modes give
  `C|` on the first input, outside the reg-name production. RFC 3986
  §§2.3 and 6.2.2.2 allow decoding C or dot as **normalization**.
  The selected syntax profile disclaims that step (ADR 0012 D1,
  ADR 0020 D5). The change preserves URI equivalence.
- **Normalized file hosts** on `file://%43%7C/`, `file://%43%3A` and
  `file://%43%7C` retain the escaped C in the parse column. The normalized
  serializers give `file://c%7C/`, `file://c%3A/` and `file://c%7C/`.
  This arose in the full replay, outside the host disagreement rows.
  The column keeps a valid equivalent reg-name. Only the serializer
  promises the full normalized form. No defect established.
- **Qualification** uses occurrence IDs. In each cache state, 32 long
  paths preserve every `%2F` under the path state. The httr2 adapter
  shows literal slashes. For 32 Unicode inputs the domain becomes
  `hN.xn--bcher-kva.de` and the last segment becomes `caf%C3%A9`.
  httr and httr2 return Unicode for both, curl for the host. For 32
  ports of 70000 the port state fails. httr returns a split. The four
  other fields per failed input have no URL record to compare.
  The left side here comes from a fresh WHATWG replay checked against
  the qualification target, not a second peer measurement.

### Reading the remaining rows

- **Presentation** preserves blank versus NA where the target is empty
  or a Node or Python getter conflates absence and emptiness. ADR 0012
  D2 maps empty hosts, queries and fragments to NA. WHATWG credentials
  start empty and a default port becomes null. Check the separately
  derived serialization, including `?#`, for the retained delimiters.
  No slash was prepended to httr paths, no IPv6 brackets added to Python
  hostnames and no percent escapes rewritten to raise parity.
  Two distinct empty-field cases support rurl. In eight comparisons
  httr splits a bracketed IPv6 host at a colon, yielding hostname
  `[`, an empty port and a broken builder result. In 18 more, httr2
  and both curl modes supply empty credentials on RFC paths such as
  `http:/@www.example.com` without `//`. Their absent fields on
  `https://example.com/` are null, so these blanks carry information.
- **Unspecified** covers split credentials where RFC §3.2.1 gives a
  single userinfo component. Without userinfo a nonempty credential has
  no basis. The serializer checks the complete authority either way.
- **Incomparable** covers 632 ordered query lists versus text and 32
  unavailable absolute serializations of references. Neither a parameter
  list nor a split's reconstructed relative string answers that question.
- **Unresolved** covers 48 admission comparisons on four hosts ending
  in `%80` or `%A0` (both curl modes and httr2). Did parsing fail or
  only the R encoding step? Obtain a typed result before scoring.
  For 34 httr2 build exceptions recover a serialization or document
  unsupported construction. For eight httr2/curl fragment observations
  recover the encoded bytes before decoding `%EF`. The 13 Python port
  getter exceptions are distinct from split admission and remain in
  the raw records. No failed getter counts as a rejection.
- **History and holds**. The October audit's defaults (findings 1–3)
  moved in `7044fb9` and `6ecc013`. WHATWG path spelling (5) landed
  in `7044fb9`, ASCII host presentation (4) in `ce473f5`, default port
  handling (9) in `5254b92`, and RFC source port spelling (15) in
  `ebc1d70`. Audit 10 concerns explicit IDNA, a different call.
  `http://é..example/` gives `xn--9ca..example` on this development
  punycoder. That does not establish release availability or lift the
  empty-label hold. No private inputs, live probes or fixture changes.

## Reproduce offline

Use CPython 3.15.3 and the recorded R 4.6.2 environment. Run from the
checkout root with fresh output paths in an existing scratch directory.

```sh
Rscript --vanilla analysis/peer-standards/replay.R "$PWD" "$scratch/facts.jsonl"
python3 -B analysis/peer-standards/ledger.py write "$scratch/facts.jsonl" "$scratch/ledger.jsonl.gz"
python3 -B analysis/peer-standards/ledger.py check "$scratch/facts.jsonl" "$scratch/ledger.jsonl.gz"
```

[replay.R](replay.R) verifies the loaded checkout, locale and relevant
versions. It calls `safe_parse_urls` and `serialize_url` separately.
The archive header's `pins.R.parse` and `pins.R.serialize` give arguments
for default, explicit WHATWG, RFC syntax/source and RFC normalized.
Warnings about public suffixes are still successful parses.
[derive.py](derive.py) consumes only input and posture. [ledger.py](ledger.py)
checks those derivations against fresh facts and frozen raw observations,
including the exact host exceptions above. It reads back the generated
ledger, requiring unique keys and a byte-equivalent canonical JSON record
per source difference in both directions. Missing, foreign, duplicate
and unsupported verdict controls must each fail for the right reason.

[Compressed evidence](evidence.jsonl.xz) retains public data only. Read
as UTF-8 JSON Lines with Python `lzma.open`. The header carries calls,
versions, script hashes, comparison cases with source IDs, and the 96
qualification inputs. One record per header case follows in order with
all ten observations and review rows. The last line holds qualification
mismatches. To verify provenance with the original directories, run

```sh
python3 -B analysis/peer-standards/ledger.py pack "$first" "$second" "$check" "$scratch/copy.xz"
```

The two comparison manifests and every listed file must match their
SHA-256 pins. The timing manifest, mismatches and build record have
separate pins. Compare the printed decompressed SHA-256 with `PIN` in
ledger.py. No local paths from the run manifests are needed.

The output key is `(study, id, posture, peer, state, field)`. Study 25
uses SHA-256 of exact UTF-8 input bytes and null state. Join observations
by case and parser (posture for the left side, peer for the right).
Study 27 keeps `pt-*` IDs and reset/warm state. Join by ID to the header's
bench array and by ID, state, API and field to the last line. Its observed
values are the materialized five-column task. The source supplies no
pre-adapter peer records for those calls. Never pool the two curl labels.

- Comparison calls are Python `urllib.parse.urlsplit`, getters and
  `geturl()`, Node 26.15.1 `new URL(input)`, getters and href,
  httr 1.4.9 `parse_url` and `build_url`, httr2 1.3.0 `url_parse` and
  `url_build`, curl 8.3.0 `curl_parse_url` and returned url, at defaults
  and with `decode=FALSE, params=FALSE` (`curl_encoded`).
- Qualification uses the same R versions and parse functions. Its
  `curl` uses both options false. The repeated states qualify the task,
  without timing or re-running a peer here.

## Derivation key

Each trace expands as follows. The code implements only these pinned
families. It is not a general parser. Extend the source pins, coverage
checks, derivations and controls together for any later roster.
The `validation` entries identify selected recoverable errors. Only
`fatal` means rejection. No scheme allowlist, DNS lookup, transport
policy, implicit base or cleaning transform participates.

### W — [WHATWG URL, 8 December 2026 snapshot](https://url.spec.whatwg.org/commit-snapshots/a08ef586d5425254f5555838ab91ef80445b5843/)

- [§4.4 basic parser](https://url.spec.whatwg.org/#concept-basic-url-parser)
  preprocessing steps 1–3 trim outer C0/space and remove tab, LF and CR.
  Scheme start and scheme require an ASCII letter, then letters, digits,
  plus, minus or dot before a colon. Lowercase that scheme.
  [No scheme step 1](https://url.spec.whatwg.org/#no-scheme-state)
  fails with no base. Thus `example.com`, the empty input and
  `//example.com/a` fail. The dot in `www.php.net:80/index.php`
  is legal scheme data.
- [Special authority slashes](https://url.spec.whatwg.org/#special-authority-slashes-state)
  and ignore slashes enter authority despite missing or excess slashes.
  For special schemes backslashes also separate paths.
  [Authority](https://url.spec.whatwg.org/#authority-state) processes
  credentials before the last @, encodes earlier @ as %40, splits at
  the first colon and reports invalid credentials. Missing host after @
  fails. [Host](https://url.spec.whatwg.org/#host-state) forbids an
  empty host before a port or on a special non-file URL.
  [Port](https://url.spec.whatwg.org/#port-state) requires decimal digits
  in range 0–65535 when nonempty and nulls a scheme default.
  [File host](https://url.spec.whatwg.org/#file-host-state) sends the whole
  token through host parsing and maps localhost to empty.
- [§3.5 host parser](https://url.spec.whatwg.org/#concept-host-parser)
  handles bracketed IPv6 first. Eight 16-bit pieces after one optional
  compression, with a decimal tail counting as two, exclude repeated
  compression and malformed octets. [§3.6](https://url.spec.whatwg.org/#concept-host-serializer)
  uses lowercase hex, compresses the first longest run of at least two
  zeroes, and retains brackets. Non-special opaque hosts reject forbidden
  host points and retain case. Special domains percent-decode UTF-8 first.
  [§3.3 domain parser](https://url.spec.whatwg.org/#idna)
  steps 5–8 lowercase ASCII even after strict validation errors, run
  relaxed ToASCII for non-ASCII, and reject empty or forbidden results.
  Thus `ho%2Fst` fails on U+002F while the same escape in path stays data.
- [Ends in a number](https://url.spec.whatwg.org/#ends-in-a-number-checker)
  tests the last part after dropping one terminal dot. Decimal digits
  trigger IPv4 even if octal parsing then fails (`09`).
  [IPv4 parser](https://url.spec.whatwg.org/#concept-ipv4-parser)
  steps 1–14 allow one to four parts, 0x hex, leading-zero octal and
  decimal otherwise. The trace lists parsed integers. Nonfinal parts
  fit one octet each, the final part fills the remaining octets.
  Hence `0x7f.256` becomes `127.0.1.0`. Step 3 reports
  `IPv4-too-few-parts` even for decimal `127.1` and continues parsing.
- [Path start and path](https://url.spec.whatwg.org/#path-state) give
  special URLs at least a slash. Skip single dots and pop for double
  dots, including escaped dots, retaining final empty segments.
  [Opaque path](https://url.spec.whatwg.org/#opaque-path-state) uses
  C0 encoding and escapes the last space before a query or fragment.
  [§1.3](https://url.spec.whatwg.org/#percent-encoded-bytes) supplies
  UTF-8 escape sets for each state. Query adds apostrophe on special URLs.
  Fragment includes backtick. Invalid percent units can survive with
  validation errors. [§4.5 serializer](https://url.spec.whatwg.org/#concept-url-serializer)
  assembles credentials, host, non-null port, path and each non-null
  query or fragment including its delimiter.

### U — [UTS #46 rev. 36 §§4–4.2](https://www.unicode.org/reports/tr46/tr46-36.html)

For this finite NFC repertoire the [Unicode 18 table](https://www.unicode.org/Public/18.0.0/idna/IdnaMappingTable.txt)
maps U+3002, FF0E and FF61 to dot, ignores 00AD and disallows FFFD
(including UTF-8 replacement) and FFFF. The remaining non-ASCII host
letters and U+1F4A9 are valid. No joiner, combining initial or RTL
rule intervenes. Lowercase ASCII, split on mapped dots and apply
[RFC 3492 §6.3](https://www.rfc-editor.org/rfc/rfc3492.html#section-6.3)
Punycode to non-ASCII labels only. Nontransitional processing, Bidi
and joiner checks enabled, STD3, hyphen checks and DNS length disabled.
A wholly ignored host fails the URL domain parser. An interior empty
label survives. The implementation pin uses Unicode 17.

### R — [RFC 3986 Appendix A](https://www.rfc-editor.org/rfc/rfc3986.html#appendix-A)

- [§§4.1–4.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-4.2)
  choose URI or relative-ref. Without a scheme, double slash starts a
  network path. A first relative segment cannot contain a colon.
  `example.com` satisfies path-noscheme, with no authority. Empty path
  also parses. Nothing is resolved under §5.2 without a base.
- [§§2–3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3) require
  ASCII. Recognize fragment and query delimiters before decoding. Both
  allow pchar, slash and question mark. Paths permit pchar and slash.
  In authority, userinfo permits colon but no raw @. Host admits an
  IP-literal, IPv4address or reg-name (unreserved, sub-delims or percent
  plus two hex digits). Failed dotted decimals can still be reg-names.
  Bracketed hosts in this set require IPv6address. Port is zero or more
  digits without a transport bound. Scheme restrictions on HTTP or file
  authorities are separate from generic syntax.
- [§5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)
  recomposes source components with delimiters intact.
  [§§6.2.2–6.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2)
  optionally normalize scheme/host case and triplet hex, decode only
  unreserved escapes and apply §5.2.4 to dot segments in URI paths.
  `%2E` can thus become a dot while `%2F` remains encoded.
  The selected normalized serializer adds slash on an empty authority
  path and elides empty and default ports (HTTP 80,
  [HTTPS 443](https://www.rfc-editor.org/rfc/rfc9110.html#section-4.2.2)).
  Parse facts still expose an explicit port and an empty path.

Cross-checks use the general admission overlap in
[standard-parity.R](../../inst/bench/standard-parity.R) and its
[frozen tables](../parity/README.md), plus pinned WPT inputs (202
failures, 47 exact hrefs). Of 17 overlapping RFC rejection probes,
five carry historical policy departures and satisfy generic syntax.
The ABNF referee from [the RFC audit](../../tools/oracle-audit-rfc3986.R)
checks only scheme-bearing inputs. Neither its URI production nor Ruby
decides relative references. All expectations above are derived before
comparison with peer outcomes.
