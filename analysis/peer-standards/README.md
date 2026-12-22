# Which reading does each parser result support?

See the [six-interface continuation](SIX.md) for all 51,077 comparison
rows and the #28 replay on main. The results below preserve schema 2.

This is a no-base study of rurl 3.1.0.9000 at
`6ecc01357e881a14309970adf2574a565fc7a630` (2026-12-22). The expanded
comparison covers 392 inputs, 4,312 observations, 13,852 differences
and 4,166 incomparable entries. The unit is a **review row**.
Counts repeat inputs across calls, fields, cache
states and profiles. They do not measure error rates.

## Results

| Study | rurl | Peer | Neither | Presentation | Unspecified | Incomparable | Dependent | Unresolved | Total |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Comparison | 7801 | 4 | 7 | 5908 | 140 | 4158 | 0 | 0 | 18018 |
| Qualification | 512 | 0 | 0 | 0 | 0 | 0 | 256 | 0 | 768 |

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
- **Syntax host** has two deviations across eight comparisons, tracked
  in [#28](https://gitlab.com/bart-turczynski/rurl/-/issues/28). For
  `https://%43%7C/` and `https://n.pr%2ee.gg` the host column gives
  `C%7C` and `n.pr.e.gg`. The two source serializers retain the input.
  Python and httr preserve each host. httr2, both curl modes and xml2 give
  `C|` on the first input, outside the reg-name production. On the second
  input xml2 shares the deviation and generates no difference. RFC 3986
  §§2.3 and 6.2.2.2 allow decoding C or dot as **normalization**.
  The selected syntax profile disclaims that step (ADR 0012 D1,
  ADR 0020 D5). The change preserves URI equivalence.
- **Normalized file hosts** on `file://%43%7C/`, `file://%43%3A` and
  `file://%43%7C` retain the escaped C in the parse column. The normalized
  serializers give `file://c%7C/`, `file://c%3A/` and `file://c%7C/`.
  Three new xml2 rows show `C|` or `C:`. Neither spelling on either
  side matches the exact normalized target. The literal pipe and colon
  cannot occur in reg-name (§3.2.2).
  The column keeps a valid equivalent reg-name. Only the serializer
  promises the full normalized form. No defect established.
- **Qualification** uses occurrence IDs. In each cache state, 32 long
  paths preserve every `%2F` under the path state. Both httr2 and xml2
  show literal slashes. For xml2 the checker verifies all 80 replacements
  per path on `pt-escaped-0001` through `pt-escaped-0032` in both states.
  The path state treats the three ASCII characters as data and splits
  only at actual separators. For 32 Unicode inputs the domain becomes
  `hN.xn--bcher-kva.de` and the last segment becomes `caf%C3%A9`.
  httr and httr2 return Unicode for both, curl for the host. For 32
  ports of 70000 the port state fails. httr returns a split. The four
  other fields per failed input have no URL record to compare.
  The left side here comes from a fresh WHATWG replay checked against
  the qualification target, not a second peer measurement.

### Reading the remaining rows

- **Presentation** preserves blank versus NA where the target is empty
  or a Node, Python or xml2 getter conflates absence and emptiness. ADR 0012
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
- **Incomparable** includes 632 ordered query lists versus text and 32
  unavailable absolute serializations of references. Neither a parameter
  list nor a split's reconstructed relative string answers that question.
- **Coverage** remains open for both urlparse interfaces, adaR,
  urltools, XML and nanonext. All measured differences have a derivation
  or an explicit limit on what the operation establishes. The 13 Python port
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

### xml2 evidence

The 392 scalar `xml2::url_parse` calls use xml2 1.6.0 with libxml2
2.14.4. The archive pins the binary. Only 263 calls have a nonblank
text witness. The other 129 have no safe port observation and no
decision on admission. Both the empty string and a malformed bracket
control give all blanks. Replay checks these before reading any integer
and tests a port expression that throws if forced.

- Of the 2,210 new differences, 662 support rurl, four match neither
  exact target (the hosts above), and 1,544 are blank projections.
  For instance `http://x/` and `http://x/?#` have identical xml2
  text. The W serializer and RFC §5.3 preserve the distinction.
  A blank in place of a required **nonempty** component still differs.
  All 324 admission differences have a positive xml2 witness and a
  derived failure. In both RFC postures all 18 examples fail IP-literal,
  including `[:1]` (no compression and too few pieces).
- The 3,412 additional incomparable entries comprise 516 indeterminate
  admissions, 1,456 unsupported separate credentials (only combined
  `user`), 728 absent serializer interfaces, 700 sentinel or NA ports
  (even explicit zero returns NA here), eight host and four fragment
  byte sequences. The last twelve contain non-UTF-8 octets. Preserve
  their hex. No xml2 pre-decoding getter was measured. Qualification
  excluded xml2 on invalid, query and Unicode batches.

### The original 90 open entries

[probe.R](probe.R) checks the exact same public calls in a fresh process.
Join its `records` by `(id, peer, field)` across postures. Controls
have no ID. The original `kind`, `states`, `right` and raw exceptions
remain intact. Eight rows for one input now have a presentation
explanation. The other 82 rows remain incomparable for established reasons.

- On the four FTP/HTTPS hosts ending in `%80` or `%A0`, both curl
  modes and httr2 raise during uppercasing of the URL in R. The active
  curl frame already contains the invalid octet in host and URL.
  Malformed IPv6 fails before that result exists. A valid UTF-8
  `%C2%A0` control returns. No public admission follows from these
  48 exceptions. Independently W domain decoding yields disallowed
  U+FFFD. RFC reg-name admits the triplets syntactically even though
  §3.2.2 restricts producers to UTF-8.
- For 34 httr2 serialization entries, 15 unchanged parsed objects
  fail in `curl_modify_url` before an output exists. Replacing only
  the hostname succeeds in every case. This establishes unsupported
  construction on this build. No substitute URL enters the comparison.
- For eight curl and httr2 fragment entries, the input to
  `normalize_field` is hex `254546` (`%EF`), the spelling preserved by
  W fragment state and RFC §§2.1, 3.5. The public field is byte `ef`.
  The lowercase control starts as `256566` and gives the same byte.
  Tracing and untraced calls must agree. Neither the builder nor the
  other curl mode establishes this intermediate value.

## Reproduce offline

Use CPython 3.15.3 and the recorded R 4.6.2 environment. Run from the
checkout root with fresh output paths in an existing scratch directory.
Use the study scripts from this checkout even after #28 lands. Export
the historical parser separately from the local object database. The
source digest guard intentionally rejects changed parser code. Do not
re-pin the measured exceptions to make a later parser pass.

```sh
mkdir "$scratch/base"
git archive --format=tar --output="$scratch/base.tar" 6ecc01357e881a14309970adf2574a565fc7a630 -- DESCRIPTION NAMESPACE R inst tests/testthat/helper-rfc3986-abnf.R
tar -xf "$scratch/base.tar" -C "$scratch/base"
study="$PWD/analysis/peer-standards"
Rscript --vanilla "$study/replay.R" "$scratch/base" "$scratch/facts.jsonl"
python3 -B "$study/ledger.py" plan "$scratch/plan.json"
Rscript --vanilla "$study/probe.R" "$scratch/plan.json" "$scratch/proof.json"
python3 -B "$study/ledger.py" write "$scratch/facts.jsonl" "$scratch/proof.json" "$scratch/ledger.jsonl.gz"
python3 -B "$study/ledger.py" check "$scratch/facts.jsonl" "$scratch/proof.json" "$scratch/ledger.jsonl.gz"
```

[replay.R](replay.R) verifies the loaded checkout, locale and relevant
versions, using digest 0.6.39 for SHA-256. It calls `safe_parse_urls`
and `serialize_url` separately and checks xml2 against the raw records.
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
versions, script hashes, comparison cases with source IDs, corrected
`external-json` references and literal spellings for yal-003 and
wptcf-030, qualification exclusions, and the 96
qualification inputs. One record per header case follows in order with
all eleven observations and review rows. The last line holds qualification
mismatches. To verify provenance with the original directories, run

```sh
python3 -B "$study/ledger.py" pack "$first" "$second" "$check" "$measured" "$scratch/copy.xz"
```

The two comparison manifests and every listed file must match their
SHA-256 pins. Supply the roster and measurement qualification directories
as `check` and `measured`. Their manifests, mismatches, dispositions
and build records must match separate pins. Compare the printed
decompressed SHA-256 with `PIN` in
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
  and with `decode=FALSE, params=FALSE` (`curl_encoded`), and xml2 above.
- Qualification uses the same R versions and parse functions. Its
  `curl` uses both options false. The repeated states qualify the task,
  without timing or re-running the qualification adapters here.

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
failures, 47 exact hrefs). Of 18 overlapping RFC rejection probes,
five carry historical policy departures and satisfy generic syntax.
Join the [original probes](../../inst/bench/rfc3986-probes.csv) by ID.
For `rfc-reject-c0-host`, `input_json` preserves U+0001 between a and b
in the host. The display column omits it. Reg-name excludes that control.
The ABNF referee from [the RFC audit](../../tools/oracle-audit-rfc3986.R)
checks only scheme-bearing inputs. Neither its URI production nor Ruby
decides relative references. All expectations above are derived before
comparison with peer outcomes.
