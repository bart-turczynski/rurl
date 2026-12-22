# Offline parser comparison (#25)

Snapshot of main `6ecc01357e881a14309970adf2574a565fc7a630` after !325,
2026-12-22. No base, inference option, live requests, private inputs or
correctness ranking. [July](../disagreement/README.md) remains frozen.

## Replay

From the checkout root, with the recorded executables on PATH and two
unused absolute scratch paths (replace these examples), run serially.

```sh
python3 -I -B analysis/peer-comparison/compare.py /tmp/study-a
python3 -I -B analysis/peer-comparison/compare.py /tmp/study-b
python3 -I -B analysis/peer-comparison/check.py /tmp/study-a /tmp/study-b
```

[versions.json](versions.json) fixes the input and package SHA-256 digests,
postures, R 4.6.2, CPython 3.15.3, Node 26.15.1, locales and libraries
including libcurl 8.14.1-DEV, libxml2 2.14.4 and punycoder 1.3.0.9000 (Unicode 17,
fallback, relaxed WHATWG profile). Reproduce on that installation.
Drift stops the run. The package digest covers DESCRIPTION, NAMESPACE
and the R sources, allowing the study commit on top of the measured
revision. Rscript --vanilla loads the tree with pkgload, checks its
namespace path and development status, and reports the path in the run
manifest. No installs. A directory without a final manifest is unusable.
The check recomputes the live inventory, then compares file digests,
joins, denominators and reserved escapes.
Running it without arguments exercises only the fault controls.

## Scope and calls

- rurl 3.1.0.9000 uses `safe_parse_urls` and independently `serialize_url`
  per [posture card](../../design/posture-card.md). Compare defaults with
  explicit WHATWG, RFC syntax with source serialization, and RFC general
  normalization with normalized serialization. See the exact argument
  lists in the pins. Keep the parse record, never score clean_url.
- CPython `urllib.parse.urlsplit`, individual getters and `geturl()`.
  Split ValueError and getter ValueError are separate. Node `new URL(input)`
  uses Ada 4.1.1 and exposes href. No relative resolution.
- #24 installed roster includes httr 1.4.9 `parse_url` (R splitter),
  httr2 1.3.0 `url_parse` (curl wrapper), curl 8.3.0 `curl_parse_url`
  at defaults and again with `decode=FALSE, params=FALSE`. Preserve
  httr `build_url`, httr2 `url_build` and curl's returned url separately
  from parsing. A returned split counts as ok even without validation.
- xml2 1.6.0 `url_parse` runs on one input per call for row isolation.
  Pin its reported libxml2 version and the SHA-256 of the loaded binary
  (no separate libxml2 dylib in its link list). See the
  [wrapper source](https://github.com/cran/xml2/blob/1.6.0/src/xml2_url.cpp).
  When xmlParseURI returns NULL the wrapper skips every write. Require
  at least one nonempty character component before reading the integer
  port. All-blank text can also describe a successful empty reference.
  Keep such rows indeterminate with no raw fields or admission comparison.
  Unexpected exceptions stop scoring as adapter failures.
- **Incomplete coverage.** Six nominated interfaces are uninstalled.
  urlparse 0.2.1 `url_parse` and `url_parse_v2` share URLParser.
  #24 found identical parser source and exports in the DyfanJones
  development snapshot (62d5193), so omit the duplicate. Also unavailable
  are urltools 1.7.3.1 `url_parse`, adaR 0.4.0 `ada_url_parse`,
  XML 3.99-0.25 `parseURI` (libxml family) and nanonext 1.10.4
  `parse_url` (NNG). Malformed-input behavior remains unmeasured.
  Node shares Ada lineage and cannot substitute for adaR. July used
  adaR 0.3.5, urltools 1.7.3.1, curl 7.1.0 and rurl 2.8.0. July's
  Python version and complete Python output were not recorded.
- Exclude the optional R tools `parse_URI_reference` splitter because
  it leaves host and port together. Consumers, codecs, I/O and builders
  alone do not supply standalone parse records.

## Ledger for #26

All files use JSON, with gzip-compressed JSON Lines for row sets.
The run manifest gives schema, script and file hashes, versions and
loaded path. Case ID is SHA-256 of exact UTF-8 input bytes, with no
normalization. Inputs round-trip through an echo check in each adapter.

- `cases.json` is an array with input, null base, population and every
  source alias. Join `sources.jsonl.gz` on id for source IDs, axes and
  references. July IDs are 1-based matrix data rows. All 336 July cases
  (28 axes, 307 flagged in that five-way matrix) recur among the 17
  probes, 75 conformance rows and 325 runnable external rows. These add
  43 unique inputs. All 336 collisions retain their aliases. The 12
  controls add 11. Two more inputs preserve the distinct input_json line
  endings for yal-003 and wptcf-030 alongside the CSV forms. Their
  external-json rows retain the fixture axis and citation alongside
  the original input_json spelling. Total 392.
  `exclusions.jsonl.gz` lists all 71 external exclusions with fixture
  reasons (62 relative-resolution, 3 NUL, 6 marked no).
- `raw.jsonl.gz` contains adapter returns keyed by (id, parser).
  `observations.jsonl.gz` adds fields on success. R NA is tagged in raw.
  Projected null means the API returned no value (including omitted curl
  parts), empty string means a returned blank. Neither proves delimiter
  presence. For example, rurl's query and fragment can both be NA while
  serialization ends in `?#`. Node getters can return blanks for both
  absent and empty parts. Keep those differences. Strip only Node's
  protocol colon and search/hash prefixes, map getter names and render
  integer ports as decimal. Preserve paths, escape case, brackets and
  raw ordered query pairs including duplicate names. Map no serialization
  to unavailable. Build/getter errors and invalid byte strings (hex)
  remain separate. R warnings retain their parse_status or notes.
  Vector warnings appear in batch_notes with the 1-based inclusive
  case range. They apply to the call as a whole.
  For xml2, map server to host and keep the returned path and query.
  Blank strings can hide absent parts. Keep the combined userinfo only
  in raw.user. Separate user and password fields and serialization are
  unsupported. Keep NA (which also covers port zero) and negative sentinel
  ports in raw only, marking the projected port unavailable.
- `review.jsonl.gz` routes every current rurl–peer difference and
  incomparable observation to clause review. Unique key (id, posture,
  peer, field) joins to the two observations using posture and peer as
  parser names. Left is rurl. `totals.json` gives counts per pair and
  field. Status compares returns with rejections. Compare components and
  serialization only after two returns. Pairs versus query text, unavailable
  outputs and failed operations stay outside compared denominators. An
  unexpected adapter error stops scoring. Four %80/%A0 host inputs throw
  inside curl's R encoding step across both curl calls and httr2. These
  peer_error rows lack an admission result.
- `history.jsonl.gz` bridges July's three pair tables by ID and peer.
  Stages list differing fields, with changed marking transitions.
  published uses the original table. peer_update holds July rurl fixed
  and updates Python or curl. rurl_update then changes rurl. These stages
  reproduce July's four-field scoring including slash insertion, blank
  coercion, path encoding, bad-port sentinel and catching curl exceptions
  as errors. raw_core removes those scoring transforms and excludes peer
  exceptions. syntax_core additionally switches RFC posture. For adaR
  only the frozen peer is available. The old long table already applied
  presentation transforms. Pre-transform values cannot be recovered.

## Observations from two identical runs

The original 24 pairs excluding xml2 account for 3,920 observations,
11,642 differing fields and 754 incomparable entries. Schema 2 adds
one xml2 observation per case and four pairs. See `totals.json` under
`statuses.xml2` and `pairs` for their coverage. Defaults matched
explicit WHATWG throughout. Node and
WHATWG differed on 0/392 admissions and 0/166 returned serializations,
but 10/166 hostname presentations. Python had 28 split failures and 13
separate port getter exceptions. For `http://ex.com/a%2Fb`, curl's default
path was `/a/b` while its encoded view and Python kept `/a%2Fb`.

| July common cases | Published | Peer update | rurl update | Raw core | Syntax core |
|---|---:|---:|---:|---:|---:|
| RFC vs Python | 176/336 | 176/336 | 106/336 | 112/336 | 103/336 |
| RFC vs curl | 73/336 | 73/336 | 161/336 | 196/332 | 207/332 |
| WHATWG vs frozen adaR | 2/336 | held | 4/336 | unavailable | inapplicable |

Peer refresh changed no July field sets. Holding those peers and the
require/general policy fixed, 72 July RFC errors became returns and 13
returns became errors. The curl legacy count includes four exceptions
removed from raw_core. Against frozen adaR, the dotted scheme admission
difference disappeared and three Unicode host presentation differences
appeared. These are matched observations across versions. Attribution to
individual code or dependency changes remains open, as does clause review.
