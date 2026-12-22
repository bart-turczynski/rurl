# Which R interfaces interpret URLs?

Static inventory for #24, retrieved 2026-12-22. **Ten offline peer interfaces**
expose enough components for a shared-field study. The evidence supports seven
engine families. No parser was run. Claims below describe source or documentation,
without testing conformance, correctness or speed.

## Peer choices

Use all ten for correctness when available. Start with absolute ASCII inputs
whose scheme, host, port and path have an unambiguous counterpart. Preserve
native missing values, errors, escapes and query representations separately.
An object with empty pieces alone cannot establish acceptance. Record the linked
library versions too. For timing, validate comparable results first, split scalar
calls from native vectors and report any R loop or extra work separately.

| Interface at CRAN version | Timing | Reason to retain separately |
| --- | --- | --- |
| curl 8.3.0 `curl_parse_url` | Scalar | libcurl normalizes. Default parameter parsing can replace query and decoding defaults on. |
| httr2 1.3.0 `url_parse` | Wrapper | Calls curl with its defaults and maps params into a query list. Count libcurl once. |
| httr 1.4.9 `parse_url` | Scalar | Independent R pattern split, separate params and query list. |
| urlparse 0.2.1 `url_parse` | Scalar | URLParser returns a list including parsed query. |
| urlparse 0.2.1 `url_parse_v2` | Vector | Same core, frame with href and rebuilt raw_query, no query list. |
| adaR 0.4.0 `ada_url_parse` | Vector | Ada. Use hostname, keep historical `decode = FALSE`. |
| urltools 1.7.3.1 `url_parse` | Vector | C++ split, domain field, query in `parameter`, no userinfo. |
| xml2 1.6.0 `url_parse` | Vector | libxml2. NULL parse skips row writes. Treat those rows as indeterminate. Successful zero port becomes NA. |
| XML 3.99-0.25 `parseURI` | Scalar | URI list, same libxml family. Malformed input behavior unknown. |
| nanonext 1.10.4 `parse_url` | Scalar | NNG. May supply default port. Malformed input behavior unknown. |

[Historical adapters](../../inst/bench/parser-disagreement.R) use rurl, curl
and optionally urltools and adaR. Keep those configurations for historical
replay. For current rurl distinguish the two standards and use the
[posture card](../../design/posture-card.md). Add the other interfaces as a
separate extension. XML and nanonext have namespace and help evidence only.
The local user library provided matching curl, httr, httr2 and xml2 metadata.
Report unavailable peers as gaps.

The [upstream urlparse commit](https://github.com/DyfanJones/urlparse/tree/62d5193b3a192979cddc133bb4504b1b7cb36f27)
also says 0.2.1. Its namespace and parser translation unit individually match
the corresponding CRAN mirror bytes. Omit a duplicate run. The 0.1.0 namespace
exports only the first parser name, 0.2.0 and 0.2.1 export both. Older
implementations were not checked.

R 4.6.2 `tools::parse_URI_reference` can supplement correctness on shared fields.
It leaves authority whole, so omit it from full parser timing. Exclude builders,
codecs, I/O, pool operations and unconfirmed names. In httr, `handle_find` and
`handle_reset` reach `parse_url` via internal `handle_name` to derive a pool key.
In contrast, curl's `parse_headers` splits header lines. rvest re-exports
xml2's `url_absolute`. The rurl worktree aliases `serialise_url` to
`serialize_url`. [Curated rows](curated.tsv) identify the source for each check.

## Offline replay

From the repository root with R 4.6.2, use two fresh output directories.
The replay uses base and bundled R only. It reads no user library or raw files.

```sh
Rscript --vanilla analysis/peer-inventory/replay.R /tmp/inventory-a
Rscript --vanilla analysis/peer-inventory/replay.R /tmp/inventory-b
diff -qr /tmp/inventory-a /tmp/inventory-b
```

The two runs produced identical sorted tables. Each verifies the snapshot
SHA-256 and proves that dropping page 19 or the adaR export fails validation,
even when other evidence remains.

- `peers.tsv` contains the ten choices, fields, errors, decisions and evidence.
- `catalog.tsv` retains 12,974 observations, including 4,259 with
  `parse_hit = TRUE`. The key is source, package, version and symbol. The same
  interface can appear in several indexes. Only the exact curated evidence row
  carries its assessment. Read literally as UTF-8 TSV with quoting disabled.
- `coverage.tsv` lists all 26,154 CRAN packages, version, selected Imports and
  nonempty index matches. `unindexed.tsv` lists the 2,214 with none.
  `totals.tsv` reports overlapping counts. An index match can be an
  unversioned page or another build. Such matches cannot prove release coverage.

## How to audit the snapshot

[Sources](sources.tsv) gives retrieval URLs, saved byte counts and SHA-256 for
the study inputs. The collection ceiling was 100 requests, 100 MiB transfer
and 150 MiB disk. Collection stopped after 99 single requests and 30,745,032
body bytes including exploratory queries. No package archives or live test URLs.
The compressed TSV is a filtered metadata projection, with one row per package
and source or sitemap page. `count` counts distinct indexed names in that row
before filtering, `hits` retains matching names separated by semicolons.
A dash marks no hits, no imports or no reference as applicable.

- One CRAN PACKAGES.gz, 26,169 rows. Collapse 15 repeated recommended entries
  with identical projected data. CRAN `ref` lists direct Imports of the nine
  peer packages or rurl. The 2,147 matches are leads. Imports alone cannot
  establish a call. httr and httr2 both import curl, yet their parsers differ.
- The [R-universe API](https://docs.r-universe.dev/browse/api.html) query in
  `metadata.gz` uses the cran namespace, one stream below its 40,000 limit,
  15,000 days, with exports, topic aliases, versions and commit IDs (`ref`).
  Of 3,001 records, 2,985 source records match CRAN names and 2,984 match
  versions. Keep these builds separate even on version equality.
- [rdrr sitemap](https://rdrr.io/sitemap.xml) pages 8 through 43 cover the
  observed contiguous help section, with no matching entries on adjacent
  pages 7 and 44. Page number is `ref`. The October 13 index supplied CRAN
  help slugs for 23,620 packages. These can be stale, escaped, internal,
  data or topic names. Pages outside this section were not exhaustively
  checked. Never impute the current CRAN version to a slug.
- R 4.6.2 supplied 14 base and 15 recommended packages. Supplement with
  268 local CRAN version matches. Read installed Rd aliases and explicit
  namespace exports where present, including their SHA-256 in `ref`.
  Patterns, generated bindings and undocumented helpers can escape this
  search. Use six selected CRAN tag namespaces, the urlparse archives and
  upstream, and rurl at 6ecc013 for separate evidence. Namespace `ref` is
  the file SHA-256. Package links and R-devel manuals are locators that can
  change. See the saved metadata for the observed versions.
- Fold ASCII case, dots, underscores, hyphens and spaces. Search substrings
  parse, split, URL, URI, resolve, extract and both spellings of normalize.
  Retain incidental matches such as sparse. Include four targeted names
  from [capture.R](capture.R) and the internal pool helper. Exclude names
  with no URL signal or reviewed evidence by rule. Other unreviewed URL
  hits remain unverified, including rdrr leads in fbRads and robotstxt.
  This search cannot establish absence or exhaust indirect and internal calls.

For an audit with the original local libraries, R 4.6.2, jsonlite 2.0.0 and
the separately saved files named in the manifest, run
`Rscript --vanilla analysis/peer-inventory/capture.R RAW_DIRECTORY REPO_ROOT`
at the recorded package source revision with this study present. This checks
input digests and writes `metadata.tsv.gz` in the raw directory. The changing
online indexes cannot be relied on to regenerate the December snapshot.
Replay needs only the committed files.
