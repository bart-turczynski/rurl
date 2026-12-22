# Six more R interfaces on the frozen inputs

The [schema 3 comparison](../peer-comparison/six/README.md) adds 2,352
observations to the 4,312 in [schema 2](README.md). All 392 inputs,
their null bases and the measured rurl revision `6ecc013` stay fixed.
The 33,059 additional review rows comprise 20,737 differences and
12,322 incomparable measurements. Across both waves the source queue
contains 34,589 differences and 16,488 incomparable measurements.
The original eight fragment probes move from incomparable to presentation
at adjudication. Qualification stays separate.

| Study | rurl | Peer | Neither | Presentation | Unspecified | Incomparable | Dependent | Unresolved | Total |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Comparison | 15198 | 10 | 19 | 19126 | 244 | 16480 | 0 | 0 | 51077 |
| Qualification | 512 | 0 | 0 | 0 | 0 | 0 | 256 | 0 | 768 |

Each verdict concerns one requested field. The [parent derivations](README.md)
supply the dated clauses, state transitions and ABNF behind the trace
on each row. The same bytes and postures reuse the same independent
targets. No peer supplies the target. An indeterminate result leaves
admission unmeasured, even if rurl also has no components.

## What changed on main

The two RFC syntax hosts in [#28](https://gitlab.com/bart-turczynski/rurl/-/issues/28)
account for nine more comparisons, 17 including schema 2.
On `https://%43%7C/` both urlparse calls preserve the source host.
XML emits `C|`, outside reg-name. urltools and nanonext give `%43%7c`,
equivalent but with folded hex case. On `https://n.pr%2ee.gg` both
urlparse calls, urltools and nanonext preserve the source. XML shares the original
rurl spelling, so there is no XML difference on that host.
[RFC 3986 §3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)
admits the triplets. [§6.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2)
places decoding unreserved characters and folding hex case in normalization.

The fix landed in !326 at `3081a39`. The two syntax hosts now match
exactly. All other replayed facts and every serialization across the
1,568 comparison and 96 qualification records stayed unchanged.
The reduced syntax calls on `https://%61/` and `https://%2f/` now
return `%61` and `%2f` instead of `a` and `%2F`. The literal `https://a/`
control stays `a`. The three normalized file hosts described in the
parent report add nine neither rows. XML supplies a decoded pipe or
colon. urltools and nanonext lowercase hex digits. None supplies the
exact normalized reg-name. Normalized serialization remains correct.
No new rurl defect emerged. The development fallback IDNA run leaves
[#1](https://gitlab.com/bart-turczynski/rurl/-/issues/1) on hold.

## From calls to fields

[six-replay.R](six-replay.R) repeats every scalar call against the
archived raw result, including errors, NA, duplicate query keys and
invalid bytes. [six.py](six.py) reconstructs the fields and review keys
independently. The 14 records with no component witness outside port
and href yield 56 incomparable statuses. Two urltools returns have
only a port. A missing value or sentinel supplies no evidence of absence.
Blank getters for absent or empty targets count as presentation.
Where RFC §3.2.1 gives a single userinfo, the split stays unspecified
even for blank credentials.

- urlparse 0.2.1 `url_parse` and `url_parse_v2` return decoded path
  and rebuilt raw_query. For `/a%2Fb?qux` the fields give `/a/b` and
  `qux=`. Compare those spellings as returned. The v2 href echoes
  the input and supplies no serialization.
- adaR 0.4.0 `ada_url_parse(decode = FALSE)` exposes hostname separately
  from host with port. Remove the protocol colon and one search or hash
  delimiter. Missing protocol with all other components missing signals
  rejection. Only a successful href measures serialization. For
  `http://münchen.de/` hostname stays Unicode and href uses the A-label.
- urltools 1.7.3.1 `url_parse` gives domain and parameter. Keep its
  slashless path. No separate credentials or serializer.
- XML 3.99-0.25 `parseURI` gives server, combined user and a decoded
  path. NA and negative ports are unavailable. A cannot-parse-URI error
  rejects. Invalid host or fragment bytes stay in raw evidence.
- nanonext 1.10.4 `parse_url` supplies hostname and combined userinfo.
  Keep supplied ports including implicit 80. Code 3 Invalid argument
  rejects. Neither XML nor nanonext supplies a separate serializer.

## Reproduce offline

Follow [the original replay](README.md#reproduce-offline) for
`study`, `scratch`, historical facts and proof. Set `main` to a
checkout or equivalent parser export of `3081a39` and `LIB` to the
verified private #25 library. The main mode pins its own source digest.
Use new output paths.

```sh
Rscript --vanilla "$study/replay.R" "$main" "$scratch/main.jsonl" 3081a39
Rscript --vanilla "$study/six-replay.R" "$LIB"
python3 -B "$study/six.py" write "$scratch/facts.jsonl" "$scratch/main.jsonl" "$scratch/proof.json" "$scratch/all.jsonl.gz"
python3 -B "$study/six.py" check "$scratch/facts.jsonl" "$scratch/main.jsonl" "$scratch/proof.json" "$scratch/all.jsonl.gz"
```

The canonical uncompressed ledger starts with the original 18,786
rows, SHA-256 `322f8e0e8ac8d71a7126b5d996773bb2cb282877f5ceca75232025475e36038c`.
All 51,845 rows hash to
`54e90b5c09f32b0eded539dbff27e906e9a49cab1e2faf07e2ff0c508e276c72`.
Join the added rows by id to the parent cases and by id and peer to
[six.jsonl.xz](six.jsonl.xz), whose first line records versions, script
hashes and the measured manifest SHA-256
`4eed58db6df6d1a533d7a46cc786087cae9b09e5f2f78366968645d12349925a`.
The remaining lines retain the six observations and review cells per
input. To verify both complete #25 exports and reconstruct this archive,
use the WORK directory from the [schema 3 replay](../peer-comparison/six/README.md#offline-replay).
Only the private library path
may relocate between reproductions. Both runs must match each other.

```sh
python3 -B "$study/six.py" pack "$WORK/a" "$WORK/b" "$scratch/six-copy.xz"
```
