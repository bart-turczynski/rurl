# Six additional R interfaces (#25)

Schema 3 extends the [schema 2 study](../README.md) at the measured
rurl revision `6ecc013`, before #28. Only the six new columns run here.
The parent manifest pins the original loaded path, options, punycoder
profile, native dependencies, Python and Node. Its cases, sources and
exclusions carry forward unchanged, including 336 common cases across
28 axes and 56 additional inputs. No URL fetches, base, timings or votes.

## Offline replay

Use two saved schema 2 exports with manifest SHA-256
`324aed09b35770656b254d87d0032b35df9dd6e1ac513527f81c84c8bf67a9c4`.
Use CPython 3.15.3 and the private library of seven unpacked CRAN
Sonoma arm64 R 4.6 binaries in [pins.json](pins.json). Archive hashes
identify the original tgz files. The runner verifies the SHA-256 of
each sorted JSON map of relative filenames to file hashes, including
the DLL and debug symbols. Preserve those files when extracting.
Only this library and bundled R are on the search path. The adapter
checks loaded namespaces and DLL locations. Runtime pins in order are
R version, platform, locale, Darwin release, XML-reported libxml version,
NNG and TLS. The measured Rscript is /usr/local/bin/Rscript.

From this directory, set FIRST and SECOND to the saved export directories,
LIB to the private library and WORK to existing external scratch. Use
absolute paths. Both output directories must be new.

```sh
python3 -IB extend.py "$FIRST" "$LIB" "$WORK/a"
python3 -IB extend.py "$SECOND" "$LIB" "$WORK/b"
python3 -IB check.py "$FIRST" "$WORK/a" "$WORK/b"
```

Measured manifest SHA-256
`4eed58db6df6d1a533d7a46cc786087cae9b09e5f2f78366968645d12349925a`.
The check requires identical manifests and hashes every output. It
allows relocation of the private library across reproductions by
omitting only its path from a separate fixed digest. Preserve both
exports for #26. A missing export or binary leaves replay incomplete.

## Native results

Every call takes one string, including vector interfaces. Typed hex
transport retains empty strings, NA, duplicate query keys and invalid
UTF-8 bytes. The echoed input must match in order. A nonempty component
other than port or href witnesses a record. Empty-only results remain
indeterminate with raw fields intact. Empty output strings describe the
getter and cannot establish delimiter presence. NA and sentinel ports
are unavailable. Combined credentials stay raw. Only Ada supplies a
comparable serialization here.

| Peer | Returned | Rejected | Indeterminate |
|---|---:|---:|---:|
| urlparse | 389 | 0 | 3 |
| urlparse_v2 | 389 | 0 | 3 |
| adaR | 166 | 226 | 0 |
| urltools | 387 | 0 | 5 |
| XML | 263 | 126 | 3 |
| nanonext | 343 | 49 | 0 |

- urlparse 0.2.1 `url_parse` and `url_parse_v2` share URLParser.
  Compare decoded path and rebuilt raw_query. Keep raw_path separately
  (it can be empty for an ordinary path). The list exposes ordered query
  pairs. The frame's href echoed all 392 inputs. On the credentials
  control both paths read /a/b and raw_path reads /a%2Fb.
- adaR 0.4.0 `ada_url_parse(decode = FALSE)` follows the July call.
  Missing protocol with all structural fields NA signals failure even
  with echoed href. Apply the Node getter mapping, including hostname,
  stripping only protocol colon and search/hash prefixes. Node shares
  Ada lineage. The binary pins the embedded engine, whose separate
  revision was unavailable.
- urltools 1.7.3.1 `url_parse` supplies domain and parameter as host
  and query. Keep slashless paths and missing fields. No credentials.
- XML 3.99-0.25 `parseURI` links system libxml2, sharing the xml2
  family. XML reports 2.09.13. Map server to host. The wrapper maps
  zero port to NA. The credentials control returns decoded path,
  query, fragment and combined user. Four host cells and one fragment
  contain non-UTF-8 bytes. Explicit “cannot parse URI” errors reject.
- nanonext 1.10.4 `parse_url` reports NNG 1.12.3 and Mbed TLS 3.6.5.
  Map hostname to host. Keep userinfo whole and supplied ports
  (http://e returns 80). Code 3 “Invalid argument” is a call rejection.
  Neither error category establishes a standards violation.

No warnings occurred. Unexpected throws, malformed records, version or
transport drift halt export. The check drops an ID, injects adapter
failure, changes %2F to / in transit and verifies the retained Ada
escape. It also checks a real throwing XML row between two returns.

## Reconciliation

Both runs preserve all 4,312 prior observations and 18,018 review
rows as prefixes. The six peers add 2,352 observations, 20,737
differences and 12,322 incomparable cells across four rurl postures.
The combined 6,664 observations yield 34,589 differences and 16,488
incomparable cells. Route all 51,077 keys (id, posture, peer, field)
to #26. Field denominators are in totals.json. Status is scored first,
components only on joint returns.

The historical bridge retains the [Python and curl stages](../README.md)
and replaces the held adaR column. On 336 common inputs, updating adaR
from 0.3.5 to 0.4.0 changes no July difference sets (2/336). Updating
rurl under the historical policy gives 4/336. The dotted scheme
admission difference disappears, the A-label difference remains and
three Unicode host presentations differ. With blank coercion, slash
insertion and path encoding removed, 113/336 differ (100 port alone,
13 port and host). On all 392 inputs Ada and WHATWG agree on admission
and all 166 returned serializations. Getter presentation still differs.
Individual dependency and code causes remain unresolved.
