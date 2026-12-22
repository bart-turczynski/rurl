# Offline R peer timing

This opt-in study asks how much work each interface takes to deliver the
same five columns on an ordered vector. It measures the cost to the R
caller, including each library's extra work. Nothing fetches a URL.
There is no speed threshold or production-frequency assumption.

## Inputs and task

The [urlparse example](https://github.com/DyfanJones/urlparse/blob/d5baf7198df9adc1eaff782b6ff3d6bcb9308caa/README.md#benchmark)
uses one URL and eleven URLs with one repeat. It combines native vectors
and scalar loops with equality checks disabled. We keep those sizes and
repeat count, replace the strings with synthetic HTTPS inputs and omit
credentials, empty paths and dot segments. We separate encoding, failure
and duplication. We have no verified historical image or software stack.

The generator in [cases.R](cases.R) uses seed 221227. Each row has an
occurrence ID, exact UTF-8 input, byte length, source host and expected
record. The manifest contains the entire mix. Counts below are per batch.

| Batch | Rows | Distinct URLs | Distinct source hosts | Bytes per URL | Use |
| --- | ---: | ---: | ---: | ---: | --- |
| scalar | 1 | 1 | 1 | 51 | One lookup |
| small | 11 | 10 | 10 | 46–51 | Small list with a repeat |
| unique | 1000 | 1000 | 1000 | 46–51 | New pages and hosts |
| repeat | 1000 | 10 | 10 | 46–51 | Repeated lookups |
| escaped | 32 | 32 | 32 | 527–532 | Long paths containing %2F |
| unicode | 32 | 32 | 32 | 48–54 | International host and path |
| query | 32 | 32 | 32 | 48–53 | Unicode in a query |
| invalid | 32 | 32 | 32 | 52 | Reject port 70000 |

The large batches each contain 48,500 bytes. Every API receives the same
vector in the same order, without a base. The equal task returns five
character columns in input order. They are status (ok or reject), scheme,
ASCII host, decimal port (NA if absent), and escaped path with initial
slash. A rejected row has four NA components. We construct expected values
before parsing, including literal A-label and UTF-8 escape mappings and the
out-of-range port rule. Each supported batch runs after a reset and again warmed.
One differing component removes that entire API/batch from both states
and every lane. Losing rurl or all peers removes the batch. Unexpected
errors, warnings and shape changes stop the run. Timed outputs and
allocation probes are checked again outside the timer. Each run writes
dispositions.csv for every loaded API and batch. Join mismatches.csv to
manifest.csv on occurrence ID for #26. Skipped calls supply no evidence.

## Interfaces and qualification

The 2026-12-22 roster from #24 selects full offline parsers. Builders,
codecs, single-component helpers, I/O and private functions are outside
this task. These synthetic occurrence IDs have no shared #25 fixture
dependency. The following observations apply only to the pinned builds and
inputs. They make no general conformance claim.

- rurl 3.1.0.9000 uses vector `safe_parse_urls(profile = "whatwg")`, with
  required scheme, general admission, no base or inference, and record
  host/path. It also computes PSL/domain information and a cleaning
  projection. We read components directly. All rows qualified.
- httr 1.4.9 `parse_url` splits by regex and parses query parameters.
  We restore the initial slash removed after the authority. Its returned
  record for port 70000 fails the reject task. The Unicode host and path
  also differ.
- curl 8.3.0 `curl_parse_url(decode = FALSE, params = FALSE)` retains
  encoded fields and skips parameter splitting. The Unicode host differs.
  httr2 1.3.0 `url_parse` wraps the same libcurl with default decoding and
  query mapping. It differs on the Unicode host and path, and decodes
  escaped slashes. Only the pinned libcurl port error counts as rejection.
  The international host batch has no eligible peer. Unicode query
  processing is extra work outside the five fields.
- xml2 1.6.0 `url_parse` uses libxml2's `xmlParseURI` on a vector and
  also returns user, query and fragment. A failed parse can leave fields
  unwritten, including port. We skip the malformed and both raw Unicode
  batches before calling it. On generated ASCII successes we require
  nonempty scheme, server and path on every row before reading port or
  assigning ok. Server maps to host. Port zero maps to NA in this API,
  so the inputs use only absent ports and 8080 here. The four ordinary
  batches qualify. Decoding %2F excludes the escaped batch.
- Missing locally are urlparse 0.2.1 `url_parse` (scalar) and
  `url_parse_v2` (vector, same engine), urltools 1.7.3.1 `url_parse`
  (vector splitter), adaR 0.4.0 `ada_url_parse` (vector Ada), XML
  3.99-0.25 `parseURI` (scalar, also libxml) and nanonext 1.10.4
  `parse_url` (scalar NNG with default ports). Their outputs and rejection
  behavior remain unmeasured. Adding them needs new adapters and fresh
  qualification. The urlparse development snapshot in #24 duplicates
  the release parser. R's `tools::parse_URI_reference` omits separate
  host and port fields. No installs or cross-language timing.

## Replay

From the repository root on the recorded macOS build, set `OUT` to an
existing empty absolute scratch directory. Run each line separately with
one process and no other benchmark, gate or heavy job. The first line is
the untimed check. Reserve a quiet machine for the final two sessions.
Use a fresh directory for a new experiment.

```sh
Rscript --vanilla analysis/peer-timing/run.R check "$OUT"
Rscript --vanilla analysis/peer-timing/run.R pilot "$OUT"
Rscript --vanilla analysis/peer-timing/run.R first "$OUT"
Rscript --vanilla analysis/peer-timing/run.R second "$OUT"
Rscript --vanilla analysis/peer-timing/run.R report "$OUT"
```

[measure.R](measure.R) checks the source fingerprint of main
`6ecc01357e881a14309970adf2574a565fc7a630`, loads this checkout via
pkgload, and checks R 4.6.2, UTF-8, package versions, bundled PSL, fallback
punycoder, libcurl 8.14.1-DEV and libxml2 2.14.4 as reported by xml2's
internal version helper. The comparison includes source loading
effects on compiled code quality. Startup and loading are outside timing.
See each run's build.txt for paths, native dependencies, CPU, OS, locale
and cache settings. Run only on trusted local dependencies. Keep output
under 60 MiB and stop at ten minutes total. R elapsed limits of 45 seconds
for the three-row-per-batch pilot and 240 per full session are cooperative.
Each full session has at most 384 observations. Interrupted runs have no
usable report.

Each sample starts with rurl's three caches cleared. Reset means cold
rurl memoization only. The warmed state adds one identical untimed call.
We record the full-parse entry count just before timing. The PSL, peer,
OS and runtime caches remain in their session state. Startup and first
ever calls are outside the comparison. Each block reverses API order on
alternate repetitions and the second session reverses the first. The
equal lane includes loops, mapping and element materialization. Both
diagnostic lanes measure adapters. `native_adapter` makes one API call.
rurl and xml2 take vectors directly without a handler. For one URL the
scalar adapters wrap the result in a list. For longer inputs they run
in `loop_adapter` using lapply. Both lanes include a tryCatch handler on
each scalar call, including successful calls, and curl's option wrapper
when timing curl. These timings include different
overheads and outputs, so we compute no ratios for them.

Raw samples.csv has one elapsed wall observation per call or batch
(Sys.time), four repetitions per equal task and two per diagnostic in each
state and session. No GC or outlier filtering. We difference verbose GC
counters around the call, subtracting the forced ending full collection.
Zero across all counters means no collection. Level 0 collects the youngest
generation, 1 the two youngest and 2 all three. A bench beeswarm's level
denotes the highest collection in the iteration. [bench](https://bench.r-lib.org/reference/mark.html)
normally filters GC iterations when possible. This study uses base R.
A separate Rprofmem pass per cell per session sums recorded allocation
sizes, using threshold 0 on small batches and 4096 bytes on large batches
to limit trace size. This omits page markers, smaller allocations under
the threshold and unseen native allocations. Zero recorded bytes cannot
establish zero allocation or peak memory.

[report.R](report.R) rebuilds inventory.csv, stats.csv and ratios.csv from
the two raw run.rds files. It checks matching builds, manifest, exclusions,
distinct processes and complete schedules. Stats give medians, IQR,
throughput from median batch time, GC totals and median profiled bytes.
For each equal task we pair peer seconds divided by rurl seconds within
session, state, batch and repetition. The eight ratios give a median, IQR,
observed range and both session medians. These describe variability only.
Flag noise when IQR exceeds 25% of the median or session medians differ
by a factor above 1.25. Two independent sessions leave every cell
underpowered. Treat even stable ratios as inconclusive.
