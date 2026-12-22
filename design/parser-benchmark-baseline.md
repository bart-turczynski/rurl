# Parser benchmark baseline

What parsing and serializing cost in rurl on 2026-12-22, how far those numbers
can be trusted, and which costs look worth removing. Measured for
[rurl#20](https://gitlab.com/bart-turczynski/rurl/-/work_items/20) with
[`inst/bench/parse-bench.R`](../inst/bench/parse-bench.R), whose header holds
the commands. This is a dated snapshot: measure again before relying on it, and
compare builds with paired sessions, never against the table below. Comparisons
with other packages live in `analysis/peer-timing/`.

## Results

rurl at `15d149e` (3.1.0.9000), median of nine samples from three clean
sessions. Times are microseconds per row, so batches of different sizes can be
read together. `scalar` is twenty separate one-URL calls.

| Batch | Rows (distinct) | Parse cold | Parse warm | Serialize | Five accessors, warm |
| --- | ---: | ---: | ---: | ---: | ---: |
| scalar | 20 (20) | 4,460 | 1,410 | 5,330 | 5,220 |
| unique_250 | 250 (250) | 158 | 19.4 | 174 | 105 |
| unique_1000 | 1,000 (1,000) | 154 | 14.4 | 162 | 92 |
| unique_4000 | 4,000 (4,000) | 179 | 13.5 | 162 | not run |
| hosts_1000 (20 hosts) | 1,000 (1,000) | 144 | 14.2 | 149 | 92 |
| repeat_1000 | 1,000 (25) | 8.2 | 2.2 | 143 | 27 |
| unicode_500 | 500 (500) | 141 | 18.0 | 146 | 111 |
| malformed_500 | 500 (500) | 81 | 12.4 | 89 | 59 |
| long_100 (3.7 KB each) | 100 (100) | 735 | 106 | 926 | 1,210 |
| mixed_1000 (ten URL shapes) | 1,000 (1,000) | 245 | 79.6 | 257 | 402 |
| corpus (test fixture) | 119 (117) | 194 | 59.3 | 208 | 293 |

The Serialize column is the cold sample of `serialize_url(standard =
"whatwg")`; warm is the same within noise in every batch. The RFC 3986
normalized form costs 267 per row on `unique_1000` and 213 on `unicode_500`.
The first call of a session adds the suffix-list load and compilation. The
report prints it separately.

Memory on `unique_1000`:

| Operation | Allocated, MB | Heap rise, MB |
| --- | ---: | ---: |
| Parse, cold | 25.7 | 66 |
| Parse, warm | 4.0 | 13 |
| Serialize, WHATWG | 28.7 | 69 |
| Serialize, RFC 3986 normalized | 55.4 | 70 |
| Five accessors, warm | 28.6 | 72 |

Garbage collection took at most about 7% of the time in any cell. Parse and
serialize time and allocation grow in step with the number of rows from 250 to
4,000; cold parsing costs 4.4 times as much for four times the rows.

Ratios paired within session and iteration, median and range:

| Comparison | Ratio |
| --- | ---: |
| Cold parse, 1,000 distinct against 25 distinct | 19.1 (17.9–28.5) |
| Cold parse against warm parse, `unique_1000` | 10.8 (4.1–15.6) |
| Serialize, 1,000 distinct against 25 distinct | 1.1 (1.1–1.2) |
| Serialize against deduplicate-then-serialize, `repeat_1000` | 15.8 (13.8–16.4) |
| Deduplicate-then-serialize against serialize, `unique_1000` | 0.99 (0.91–1.09) |

The first and third rows show that the benchmark tells duplicate-heavy input
from distinct input: `safe_parse_urls()` deduplicates and `serialize_url()`
does not.

## Where the time goes

From one sampling profile (`Rprof()`) per case, on the same build. Shares are
rough.

- **Serialization repeats the parse.** About 80% of `serialize_url()` is
  `._parse_stage_a_vec()`, run without the parse cache. That is why warm equals
  cold and duplicates cost full price.
- **A warm parse of a non-special URL parses again.** Stage B calls
  `.general_parse_vec()`, about 38% of a warm `mixed_1000` parse, which reaches
  a one-row-at-a-time loop for opaque URLs. A warm row there costs 5.5 times
  what a warm HTTPS row does.
- **`get_query()` decodes every row.** On `repeat_1000` it takes 26 ms where
  the other four accessors take 2–3 ms each, and about 90% of that is decoding
  the same 25 strings again.
- **Each call has a fixed cost of about 1.4 ms** even on a cache hit, a visible
  part of it building the result data frame. It dominates one-URL loops and
  disappears in vector calls.

## Candidates for the next scope decision

None is approved. In the order the evidence supports:

1. **Deduplicate inside `serialize_url()`** (B2 in the
   [design](prd/portable-url-spec.md)). Up to 16 times faster at 40 copies per
   URL, no measurable cost on distinct input, and a small change.
2. **Decode each distinct query once in `get_query()`.** Not in the design's
   list. Small and local.
3. **Keep the general parser's facts through Stage A** (B3), so that Stage B
   stops parsing non-special URLs again. This gains most for mixed schemes and
   almost nothing for plain HTTPS lists.
4. **Let the serializer use recorded state** (B4). It could remove most of the
   80% above when the same URLs were already parsed, but it is the largest
   change and depends on B3.

Domain enrichment (B5) looks weak as a speed project: suffix-list work is about
7% of a cold parse on this input. The design's other hypotheses, twice as fast
cold parsing and 30–50% less allocation, are neither supported nor refuted
here, since no optimized build was measured.

The design's microbenchmark (duplicate-heavy serialization, 611 against 17 ms)
had 36 times; this one has 15.8 with a different duplicate rate and input, so
quote neither as a general speedup.

## How far to trust it

- **Noise.** Two interleaved sets of three sessions on the same build gave
  median ratios of 0.95–1.02 in all cells. Treat a median difference under 10%
  as noise. Single samples stray much further, up to 2.7 times, so never judge
  by one.
- **Conditions.** An Apple M1 laptop on battery, load average 2.7–3.9 from
  other programs, with the machine's heavy-job slot held. R 4.6.2, C.UTF-8,
  pslr 1.2.2.9000, punycoder 1.3.0.9000 with its fallback IDNA backend.
  Another machine, or punycoder built with libidn2, gives other numbers.
- **Cold means rurl's three caches are empty.** The suffix list, R's compiled
  code and operating-system caches stay warm, as in any session after its first
  call.
- **Inputs are synthetic**, except the test corpus. They separate effects and
  say nothing about how often each occurs in real data.
- **Allocated** sums R vectors over 128 bytes and misses small ones. **Heap
  rise** is the growth of R's heap maximum and includes garbage not yet
  collected, so it is an upper bound on what a call needs. Neither sees native
  memory.

## What the benchmark refuses to report

Each sample checks the cache before the clock starts and the output after it
stops, so the run ends on a reset that did not reset, a warm parse that was not
primed, or a changed result. Before timing, cold, warm and cache-off output
must match, encoding marks included. `check` breaks each of these on purpose
and requires the stop. It also requires a doubled cold parse to read as slower,
which read as 1.9 to 2.2 times.
