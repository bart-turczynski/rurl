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
| scalar | 20 (20) | 4,460 | 1,460 | 5,390 | 5,150 |
| unique_250 | 250 (250) | 157 | 19.4 | 170 | 103 |
| unique_1000 | 1,000 (1,000) | 151 | 14.6 | 164 | 92 |
| unique_4000 | 4,000 (4,000) | 175 | 13.8 | 162 | not run |
| hosts_1000 (20 hosts) | 1,000 (1,000) | 144 | 14.3 | 149 | 91 |
| repeat_1000 | 1,000 (25) | 8.4 | 2.3 | 144 | 28 |
| unicode_500 | 500 (500) | 140 | 17.9 | 144 | 110 |
| malformed_500 (all rejected) | 500 (500) | 82 | 12.7 | 87 | 58 |
| long_100 (3.7 KB each) | 100 (100) | 736 | 104 | 916 | 1,160 |
| dots_500 (`/./` and `/../`) | 500 (500) | 875 | 375 | 885 | not run |
| general_500 (non-special schemes) | 500 (500) | 175 | 83.5 | 169 | not run |
| mixed_1000 (ten URL shapes) | 1,000 (1,000) | 261 | 76.3 | 261 | 415 |
| corpus (test fixture) | 119 (117) | 199 | 59.1 | 217 | 287 |

The Serialize column is the cold sample of `serialize_url(standard =
"whatwg")`; warm is the same within noise in every batch. The RFC 3986
normalized form costs 270 per row on `unique_1000`. The first call of a session
adds the suffix-list load and compilation. The report prints it separately.

Memory on `unique_1000`:

| Operation | Allocated, MB | Heap rise, MB |
| --- | ---: | ---: |
| Parse, cold | 25.7 | 53 |
| Parse, warm | 4.0 | 13 |
| Serialize, WHATWG | 28.7 | 57 |
| Serialize, RFC 3986 normalized | 55.4 | 54 |
| Five accessors, warm | 28.6 | 56 |

Parse and serialize time and allocation grow roughly in step with the number of
rows from 250 to 4,000. Cold parsing costs 4.6 times as much for four times the
rows between 1,000 and 4,000.

Ratios paired within session and iteration, median and range:

| Comparison | Ratio |
| --- | ---: |
| Cold parse, 1,000 distinct against 25 distinct | 18.5 (17.2–20.1) |
| Cold parse against warm parse, `unique_1000` | 10.7 (9.8–11.8) |
| Serialize, 1,000 distinct against 25 distinct | 1.1 (0.8–1.2) |
| Serialize against deduplicate-then-serialize, `repeat_1000` | 16.0 (10.9–21.7) |
| Deduplicate-then-serialize against serialize, `unique_1000` | 0.98 (0.90–1.04) |
| Five presentation profiles against one parse, cold, `unique_1000` | 1.4 (1.3–1.6) |

The first and third rows show that the benchmark tells duplicate-heavy input
from distinct input: `safe_parse_urls()` deduplicates and `serialize_url()`
does not. The last row shows that different presentation profiles still share
one cached parse.

## Where the time goes

The sizes come from the batches above. The causes come from reading the code and
from one sampling profile (`Rprof()`) per case on the same build, so the shares
are rough.

- **Dot segments are removed slowly, and again on every warm call.** A URL
  with `/./` and `/../` costs 26 times a plain one warm and 6 times cold.
  `._remove_dot_segments_whatwg()` works one URL at a time and tries up to eight
  regular expressions per path segment. A cold parse runs it in both stages, a
  warm one in Stage B. In `mixed_1000`, a tenth of the rows have dot segments
  and account for about half of the warm time.
- **Serialization repeats the parse.** About 80% of `serialize_url()` is
  `._parse_stage_a_vec()`, run without the parse cache. That is why warm equals
  cold and duplicates cost full price.
- **`get_query()` decodes every row.** A warm call takes 21 ms on
  `repeat_1000`, where a whole warm parse takes 2 ms. About 90% of it decodes
  the same 25 strings again. On distinct URLs decoding is about half.
- **A warm parse of a non-special URL parses again.** Stage B calls
  `.general_parse_vec()`, about 80% of a warm `general_500` parse, nearly all
  of it in a loop that takes one opaque URL at a time. A warm row costs 5.7
  times a warm HTTPS row.
- **Each call has a fixed cost of about 1.4 ms** even on a cache hit, a visible
  part of it building the result data frame. It dominates one-URL loops and
  disappears in vector calls.

## Candidates for the next scope decision

None is approved. The first three are small, local and independent of each
other. The batches do not say how common each input is, so the order weighs the
size of the effect against the size of the change.

1. **Deduplicate inside `serialize_url()`** (B2 in the
   [design](prd/portable-url-spec.md)). About 16 times faster at 40 copies per
   URL, with no measurable cost on distinct input.
2. **Make dot-segment removal cheap.** Not in the design's list. It is the
   largest cost per URL found here and slows parsing and serializing alike, but
   only for URLs that have dot segments. The WHATWG and RFC 3986 rules it
   implements must not move.
3. **Decode each distinct query once in `get_query()`.** Not in the design's
   list. It helps lists with repeated queries, not distinct ones.
4. **Keep the general parser's facts through Stage A** (B3), so that Stage B
   stops parsing non-special URLs again. It gains almost nothing for plain
   HTTPS lists.
5. **Let the serializer use recorded state** (B4). It could remove most of the
   80% above when the same URLs were already parsed, but it is the largest
   change and depends on B3.

Domain enrichment (B5) looks weak as a speed project: suffix-list work is about
7% of a cold parse of `unique_1000`. The design's other hypotheses, twice as
fast cold parsing and 30–50% less allocation, are neither supported nor refuted
here, since no optimized build was measured.

The design's microbenchmark (duplicate-heavy serialization, 611 against 17 ms)
showed 36 times and did not record its duplicate rate. This one shows 16 on
other input, so quote neither as a general speedup.

## How far to trust it

- **Noise.** Two interleaved sets of three sessions on the same build gave
  paired median ratios of 0.97–1.05 in all cells. Treat a median difference
  under 10% as noise. Single samples stray much further, up to 3.6 times, so
  never judge by one.
- **Conditions.** An Apple M1 laptop on battery, load average 2.7–4.1 from
  other programs, with the machine's heavy-job slot held. R 4.6.2, C.UTF-8,
  pslr 1.2.2.9000, punycoder 1.3.0.9000 with its fallback IDNA backend.
  Another machine, or punycoder built with libidn2, can give other numbers.
- **Garbage collection is undercounted.** It took at most about 9% of the time
  in any cell, but a full collection runs before each sample, outside the
  clock. In ordinary use a call also pays for garbage left by earlier ones.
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
stops, so the run ends on a reset that did not reset, a warm sample that was not
primed, or a changed result. Before timing, cold, warm and cache-off output
must match, encoding marks included. `check` breaks each of these on purpose
and requires the stop. It also requires a doubled cold parse to read as slower,
which read as 1.6 to 2.6 times depending on the load.

`report` refuses to pool sessions from different builds or settings. `compare`
names every setting that differs, says when both sides are the same build, and
lists operations whose output changed.
