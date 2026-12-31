# Clean URLs against the help and against other tools

Compares `get_clean_url()` with an independent reading of its help pages, and with six tools that clean URLs. The main question: does
cleaning join two different pages, or change the host, in a way that the help doesn't announce? The results are on the ticket, #158.
The URLs are made up, and nothing sends a request to one.

- [RULES.md](RULES.md): what a clean URL should be, with the source of each rule. Written before the first run; later changes are listed there.
- `judge.mjs`, `psl.mjs`: the rules as code. They share nothing with rurl. Where the help is silent, the judge returns every reading.
- `selftest.mjs`: wrong answers that the judge must notice.
- `recheck.mjs`: looks at recorded answers for what the known gaps of the judge could hide.
- `generate.mjs`, `compare.mjs`, `run/rurl.R`: make the cases, let rurl answer, judge the answers.
- `plant.sh`, `run/plant.R`, `damage.mjs`: plant faults in rurl and damage its answers, to see that the comparison notices.
- `setup.sh`, `lock/`, `tools*`, `run/`: the other tools, with versions and checksums.

## Run it

The judge needs Node 26 (its `URL` follows the WHATWG standard). `LIBRARY` is a folder of R packages with the rurl to test.

```sh
node generate.mjs OUT/hand 1 hand 0 1        # or pairs, triples; seed, part and number of parts; RFC=1 in front for RFC 3986
Rscript run/rurl.R LIBRARY OUT/hand OUT/hand.jsonl
node compare.mjs OUT/hand OUT/hand.jsonl OUT/hand.jsonl.psl OUT/hand.json
bash plant.sh "$(command -v node)" LIBRARY OUT/plant OUT/hand
bash setup.sh TOOLS && bash tools-run.sh "$PWD/TOOLS" LIBRARY OUT/tools 1     # Linux x86-64, Python 3.12
```

`compare.mjs` ends with status 1 while a row differs. It sorts the rows of known causes together, but still counts them.
"Undecided" means that the help is silent and rurl gave one of the possible readings. A missing or failed answer counts as failed.

## The runs of #158

On 31 December 2026, on `main` at b7549c72, with pslr 1.2.2, punycoder 1.3.0 and raddr 0.1.2. The counts are on the ticket.

| Run | `generate.mjs OUT` and then | Rows |
|---|---|---:|
| by hand | `1 hand` | 127,116 |
| pairs | `1 pairs` | 151,844 |
| triples | `1 triples` | 645,030 |
| pairs, more URLs | `77 pairs 0 1 150` | 379,595 |
| RFC 3986, by hand | `11 hand`, with `RFC=1` | 119,679 |
| RFC 3986, pairs | `11 pairs 0 1 60`, with `RFC=1` | 130,724 |
| RFC 3986, triples | `11 triples 0 3 40`, with `RFC=1` | 113,225 |

The script still writes the same cases, but for the first run: it has ten URLs with a port on http more now. The planted faults ran on those,
and rurl without a fault had no row there without a known cause. `tools-run.sh` ran with seed 5.

`recheck.mjs` found nothing hidden. The rows it lists under `hosts` are `tel:123` and `example.com:8080` under RFC 3986 (#163), and
URLs without `//`, whose host the script itself doesn't read.
