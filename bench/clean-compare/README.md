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

Both on 31 December 2026, with pslr 1.2.2, punycoder 1.3.0 and raddr 0.1.2: the first on `main` at b7549c72, the second at d5d7f53e, after
the changes that the first had led to. The counts of the first are on the ticket. These are the second's:

| Run | `generate.mjs OUT` and then | Rows | Agree | Help silent | Differs | Spelling | Joined as announced | Joined, help silent | Joined, unannounced |
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
| by hand | `1 hand` | 128,436 | 123,640 | 4,706 | 78 | 12 | 42,291 | 590 | 0 |
| pairs | `1 pairs` | 151,844 | 138,804 | 12,488 | 279 | 273 | 34,485 | 190 | 1 |
| triples | `1 triples` | 645,030 | 568,254 | 73,470 | 1,834 | 1,472 | 134,944 | 1,140 | 1 |
| pairs, more URLs | `77 pairs 0 1 150` | 379,595 | 347,060 | 31,173 | 808 | 554 | 90,528 | 527 | 0 |
| RFC 3986, by hand | `11 hand`, with `RFC=1` | 119,679 | 94,425 | 25,158 | 84 | 12 | 31,149 | 743 | 0 |
| RFC 3986, pairs | `11 pairs 0 1 60`, with `RFC=1` | 130,724 | 80,036 | 50,403 | 145 | 140 | 19,855 | 114 | 0 |
| RFC 3986, triples | `11 triples 0 3 40`, with `RFC=1` | 113,225 | 67,087 | 45,760 | 202 | 176 | 15,366 | 135 | 1 |

- Every row that differs or has another spelling belongs to #166, #168 or #169. Those tickets changed the help, and the judge still has the
  first run's rules there ([RULES.md](RULES.md), "Changed for the run on d5d7f53e"). The rows of #163, #164, #165 and #167 are gone.
- The three joins printed as unannounced are none: a host of #168 or a port of #169 meets a case on which the help is silent.
- Answers of the two runs compared one by one: 829 of 1,303,585 changed under WHATWG, all of them escaped letters under `case_handling`
  (#167), and 524 of 363,628 under RFC 3986, all of them of #160, #163, #164 and #165.
- The new rules, applied to the first run's answers, list the rows of #160, #163, #164, #165 and #167 again.
- The planted faults and the damaged answers ran on "by hand": all noticed.
- `recheck.mjs` found nothing hidden. The three rows it lists under `hosts` have no `//`, and the script doesn't read the host of such a URL.

The first run by hand had ten URLs with a port on http less, so 127,116 rows. `tools-run.sh` ran once, with seed 5: the other tools'
answers don't depend on rurl.

### Rules that changed between the two

| Ticket | Now right | Because |
|---|---|---|
| #163 | `example.com:8080` and `tel:123` with `"infer"` are a scheme and a path under RFC 3986, so `"web"` gives NA | the help of `missing_scheme`; RFC 3986, 3.1 |
| #164 | `"strip"` leaves the scheme on a URL without a host. `https://tel:123/a` and `tel:123/a` are one with `"strip"` and a port that stays | the help of `protocol_handling`; RFC 3986, 3 |
| #165 | no change: `"none"` keeps the `http://` of `//example.com/a` | the rule was the same, and rurl now follows it |
| #167 | `case_handling` changes a letter inside its escape: `/%41` is `/%61`. It says for which schemes the path changes | the help of `case_handling` |
| #160 | the scheme and the host of the answer are in their normal form for every scheme under RFC 3986 | RFC 3986, 6.2.2 |
| #153 | `"encode"` escapes what the URL Standard escapes, and leaves the escapes that are there | the help of `path_encoding` |

#161 is about `profile = "rfc-syntax"`, which isn't compared.
