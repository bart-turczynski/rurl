# Clean URLs against the help and against other tools

Compares `get_clean_url()` with an independent reading of its help pages, and with six tools that clean URLs. The main question: does
cleaning join two different pages, or change the host, in a way that the help doesn't announce? The results are on the ticket, #158.
The URLs are made up, and nothing sends a request to one.

- [RULES.md](RULES.md): what a clean URL should be, with the source of each rule. Written before the first run; later changes are listed there.
- `judge.mjs`, `psl.mjs`: the rules as code. They share nothing with rurl. Where the help is silent, the judge returns every reading.
- `selftest.mjs`: wrong answers that the judge must notice.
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
