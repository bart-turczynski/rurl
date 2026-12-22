"""Exact source rows, including aliases lost to first-wins deduplication."""
import csv
from collections import Counter
import hashlib
import json
from pathlib import Path
import re

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
JULY = ROOT / "analysis/disagreement"
BENCH = ROOT / "inst/bench/parser-disagreement.R"
FIX = ROOT / "tests/testthat/fixtures"
CONFORMANCE = FIX / "url-standard-conformance.csv"
EXTERNAL = FIX / "external-url-vectors.csv"
CONTROLS = {
    "bare": "example.com", "network": "//example.com/a",
    "bad-port": "http://example.com:xyz/", "bad-ip": "http://[x/",
    "opaque": "data:text/plain,a%2Fb", "empty-label": "http://é..example/",
    "credentials": "https://a%40b:p%3Aq@example.com:443/a%2Fb?x=%26&x=#f%23",
    "absent": "https://example.com/", "query": "https://example.com/?",
    "fragment": "https://example.com/#", "both": "https://example.com/?#",
    "empty": "",
}


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def read(path):
    with path.open(encoding="utf-8", newline="") as src:
        return list(csv.DictReader(src, strict=True))


def inputs():
    files = [BENCH, CONFORMANCE, EXTERNAL, *sorted(JULY.glob("*.csv")),
             JULY / "pairwise-divergences.R", JULY / "cross-language-rfc.py"]
    return {str(p.relative_to(ROOT)): digest(p.read_bytes()) for p in files}


def probes():
    # The 17 probe calls use only JSON-compatible R string literal escapes.
    block = BENCH.read_text(encoding="utf-8").split("axis_probes <- rbind(\n")[1]
    calls = re.findall(r"^  probe\((.*?)\),?$", block.split("\n)\n")[0], re.M | re.S)
    require(len(calls) == 17, "curated probe extraction changed")
    for args in calls:
        yield json.loads("[" + args + "]")


def corpus():
    sources, excluded, by_input = [], [], {}

    def add(source, key, value, ref="", axis=None, **extra):
        require("\0" not in value, "NUL cannot enter R")
        case = by_input.setdefault(value, dict(id=digest(value.encode()), input=value,
                                               base=None, sources=[]))
        code = f"{source}:{key}"
        case["sources"].append(code)
        sources.append(dict(source=code, id=case["id"], input=value, ref=ref, axis=axis, **extra))

    matrix = read(JULY / "disagreement-matrix.csv")
    require(len(matrix) == len({x["input"] for x in matrix}) == 336
            and len({x["axis"] for x in matrix}) == 28
            and sum(bool(x["divergent_components"]) for x in matrix) == 307,
            "July matrix changed")
    for i, row in enumerate(matrix, 1):
        add("july", i, row["input"], axis=row["axis"])
    for axis, value, ref in probes():
        add("probe", axis, value, ref, axis)
    for row in read(CONFORMANCE):
        add("conformance", row["id"], row["input"], row["source_reference"])
    for row in read(EXTERNAL):
        if row["runnable"] != "yes":
            excluded.append({k: row[k] for k in (
                "id", "runnable", "input_json", "source_reference", "notes")})
            continue
        key, value = row["id"], row["input"]
        require(value != "NA", key)
        ref, axis = row["source_reference"], "ext-" + row["source"]
        add("external", key, value, ref, axis)
        literal = json.loads(row["input_json"])
        if value != literal:
            add("external-json", key, literal, ref, axis, input_json=row["input_json"])
    for key, value in CONTROLS.items():
        add("control", key, value)
    cases = sorted(by_input.values(), key=lambda c: c["id"])
    require(len({x["source"] for x in sources}) == len(sources)
            and len({x["id"] for x in cases}) == len(cases), "duplicate ID")
    for case in cases:
        kinds = {s.split(":")[0] for s in case["sources"]}
        current = bool(kinds & {"probe", "conformance", "external"})
        case["population"] = (
            ("common" if current else "july-only") if "july" in kinds else
            ("current-only" if current else "supplement")
        )
    totals = dict(cases=len(cases), population=Counter(c["population"] for c in cases),
                  sources=Counter(x["source"].split(":")[0] for x in sources),
                  collisions=sum(len(c["sources"]) > 1 for c in cases),
                  excluded=Counter(x["runnable"] for x in excluded))
    return cases, sources, excluded, totals
