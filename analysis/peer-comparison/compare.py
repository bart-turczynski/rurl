"""Opt-in offline replay. Run with an absolute, new output directory."""
import gzip
import json
from pathlib import Path
import shutil
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from corpus import HERE, ROOT, corpus, digest, require
from history import bridge
from observe import PEERS, RURL, external, index, inventory, pairs, python_rows


def encode(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":")).encode("ascii") + b"\n"


def write_rows(path, rows):
    with gzip.GzipFile(filename=str(path), mode="xb", mtime=0) as out:
        for row in rows:
            out.write(encode(row))


def check_manifest(actual, expected):
    for k in actual.keys() | expected.keys():
        require(k in actual and k in expected and actual[k] == expected[k], f"drift: {k}")


def scripts():
    return {f.name: digest(f.read_bytes()) for f in HERE.iterdir()
            if f.suffix in (".py", ".mjs", ".R")}


def run(out):
    require(out.is_absolute() and not out.resolve().is_relative_to(HERE), "use scratch")
    pins = json.loads((HERE / "versions.json").read_bytes())
    check_manifest(inventory(), pins)
    out.mkdir()
    cases, sources, excluded, totals = corpus()
    payload = out / "cases.json"
    payload.write_bytes(encode(cases))
    write_rows(out / "sources.jsonl.gz", sources)
    write_rows(out / "exclusions.jsonl.gz", excluded)
    rows = list(python_rows(cases))
    for language in ("node", "R"):
        meta, result = external(language, payload)
        check_manifest(meta, pins[language])
        rows.extend(result)
    write_rows(out / "raw.jsonl.gz", rows)
    table = index(cases, rows)
    for key in table["default"]:
        a, b = (dict(table[p][key]) for p in RURL[:2])
        a.pop("parser")
        b.pop("parser")
        require(a == b, f"default != WHATWG {key}")
    write_rows(out / "observations.jsonl.gz", rows)
    totals.update(pairs={}, history={}, observations=len(rows), statuses={})
    for p, observations in table.items():
        statuses = {}
        for row in observations.values():
            label = row.get("parse_status", row["status"])
            statuses[label] = statuses.get(label, 0) + 1
        totals["statuses"][p] = statuses
    write_rows(out / "review.jsonl.gz", pairs(cases, table, totals["pairs"]))
    write_rows(out / "history.jsonl.gz", bridge(cases, table, totals["history"]))
    (out / "totals.json").write_bytes(encode(totals))
    manifest = dict(schema=1, pins=pins, loaded=str(ROOT), base=None,
                    programs=dict(python=sys.executable, node=shutil.which("node"),
                                  Rscript=shutil.which("Rscript")),
                    scripts=scripts(),
                    files={f.name: digest(f.read_bytes()) for f in out.iterdir()},
                    unavailable=["urlparse::url_parse", "urlparse::url_parse_v2",
                                 "adaR::ada_url_parse", "urltools::url_parse"],
                    rurl=RURL, peers=PEERS, coverage="incomplete", review=26)
    (out / "manifest.json").write_bytes(encode(manifest))
    print(len(cases), "cases", len(rows), "observations", totals["history"])
    print("Incomplete R coverage. Review queue:", out / "review.jsonl.gz")


if __name__ == "__main__":
    require(len(sys.argv) == 2, "usage: compare.py /absolute/new/scratch")
    run(Path(sys.argv[1]))
