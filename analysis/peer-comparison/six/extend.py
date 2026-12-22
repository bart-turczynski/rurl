"""Replay six R peers against a verified, immutable schema-2 export."""
from collections import Counter
import gzip
import json
from pathlib import Path
import shutil
import subprocess
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
import observe
from compare import encode, scripts, write_rows
from corpus import JULY, ROOT, digest, require
from history import bridge

BASE = "324aed09b35770656b254d87d0032b35df9dd6e1ac513527f81c84c8bf67a9c4"
RSCRIPT = "/usr/local/bin/Rscript"
URL = "scheme user password host port path raw_path raw_query fragment"
SHAPES = {
    "urlparse": URL + " query",
    "urlparse_v2": URL + " href",
    "adaR": "href protocol username password host hostname port pathname search hash",
    "urltools": "scheme domain port path parameter fragment",
    "XML": "scheme authority server user path query fragment port",
    "nanonext": "scheme userinfo hostname port path query fragment",
}
NA = {"missing": "NA"}


def rows(path):
    with gzip.open(path) as f:
        yield from map(json.loads, f)


def verify(base):
    data = (base / "manifest.json").read_bytes()
    require(digest(data) == BASE, "wrong base")
    meta = json.loads(data)
    for name, pin in meta["files"].items():
        require(digest((base / name).read_bytes()) == pin, name)
    require(scripts() == meta["scripts"], "base code drift")
    for name, pin in meta["pins"]["inputs"].items():
        if (ROOT / name).parent == JULY and name.endswith(".csv"):
            require(digest((ROOT / name).read_bytes()) == pin, name)
    require(sys.version == meta["pins"]["python"]["version"], "Python drift")
    return meta


def cell(token):
    if token == "N":
        return NA
    if token.startswith("I"):
        return int(token[1:])
    require(token.startswith("S"), "cell tag")
    data = bytes.fromhex(token[1:])
    try:
        return data.decode()
    except UnicodeDecodeError:
        return {"bytes": data.hex()}


def unpack(line, case, peer):
    tokens = iter(line.split("\t"))
    require(next(tokens) == peer and cell(next(tokens)) == case["input"], "transport")
    row = dict(id=case["id"], parser=peer, input=case["input"],
               warnings=[cell(next(tokens)) for _ in range(int(next(tokens)))])
    status = next(tokens)
    if status == "error":
        error = cell(next(tokens))
        require(not list(tokens) and (
            (peer == "XML" and error.startswith("cannot parse URI ")) or
            (peer == "nanonext" and error == "3 | Invalid argument")), f"unexpected {peer} error")
        return dict(row, status="reject", error=error)
    require(status == "ok", "adapter failure")
    raw = {}
    for key in tokens:
        require(key not in raw, "duplicate key")
        if peer == "urlparse" and key == "query":
            raw[key] = [[cell(next(tokens)), cell(next(tokens))] for _ in range(int(next(tokens)))]
        else:
            raw[key] = cell(next(tokens))
    require(raw.keys() == set(SHAPES[peer].split()), peer)
    row.update(status="ok", raw=raw)
    if peer == "adaR" and raw["protocol"] == NA:
        require(all(v == NA for k, v in raw.items() if k != "href"), "partial Ada failure")
        row.update(status="reject", reason="missing_protocol")
    elif not any(v not in ("", NA, []) for k, v in raw.items() if k not in ("href", "port")):
        row.update(status="indeterminate", reason="no_nonempty_text")
    return row


def measure(cases, lib, pins):
    for p, pin in pins["packages"].items():
        root = lib / p
        files = {str(f.relative_to(root)): digest(f.read_bytes())
                 for f in root.rglob("*") if f.is_file()}
        require(digest(json.dumps(files, sort_keys=True).encode()) == pin["tree"], p)
    payload = "".join(c["input"].encode().hex() + "\n" for c in cases)
    run = subprocess.run([RSCRIPT, "--vanilla", HERE / "six.R", lib], input=payload.encode(),
                         stdout=subprocess.PIPE, check=True)
    lines = iter(run.stdout.decode("ascii").splitlines())
    versions = dict(next(lines).strip().split("\t") for _ in pins["packages"])
    require(versions == {p: v["version"] for p, v in pins["packages"].items()}, "versions")
    require(next(lines).strip().split("\t") == pins["runtime"], "runtime")
    result = [unpack(next(lines), c, p) for c in cases for p in SHAPES]
    require(not list(lines), "extra records")
    return result


def project(row):
    p, raw = row["parser"], row["raw"]
    if p == "adaR":
        return observe.project(dict(row, parser="node"))
    aliases = {
        "urlparse": {"query": "raw_query"}, "urlparse_v2": {"query": "raw_query"},
        "urltools": {"host": "domain", "query": "parameter"},
        "XML": {"host": "server"}, "nanonext": {"host": "hostname"},
    }[p]
    fields = {}
    for k in observe.FIELDS:
        src = aliases.get(k, k)
        if k in ("user", "password") and p in ("XML", "nanonext"):
            v = {"unsupported": "combined userinfo"}
        elif src not in raw:
            v = {"unsupported": "no separate field"}
        elif raw[src] == NA or (p == "XML" and k == "port" and raw[src] < 0):
            v = {"unavailable": "NA or sentinel"}
        else:
            v = raw[src]
            if type(v) is int:
                v = str(v)
        fields[k] = v
    return fields


def index(cases, fresh):
    expected = {c["id"]: c["input"] for c in cases}
    table = {p: {} for p in SHAPES}
    for row in fresh:
        key, p = row["id"], row["parser"]
        require(key not in table[p] and row["input"] == expected[key], "identity")
        require(row["status"] in ("ok", "reject", "indeterminate"), "adapter failure")
        if row["status"] == "ok":
            row["fields"] = project(row)
        table[p][key] = row
    require(all(t.keys() == expected.keys() for t in table.values()), "missing ID")
    return table


def run(base, lib, out):
    require(out.is_absolute() and not out.resolve().is_relative_to(ROOT), "use new scratch")
    meta = verify(base)
    cases = json.loads((base / "cases.json").read_bytes())
    pins = json.loads((HERE / "pins.json").read_bytes())
    fresh = measure(cases, lib, pins)
    old = list(rows(base / "observations.jsonl.gz"))
    table = observe.index(cases, old)
    require(old == list(rows(base / "observations.jsonl.gz")), "base projection drift")
    table.update(index(cases, fresh))
    totals = json.loads((base / "totals.json").read_bytes())
    totals["observations"] += len(fresh)
    for p in SHAPES:
        totals["statuses"][p] = Counter(r["status"] for r in table[p].values())
    # Restrict the original scorer to the new columns, preserving original queue order.
    previous = observe.PEERS
    try:
        observe.PEERS = tuple(SHAPES)
        extra = list(observe.pairs(cases, table, totals["pairs"]))
    finally:
        observe.PEERS = previous
    history = list(bridge(cases, table, totals["history"]))
    out.mkdir()
    for name in ("cases.json", "sources.jsonl.gz", "exclusions.jsonl.gz"):
        shutil.copyfile(base / name, out / name)
    write_rows(out / "observations.jsonl.gz", old + fresh)
    write_rows(out / "raw.jsonl.gz", ({k: v for k, v in row.items() if k != "fields"}
                                      for row in old + fresh))
    write_rows(out / "review.jsonl.gz", list(rows(base / "review.jsonl.gz")) + extra)
    write_rows(out / "history.jsonl.gz", history)
    (out / "totals.json").write_bytes(encode(totals))
    meta.update(schema=3, parent=BASE, peers=meta["peers"] + list(SHAPES), unavailable=[],
                coverage="roster measured", extension=dict(
                    pins=pins, library=str(lib.resolve()), Rscript=RSCRIPT,
                    scripts={name: digest((HERE / name).read_bytes())
                             for name in ("extend.py", "six.R")}),
                files={f.name: digest(f.read_bytes()) for f in out.iterdir()})
    (out / "manifest.json").write_bytes(encode(meta))
    print(digest(encode(meta)), totals["observations"], Counter(x["kind"] for x in extra))
    print({p: totals["statuses"][p] for p in SHAPES}, totals["history"]["adaR"])


if __name__ == "__main__":
    run(*map(Path, sys.argv[1:]))
