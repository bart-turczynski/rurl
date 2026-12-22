"""Verify two schema-3 exports, their parent and targeted negative controls."""
from collections import Counter
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from extend import BASE, SHAPES, digest, encode, index, require, rows, unpack, verify

PIN = "99af7aa8d8693af123c4a4d795e8a3f5d7aee384499ac7f3cc92fc6cedc2d9c2"


def fails(fn, message):
    try:
        fn()
    except ValueError as exc:
        require(message in str(exc), str(exc))
    else:
        raise ValueError(f"missed {message}")


def check(base, first, second):
    verify(base)
    require(not first.samefile(second), "supply independent runs")
    for folder in (first, second):
        data = (folder / "manifest.json").read_bytes()
        require(data == (first / "manifest.json").read_bytes(), "runs differ")
        meta = json.loads(data)
        # A relocated private library must still match every pinned package tree.
        meta["extension"].pop("library")
        require(digest(encode(meta)) == PIN, "manifest drift")
        require(meta["parent"] == BASE, "parent")
        for name, pin in meta["files"].items():
            require(digest((folder / name).read_bytes()) == pin, name)
    for name in ("observations", "raw", "review"):
        filename = name + ".jsonl.gz"
        original = list(rows(base / filename))
        require(list(rows(first / filename))[:len(original)] == original, name)
    cases = json.loads((first / "cases.json").read_bytes())
    obs = list(rows(first / "observations.jsonl.gz"))
    raw = list(rows(first / "raw.jsonl.gz"))
    require(raw == [{k: v for k, v in r.items() if k != "fields"} for r in obs], "raw")
    fresh = [r for r in raw if r["parser"] in SHAPES]
    table = index(cases, fresh)
    require(fresh == [r for r in obs if r["parser"] in SHAPES], "projection")
    queue = list(rows(first / "review.jsonl.gz"))
    keys = {(r["id"], r["posture"], r["peer"], r["field"]) for r in queue}
    require(len(keys) == len(queue) == 51077 and
            Counter(r["kind"] for r in queue) == dict(difference=34589, incomparable=16488),
            "review")
    fails(lambda: index(cases, fresh[1:]), "missing ID")
    fails(lambda: index(cases, [dict(fresh[0], status="adapter_failure"), *fresh[1:]]),
          "adapter failure")
    c = next(c for c in cases if c["input"] == "http://ex.com/a%2Fb")
    changed = c["input"].replace("%2F", "/")
    fails(lambda: unpack("adaR\tS" + changed.encode().hex(), c, "adaR"), "transport")
    require(table["adaR"][c["id"]]["fields"]["path"] == "/a%2Fb", "reserved escape")
    xml = list(table["XML"].values())
    require(any(a["status"] == b["status"] == "ok" and
                e.get("error", "").startswith("cannot parse URI ")
                for a, e, b in zip(xml, xml[1:], xml[2:])), "isolated parser throw")
    print("Matched both runs, preserved parent, verified queue and fault controls.")


if __name__ == "__main__":
    check(*map(Path, sys.argv[1:]))
