#!/usr/bin/env python3
"""A canned adapter: it answers from the cases, or answers badly on purpose.

    canned_adapter.py [--fault NAME]

It proves the verifier and the wire format, never the expected values: its
answers ARE the expectations. NAME is none, collapse-empty (an empty query or
fragment reported as null), silent, no-newline, not-utf8 or crash. No fault
depends on which cases there are. Damaged messages are in spec/faults.json.
"""

import glob
import json
import os
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def answers():
    out = {}
    for path in glob.glob(os.path.join(ROOT, "families", "*", "cases.jsonl")):
        with open(path, encoding="utf-8") as fh:
            for line in fh:
                case = json.loads(line)
                out[case["id"]] = case["expect"]
                if "reparse" in case:
                    out[case["id"] + "/reparse"] = case["reparse"]
    return out


def respond(request, expect):
    res = {"wire": 1, "id": request["id"], "outcome": expect["outcome"]}
    if expect["outcome"] == "success":
        res["observed"] = dict(expect["fields"])
    return res


def collapse_empty(responses):
    for res in responses:
        observed = res.get("observed", {})
        for key in ("query", "fragment"):
            if observed.get(key) == "":
                observed[key] = None


def main(argv):
    fault = argv[1] if argv[:1] == ["--fault"] else "none"
    table = answers()
    out = [respond(r, table[r["id"]]) for r in map(json.loads, sys.stdin)]
    if fault == "collapse-empty":
        collapse_empty(out)
    data = "".join(json.dumps(r) + "\n" for r in out).encode("ascii")
    if fault == "silent":
        data = b""
    elif fault == "no-newline":
        data = data[:-1]
    elif fault == "not-utf8":
        data = b"\xff" + data
    sys.stdout.buffer.write(data)
    return 3 if fault == "crash" else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
