#!/usr/bin/env python3
"""A canned adapter: it answers from the cases, or answers badly on purpose.

    canned_adapter.py [--fault NAME]

It proves the verifier and the wire format, never the expected values: its
answers ARE the expectations. The faults are the bad adapters that
`verify.py --self-test` must refuse; that file lists what each must produce.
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


def each(responses, change):
    """CHANGE(observed) on every successful parse response."""
    for res in responses:
        if "serialized" not in res.get("observed", {"serialized": 0}):
            change(res["observed"])


def replace(observed, old, new):
    for key in ("query", "fragment"):
        if key in observed and observed[key] == old and type(observed[key]) is type(old):
            observed[key] = new


def main(argv):
    fault = argv[1] if argv[:1] == ["--fault"] else "none"
    table = answers()
    requests = [json.loads(line) for line in sys.stdin]
    out = [respond(r, table[r["id"]]) for r in requests]
    if fault == "collapse-empty":
        each(out, lambda o: replace(o, "", None))
    elif fault == "invent-empty":
        each(out, lambda o: replace(o, None, ""))
    elif fault == "drop-field":
        for res in out:
            if len(res.get("observed", {})) > 1:
                res["observed"].pop("query", None)
    elif fault in ("fail-all", "unsupported-all"):
        outcome = "failure" if fault == "fail-all" else "unsupported"
        out = [{"wire": 1, "id": r["id"], "outcome": outcome} for r in requests]
    elif fault == "unsupported-one":
        out[0] = {"wire": 1, "id": out[0]["id"], "outcome": "unsupported"}
    elif fault == "malformed-id":
        out[0]["id"] = out[0]["id"].upper() + " "
    elif fault == "wrong-wire":
        out[0]["wire"] = 2
    elif fault == "unknown-field":
        out[0]["observed"]["qeury"] = None
    elif fault == "observed-on-failure":
        out[0]["outcome"] = "failure"
    elif fault == "duplicate":
        out.insert(1, out[0])
    elif fault == "missing":
        del out[len(out) // 2]
    elif fault == "skip-reparse":
        out = [r for r in out if not r["id"].endswith("/reparse")]
    elif fault == "silent":
        out = []
    elif fault == "reordered":
        out[0], out[1] = out[1], out[0]
    elif fault == "extra":
        out.append({"wire": 1, "id": "nobody.asked", "outcome": "failure"})
    lines = [json.dumps(r) for r in out]
    if fault == "malformed-json":
        lines[0] = lines[0][:-1]
    elif fault == "duplicate-key":
        lines[0] = lines[0][:-1] + ', "outcome": "success"}'
    sys.stdout.write("".join(line + "\n" for line in lines))
    return 3 if fault == "crash" else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
