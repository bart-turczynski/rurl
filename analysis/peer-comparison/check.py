"""Fault controls and independent read-back of the two scratch runs."""
import gzip
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
from compare import check_manifest, scripts
from corpus import EXTERNAL, HERE, digest, read as fixture_rows, require
from observe import (FIELDS, PEERS, RURL, UNAVAILABLE, external, index, inventory,
                     python_rows, split, state)


def fails(fn, message):
    try:
        fn()
    except ValueError as e:
        require(message in str(e), str(e))
        return
    raise AssertionError(message)


def controls():
    cases = [dict(id=str(i), input=u) for i, u in enumerate(
        ["http://a/", "http://ex.com/a%2Fb", "http://b/"])]
    rows = list(python_rows(cases))
    def validate(data):
        return index(cases, [dict(r) for r in data], ("python",))

    fails(lambda: validate(rows[::2]), "missing ID")
    fails(lambda: validate([*rows, rows[1]]), "duplicate")
    altered = [rows[0], dict(rows[1], input="http://ex.com/a/b"), rows[2]]
    fails(lambda: validate(altered), "input changed")
    fails(lambda: check_manifest({"R": 1}, {"R": 2}), "drift")
    pins = json.loads((HERE / "versions.json").read_bytes())
    fails(lambda: check_pins(pins, dict(pins, package="changed")), "drift: package")
    fails(lambda: check_pins(pins, dict(pins, inputs={})), "drift: inputs")

    def throwing(u):
        if "%2F" in u:
            raise RuntimeError("deliberate")
        return split(u)

    injected = list(python_rows(cases, throwing))
    require(injected[::2] == rows[::2], "neighbors lost")
    fails(lambda: validate(injected), "adapter failure")
    require("getter_error" in split("http://x:bad/")["raw"]["port"], "port")
    require(split("http://[x")["status"] == "reject", "split failure")
    _, isolated = external("R", "--fault")
    require([r["id"] for r in isolated] == ["1", "2", "3"], "R neighbors lost")
    require([r["status"] for r in isolated] == ["ok", "adapter_failure", "ok"],
            "R exception recovery")
    require([r["raw"]["host"] for r in isolated[::2]] == ["a", "c"], "R neighbors changed")
    require([n["rows"] for n in isolated[0]["batch_notes"]] == [[1, 3], [1, 1]],
            "R warning scope")
    require(isolated[2]["batch_notes"][0]["text"] == "deliberate vector warning",
            "R batch warning lost")
    fails(lambda: index(isolated, isolated, ("default",)), "batch failure")
    meta, xml = external("R", "--xml-fault")
    check_manifest(meta, json.loads((HERE / "versions.json").read_bytes())["R"])
    require([r["status"] for r in xml] == ["ok", "indeterminate", "indeterminate", "ok"],
            "xml2 success witness")
    def xml_index(data):
        return index(xml, data, ("xml2",))["xml2"]

    parsed = xml_index(xml)
    require(parsed["1"]["fields"]["host"] == "a" and
            state(parsed["1"]["fields"]["port"]) == "unavailable", "xml2 zero port")
    require(parsed["4"]["raw"]["user"] == "u:p" and parsed["4"]["fields"]["port"] == "81"
            and parsed["4"]["fields"]["path"] == "/a/b" and
            all(state(parsed["4"]["fields"][k]) == "unsupported"
                for k in ("user", "password", "serialization")), "xml2 projections")
    fails(lambda: xml_index([xml[0], dict(xml[1], raw={"port": 80}), *xml[2:]]),
          "unsafe xml2 record")
    fails(lambda: xml_index([xml[0], dict(xml[1], status="adapter_failure"), *xml[2:]]),
          "adapter failure")
    print("Verified xml2 indeterminate rows, port guard, unsupported fields and failures.")
    print("Detected missing/duplicate IDs, changed %2F, drift and throwing row. Neighbors intact.")


def read(out, name):
    with gzip.open(out / (name + ".jsonl.gz")) as src:
        return list(map(json.loads, src))


def check_pins(saved, live):
    pins = json.loads((HERE / "versions.json").read_bytes())
    check_manifest(saved, pins)
    check_manifest(live, pins)


def check_variants(sources):
    variants = {r["source"]: r for r in sources if r["source"].startswith("external-json:")}
    expected = {}
    for row in fixture_rows(EXTERNAL):
        if row["runnable"] != "yes":
            continue
        value = json.loads(row["input_json"])
        if value != row["input"]:
            source = "external-json:" + row["id"]
            expected[source] = dict(source=source, id=digest(value.encode()), input=value,
                                    input_json=row["input_json"], ref=row["source_reference"],
                                    axis="ext-" + row["source"])
    require(variants == expected, "JSON fixture provenance")


def verify(out):
    manifest = json.loads((out / "manifest.json").read_bytes())
    check_pins(manifest["pins"], inventory())
    check_manifest(manifest["scripts"], scripts())
    require(manifest["schema"] == 2 and manifest["peers"] == list(PEERS)
            and manifest["rurl"] == list(RURL) and manifest["unavailable"] == UNAVAILABLE
            and manifest["coverage"] == "incomplete", "roster drift")
    expected = {"cases.json", "totals.json"} | {
        f"{name}.jsonl.gz" for name in ("sources", "exclusions", "raw", "observations",
                                        "review", "history")}
    require(manifest["files"].keys() == expected, "missing or extra manifest files")
    for name, sha in manifest["files"].items():
        require(digest((out / name).read_bytes()) == sha, name)
    cases = json.loads((out / "cases.json").read_bytes())
    totals = json.loads((out / "totals.json").read_bytes())
    require(len(cases) == totals["cases"] == 392, "case population")
    sources = read(out, "sources")
    check_variants(sources)
    mapping = {(r["id"], r["source"], r["input"]) for r in sources}
    require(len(mapping) == len(sources) and
            mapping == {(c["id"], s, c["input"]) for c in cases for s in c["sources"]},
            "source join")
    raw = read(out, "raw")
    table = index(cases, raw)
    require(len(raw) == totals["observations"], "observation total")
    require(totals["statuses"].keys() == table.keys(), "status roster")
    for parser, records in table.items():
        counts = {}
        for r in records.values():
            label = r.get("parse_status", r["status"])
            counts[label] = counts.get(label, 0) + 1
        require(counts == totals["statuses"][parser], f"status counts {parser}")
    require(raw == read(out, "observations"), "projection changed")
    key = digest(b"http://ex.com/a%2Fb")
    for p in ("python", "node", "curl_encoded", *RURL):
        require(table[p][key]["fields"]["path"] == "/a%2Fb", f"reserved escape {p}")
    review = read(out, "review")
    ledger = {(r["id"], r["posture"], r["peer"], r["field"]): r for r in review}
    require(len(ledger) == len(review), "duplicate review row")
    for p in RURL:
        for q in PEERS:
            pair = totals["pairs"][f"{p}/{q}"]
            differing = set()
            for field in ("status", *FIELDS):
                n = dict(compared=0, different=0, incomparable=0)
                for i, a in table[p].items():
                    b = table[q][i]
                    if field == "status":
                        x, y = a[field], b[field]
                        available = x in ("ok", "reject") and y in ("ok", "reject")
                    elif a["status"] == b["status"] == "ok":
                        x, y = a["fields"][field], b["fields"][field]
                        available = all(v is None or isinstance(v, str) for v in (x, y))
                    else:
                        continue
                    if available:
                        n["compared"] += 1
                        if x == y:
                            continue
                        n["different"] += 1
                        differing.add(i)
                    else:
                        n["incomparable"] += 1
                    row = ledger.pop((i, p, q, field))
                    require(row["states"] == [state(x), state(y)], "wrong field states")
                    kind = "difference" if available else "incomparable"
                    require((row["kind"], row["left"], row["right"]) == (kind, x, y),
                            "wrong review classification or values")
                require(n == pair["fields"][field], f"denominator {p}/{q}/{field}")
            require(len(differing) == pair["differing_cases"], "case total")
    require(not ledger, "extra review rows")
    print(out, len(raw), "observations", len(review), "review rows verified")
    return manifest


if __name__ == "__main__":
    controls()
    if len(sys.argv) != 1:
        require(len(sys.argv) == 3, "pass two replay directories")
        first, second = map(Path, sys.argv[1:])
        require(not first.samefile(second), "need distinct runs")
        check_manifest(verify(first), verify(second))
        print("Identical manifests, IDs, observations, differences and totals.")
