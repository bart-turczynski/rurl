"""Generate or check the complete field ledger against two frozen studies."""
import csv
import gzip
import json
import lzma
import sys
from collections import Counter
from hashlib import sha256
from pathlib import Path

from derive import derive, SCHEME

ROOT = Path(__file__).resolve().parents[2]
EVIDENCE = Path(__file__).with_name("evidence.jsonl.xz")
PIN = "77a4db1c4198bfb131060bf10b952ac14db23b30ae56346a149577d29f0ba33a"
MANIFEST = "1bfbb05e4613c64bf383a6afa5c6e77a130c03a60b56eff8024d085252986c31"
BENCH = {
    "manifest.csv": "23fd6d136b8af0754b5410c721a6d608f245d8e6f786ae3fe671df475b1d0252",
    "mismatches.csv": "2af8366b64270f0e849a91e41d6ff2272493b450252bd2b1924858db41227e32",
    "build.txt": "7a3e381c36fa4ea7245a05a152ac425b6915ada31dac7f78a1b3f14485237188",
}


def require(condition, detail):
    if not condition:
        raise ValueError(detail)


def digest(path, pin):
    with path.open("rb") as stream:
        h = sha256()
        for block in iter(lambda: stream.read(65536), b""):
            h.update(block)
    require(h.hexdigest() == pin, f"source drift: {path}")


def lines(path):
    opener = gzip.open if path.suffix == ".gz" else open
    with opener(path, "rt", encoding="utf8") as stream:
        yield from map(json.loads, stream)


def table(path):
    with path.open(encoding="utf8", newline="") as stream:
        yield from csv.DictReader(stream)


def index(rows, *columns):
    result = {}
    for row in rows:
        key = tuple(row[c] for c in columns)
        require(key not in result, ("duplicate", key))
        result[key] = row
    return result


def frozen(first, second, check):
    require(not first.samefile(second), "supply both runs")
    for folder in (first, second):
        manifest = folder / "manifest.json"
        digest(manifest, MANIFEST)
        pins = json.loads(manifest.read_bytes())
        for name, pin in pins["files"].items():
            digest(folder / name, pin)
    for name, pin in BENCH.items():
        digest(check / name, pin)
    cases = json.loads((first / "cases.json").read_bytes())
    inputs = {x["id"]: x["input"] for x in cases}
    require(len(inputs) == len(cases) == 392 and all(
        x["base"] is None and sha256(x["input"].encode()).hexdigest() == x["id"]
        for x in cases), "case identity")
    obs = index(lines(first / "observations.jsonl.gz"), "id", "parser")
    require(set(obs) == {(i, p) for i in inputs for p in pins["peers"] + pins["rurl"]},
            "observation roster")
    for (i, _), row in obs.items():
        require(row["input"] == inputs[i], i)
    for row in lines(first / "raw.jsonl.gz"):
        observed = obs[row["id"], row["parser"]]
        require(row == {k: v for k, v in observed.items() if k != "fields"}, "raw drift")

    # Factor repeated IDs and inputs out of the evidence. Keep every raw
    # result, including getter exceptions. Do not copy local checkout paths.
    reviews = {i: [] for i in inputs}
    for row in lines(first / "review.jsonl.gz"):
        i = row.pop("id")
        reviews[i].append(row)
    mismatches = list(table(check / "mismatches.csv"))
    selected = {x["id"] for x in mismatches}
    bench = [x for x in table(check / "manifest.csv") if x["id"] in selected]
    yield dict(pins=pins["pins"], scripts=pins["scripts"], cases=cases, bench=bench)
    for i in inputs:
        parsers = {}
        for p in pins["peers"] + pins["rurl"]:
            parsers[p] = {k: v for k, v in obs[i, p].items() if k not in ("id", "input", "parser")}
        yield dict(observations=parsers, review=reviews[i])
    yield dict(mismatches=mismatches)


def pack(first, second, check, out):
    with lzma.open(out, "xb", preset=3) as sink:
        for record in frozen(first, second, check):
            sink.write(encode(record))
    pin = sha256(lzma.decompress(out.read_bytes())).hexdigest()
    print(pin, out.stat().st_size)
    require(pin == PIN, "source projection differs from committed evidence")


def evidence():
    with lzma.open(EVIDENCE) as stream:
        h = sha256()
        for line in stream:
            h.update(line)
        require(h.hexdigest() == PIN, "evidence drift")
    with lzma.open(EVIDENCE) as stream:
        yield from map(json.loads, stream)


def crosscheck(inputs):
    values = set(inputs.values())
    wpt = json.loads((ROOT / "inst/bench/wpt-url-cases.json").read_bytes())
    for group, count in (("success", 47), ("failure", 202)):
        selected = [x for x in wpt[group] if x["input"] in values]
        require(len(selected) == count, group)
        for x in selected:
            fields, _ = derive(x["input"], "whatwg")
            require(fields.get("serialization") == x.get("href"), x)
        # Match only general admission in the frozen standard-parity study.
        path = ROOT / f"analysis/parity/whatwg-{group}-scored-general.csv"
        parity = [x for x in table(path) if x["input"] in values]
        require(Counter(x["input"] for x in parity) == Counter(x["input"] for x in selected), path)
        for row in parity:
            accepted = derive(row["input"], "whatwg")[0]["status"] == "ok"
            column = "accepted" if group == "success" else "conformant"
            require(row["posture"] == "general" and row[column] == "TRUE"
                    and accepted == (group == "success")
                    and accepted == (row["rurl_status"] not in ("error", "reject")), row)
    probes = [x for x in table(ROOT / "analysis/parity/rfc-probes-scored.csv")
              if x["input"] in values]
    require(len(probes) == 17, "RFC parity overlap")
    for x in probes:
        accept = derive(x["input"], "syntax")[0]["status"] == "ok"
        require(x["expect"] == "reject" and accept == bool(x["rurl_deviation"]), x)
    print("Cross-check: WPT 47 href + 202 failure, parity 249 + 17 RFC")


def controls():
    for value, posture, expected in [
        ("example.com", "default", {"status": "reject"}),
        ("example.com", "whatwg", {"status": "reject"}),
        ("example.com", "syntax", dict(path="example.com", scheme=None, host=None)),
        ("//example.com/a", "normalized", dict(path="/a", scheme=None, host="example.com")),
        ("http://h:70000", "syntax", dict(port="70000")),
        ("http://h:70000", "whatwg", dict(status="reject")),
        ("http://h:80", "whatwg", dict(port=None, path="/")),
        ("http://h/%2f?#", "whatwg", dict(query="", fragment="", path="/%2f")),
        ("http://h/%2e/a", "syntax", dict(path="/%2e/a")),
        ("http://h/%2e/a", "normalized", dict(path="/a")),
        ("http://[::ffff:127.0.0.1]/", "whatwg", dict(host="[::ffff:7f00:1]")),
        ("http://é..example/", "whatwg", dict(host="xn--9ca..example")),
        ("http://0x7f.256/", "whatwg", dict(host="127.0.1.0")),
        ("https://%61/", "syntax", dict(host="%61")),
        ("data:a  ?b", "whatwg", dict(path="a %20")),
    ]:
        fields, _ = derive(value, posture)
        require(expected.items() <= fields.items(), (value, posture, fields))


def public(field, value):
    if field in ("host", "user", "password", "query", "fragment", "port") and value == "":
        return None
    return value


# Differences between the derived component and the public parse column.
# Never apply these to the serialization. Check each exception in both directions.
HOSTS = {
    ("syntax", "https://%43%7C/"): "C%7C",
    ("syntax", "https://n.pr%2ee.gg"): "n.pr.e.gg",
    ("normalized", "file://%43%7C/"): "%43%7C",
    ("normalized", "file://%43%3A"): "%43%3A",
    ("normalized", "file://%43%7C"): "%43%7C",
}


def validate_fact(fresh, source, value, posture, expected, seen):
    require(fresh["input"] == value, fresh["id"])
    if posture == "syntax" and SCHEME.match(value):
        require(fresh["uri"] == (expected["status"] == "ok"), ("ABNF", value))
    status = "reject" if fresh["parse_status"] == "error" else "ok"
    require(status == expected["status"], (value, posture, expected))
    if source:
        require(source["parse_status"] == fresh["parse_status"] and source["status"] == status,
                ("status drift", value))
    for k in ("scheme", "host", "port", "user", "password", "path", "query", "fragment",
              "serialization"):
        actual = fresh[k]
        if source:
            raw = source["raw"][k]
            original = None if raw == {"missing": "NA"} else str(raw)
            require(actual == original, ("replay drift", value, posture, k, actual, raw))
        want = public(k, expected.get(k))
        if k == "host" and (posture, value) in HOSTS:
            require(actual == HOSTS[posture, value] and actual != want, ("host delta", value))
            seen.add((posture, value))
        else:
            require(want == actual, ("new delta", value, posture, k, want, actual))


def verdict(row, fields, value):
    """Support for the requested form only. No vote on whole parsers."""
    key = row["field"]
    target = fields.get(key)
    left, right = row["left"], row["right"]
    posture = row["posture"]
    if fields["status"] == "reject" and key != "status":
        return "dependent", "fatal failure leaves no record"
    if row["kind"] == "incomparable":
        if key == "status":
            return "unresolved", "peer_error: recover a valid UTF-8 observation or a typed rejection"
        if row["states"][0] == "unavailable":
            return "incomparable", "relative reference, no absolute serializer result without base"
        return {
            "pairs": ("incomparable", "parameter list cannot establish raw query spelling"),
            "bytes": ("unresolved", "recover fragment before invalid UTF-8 decoding"),
            "build_error": ("unresolved", "builder exception: no serialization to compare"),
        }[row["states"][1]]
    if key in ("user", "password") and posture in ("syntax", "normalized") and (
            fields["user"] is not None):
        return "unspecified", "RFC 3.2.1 defines userinfo, no separate credential fields"
    if left is None and right == "":
        if target == "" or row["peer"] in ("python", "node"):
            return "presentation", "empty projection or getter conflating empty with absent"
        if row["peer"] == "httr" and key == "port" and fields["host"].startswith("["):
            return "rurl", "httr splits IPv6 at a colon and reports an empty port"
        require(row["peer"] in ("httr2", "curl", "curl_encoded")
                and key in ("user", "password") and fields["host"] is None, row)
        return "rurl", "empty credential reported on RFC path without authority"
    if key == "host" and posture == "syntax" and (posture, value) in HOSTS:
        return ("peer" if right == target else "neither",
                "unreserved host escape normalized in syntax column, source serializer intact")
    require(left == public(key, target) and right != target, ("unexpected comparison", row, target))
    if key == "status":
        return "rurl", "admission"
    if key == "path" and row["peer"] == "httr" and target == "/" + right:
        return "rurl", "path spelling: one leading slash absent from getter, check builder separately"
    if key == "host" and target and target.startswith("[") and right == target[1:-1]:
        return "rurl", "IP-literal spelling: brackets omitted from getter"
    if posture == "normalized" and key in ("serialization", "path", "host"):
        source = derive(value, "syntax")[0][key]
        if right == source:
            return "rurl", "selected normalization, peer retains permissible source form"
    if key == "serialization":
        return "rurl", "serialized bytes including delimiters"
    return "rurl", "component spelling" if right is not None else "component missing"


def decide(row, value, derived):
    fields, trace = derived
    support, reason = verdict(row, fields, value)
    target = None if support == "unspecified" else fields.get(row["field"])
    return dict(**row, input=value, base=None, expected=target,
                trace=trace, support=support, reason=reason)


def study(replay):
    records = evidence()
    header = next(records)
    inputs = {x["id"]: x["input"] for x in header["cases"]}
    crosscheck(inputs)
    fresh = index(lines(replay), "id", "posture")
    seen = set()
    for i, value in inputs.items():
        record = next(records)
        obs = record["observations"]
        results = {}
        for p in ("default", "whatwg", "syntax", "normalized"):
            results[p] = derive(value, p)
            validate_fact(fresh.pop((i, p)), obs[p], value, p, results[p][0], seen)
        for row in record["review"]:
            p, k = row["posture"], row["field"]
            for parser, side in ((p, "left"), (row["peer"], "right")):
                x = obs[parser]
                actual = x["status"] if k == "status" else x["fields"][k]
                require(actual == row[side], row)
            require(row["left"] != row["right"], row)
            yield decide(dict(row, id=i, study=25, state=None), value, results[p])
    require(seen == set(HOSTS), "host delta roster")
    manifest = index(header["bench"], "id")
    benchmark = {}
    for item in next(records)["mismatches"]:
        i, k = item["id"], item["field"]
        case = manifest[i,]
        value = case["url"]
        if i not in benchmark:
            benchmark[i] = derive(value, "whatwg")
            validate_fact(fresh.pop((i, "whatwg")), None, value, "whatwg", benchmark[i][0], seen)
        fields, _ = benchmark[i]
        require(case["batch"] == item["batch"] and item["expected"] == case[k], item)
        left = fields.get(k)
        require((left if left is not None else "NA") == item["expected"] != item["observed"], item)
        row = dict(study=27, id=i, batch=item["batch"], posture="whatwg", state=item["state"],
                   peer=item["api"], field=k, kind="qualification", left=left,
                   right=item["observed"], reference=item["expected"])
        yield decide(row, value, benchmark[i])
    require(len(benchmark) == len(manifest) == 96 and not fresh and not list(records), "roster")


def key(row):
    return tuple(row[k] for k in ("study", "id", "posture", "peer", "state", "field"))


def encode(row):
    return json.dumps(row, sort_keys=True, separators=(",", ":")).encode() + b"\n"


def reconcile(reference, rows):
    pending = reference.copy()
    for row in rows:
        k = key(row)
        require(k in pending, ("extra or duplicate", k))
        require(sha256(encode(row)).digest() == pending.pop(k), ("unsupported disposition", k))
    require(not pending, ("missing disposition", next(iter(pending), None)))


def main(mode, *paths):
    if mode == "pack":
        return pack(*paths)
    replay, ledger = paths
    controls()
    require(mode in ("write", "check"), "write or check")
    counts = Counter()
    reference = {}
    example = None
    sink = gzip.open(ledger, "xb") if mode == "write" else None
    try:
        for row in study(replay):
            k = key(row)
            require(k not in reference, ("duplicate source", k))
            payload = encode(row)
            reference[k] = sha256(payload).digest()
            counts[row["study"], row["support"]] += 1
            if row["support"] == "rurl":
                example = row
            if sink:
                sink.write(payload)
    finally:
        if sink:
            sink.close()
    require(Counter(k[0] for k in reference) == {25: 12396, 27: 704}, "study totals")
    reconcile(reference, lines(ledger))
    report = EVIDENCE.with_name("README.md").read_text(encoding="utf8").splitlines()
    order = ("rurl", "peer", "neither", "presentation", "unspecified", "incomparable",
             "dependent", "unresolved")
    for study_id, label in ((25, "Comparison"), (27, "Qualification")):
        cells = [counts[study_id, label_id] for label_id in order]
        summary = " | ".join(map(str, [label, *cells, sum(cells)]))
        require(f"| {summary} |" in report, ("stale table", summary))
    for sample, message in [
        ([], "missing disposition"), ([dict(example, support="peer")], "unsupported disposition"),
        ([example, example], "extra or duplicate"),
        ([dict(example, id="unknown")], "extra or duplicate"),
    ]:
        try:
            reconcile({key(example): reference[key(example)]}, sample)
        except ValueError as exc:
            require(exc.args[0][0] == message, exc)
        else:
            raise ValueError("missed mutation: " + message)
    print("Missing, unsupported, duplicate and foreign dispositions detected")
    for group, n in sorted(counts.items()):
        print(*group, n)


if __name__ == "__main__":
    main(sys.argv[1], *map(Path, sys.argv[2:]))
