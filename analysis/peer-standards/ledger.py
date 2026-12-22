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
PIN = "79c5447f4de323eaefe3b796c0b2e50215f2be9d90d8ea2074fc5910c9247118"
MANIFEST = "324aed09b35770656b254d87d0032b35df9dd6e1ac513527f81c84c8bf67a9c4"
BENCH = {
    "manifest.csv": "23fd6d136b8af0754b5410c721a6d608f245d8e6f786ae3fe671df475b1d0252",
    "mismatches.csv": "221f698637180e8ddbbad24d8ca33b141b3e7634e56dec0db7d97df20a5a310b",
    "build.txt": "7ead094c2baa629203493143f0109233a304f91d518a173594906a37cf0a45d3",
    "dispositions.csv": "699f4e2676967051059b7b99e7688a8cb3b0c776502825d56106ed8b09305683",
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


def frozen(first, second, check, measured):
    require(not first.samefile(second), "supply both runs")
    for folder in (first, second):
        manifest = folder / "manifest.json"
        digest(manifest, MANIFEST)
        pins = json.loads(manifest.read_bytes())
        for name, pin in pins["files"].items():
            digest(folder / name, pin)
    require(not check.samefile(measured), "supply both qualification exports")
    for folder in (check, measured):
        for name, pin in BENCH.items():
            digest(folder / name, pin)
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
    pending = set(obs)
    for row in lines(first / "raw.jsonl.gz"):
        key = row["id"], row["parser"]
        pending.remove(key)
        observed = obs[key]
        require(row == {k: v for k, v in observed.items() if k != "fields"}, "raw drift")
    require(not pending and len(obs) == 4312, "raw roster")
    variants = [row for row in lines(first / "sources.jsonl.gz")
                if row["source"].startswith("external-json:")]

    # Factor repeated IDs and inputs out of the evidence. Keep every raw
    # result, including getter exceptions. Do not copy local checkout paths.
    reviews = {i: [] for i in inputs}
    for row in lines(first / "review.jsonl.gz"):
        i = row.pop("id")
        reviews[i].append(row)
    mismatches = list(table(check / "mismatches.csv"))
    selected = {x["id"] for x in mismatches}
    bench = [x for x in table(check / "manifest.csv") if x["id"] in selected]
    yield dict(pins=pins["pins"], scripts=pins["scripts"], cases=cases, bench=bench,
               variants=variants, unavailable=pins["unavailable"],
               qualification=list(table(check / "dispositions.csv")))
    for i in inputs:
        parsers = {}
        for p in pins["peers"] + pins["rurl"]:
            parsers[p] = {k: v for k, v in obs[i, p].items() if k not in ("id", "input", "parser")}
        yield dict(observations=parsers, review=reviews[i])
    yield dict(mismatches=mismatches)


def pack(first, second, check, measured, out):
    with lzma.open(out, "xb", preset=3) as sink:
        for record in frozen(first, second, check, measured):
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


def provenance(header):
    fixture = "tests/testthat/fixtures/external-url-vectors.csv"
    digest(ROOT / fixture, header["pins"]["inputs"][fixture])
    sources = index(table(ROOT / fixture), "id")
    cases = index(header["cases"], "id")
    variants = index(header["variants"], "source")
    require(set(variants) == {("external-json:yal-003",), ("external-json:wptcf-030",)},
            "line-ending variants")
    for (name,), v in variants.items():
        src = sources[name.split(":")[1],]
        case = cases[v["id"],]
        require(v["ref"] == src["source_reference"] and v["axis"] == "ext-" + src["source"]
                and name in case["sources"] and v["input_json"] == src["input_json"]
                and v["input"] == case["input"] == json.loads(src["input_json"]), name)
    exclusions = {r["batch"] for r in header["qualification"]
                  if r["api"] == "xml2" and r["decision"] == "skipped: no reliable failure signal"}
    require(exclusions == {"invalid", "query", "unicode"}, "qualification exclusions")


def xml_projection(obs):
    if obs["status"] == "indeterminate":
        require(obs == dict(status="indeterminate", reason="no_nonempty_text"),
                "unsafe xml2 record")
        return
    raw = obs["raw"]
    text = ("scheme", "server", "user", "path", "query", "fragment")
    require(obs["status"] == "ok" and set(raw) == {*text, "port"}
            and any(raw[k] for k in text), "xml2 text witness")
    projected = {k: raw[k] for k in ("scheme", "path", "query", "fragment")}
    projected["host"] = raw["server"]
    projected["user"] = projected["password"] = {"unsupported": "combined userinfo"}
    projected["serialization"] = {"unsupported": "no serializer"}
    port = raw["port"]
    require(type(port) is int or port == {"missing": "NA"}, "xml2 port")
    projected["port"] = (str(port) if type(port) is int and port >= 0 else
                         {"unavailable": "ambiguous or sentinel port"})
    require(obs["fields"] == projected, "xml2 projection")


def state(value):
    if value is None:
        return "absent"
    if isinstance(value, list):
        return "pairs"
    if isinstance(value, dict):
        tag, = value
        return tag
    require(isinstance(value, str), "field type")
    return "empty" if value == "" else "value"


def queue(obs, review):
    """Reconstruct the review key set independently, including unscorable cells."""
    xml_projection(obs["xml2"])
    pending = index(review, "posture", "peer", "field")
    profiles = ("default", "whatwg", "syntax", "normalized")
    for p in profiles:
        for peer in obs.keys() - set(profiles):
            pair = obs[p], obs[peer]
            statuses = [x["status"] for x in pair]
            keys = ["status"]
            if statuses == ["ok", "ok"]:
                keys.extend(("scheme", "user", "password", "host", "port", "path",
                             "query", "fragment", "serialization"))
            for k in keys:
                values = statuses if k == "status" else [x["fields"][k] for x in pair]
                states = list(map(state, values))
                comparable = (set(states) <= {"value", "absent", "empty"} and
                              not set(statuses).intersection({"peer_error", "indeterminate"}))
                if comparable and values[0] == values[1]:
                    continue
                row = pending.pop((p, peer, k))
                require(row["states"] == states and [row["left"], row["right"]] == values
                        and row["kind"] == ("difference" if comparable else "incomparable"), row)
    require(not pending, "foreign review keys")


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
    # standard-parity.R writes display text to the score table, even when
    # the parser received a different sequence of bytes via input_json.
    probes = index(table(ROOT / "inst/bench/rfc3986-probes.csv"), "id")
    scored = index(table(ROOT / "analysis/parity/rfc-probes-scored.csv"), "id")
    require(probes.keys() == scored.keys(), "RFC parity IDs")
    overlap = {}
    for key, src in probes.items():
        value = json.loads(src["input_json"]) if src["input_json"] else src["input"]
        if value not in values:
            continue
        overlap[key] = value
        x = scored[key]
        accept = derive(value, "syntax")[0]["status"] == "ok"
        require(src["input"] == x["input"] and src["expect"] == x["expect"] == "reject"
                and x["pass"] == "TRUE" and x["rurl_status"] == "error"
                and accept == bool(x["rurl_deviation"]) == (x["is_departure"] == "TRUE"), x)
    require(len(overlap) == 18 and overlap.get(("rfc-reject-c0-host",)) == "http://a\x01b/"
            and sum(bool(scored[k]["rurl_deviation"]) for k in overlap) == 5, "RFC parity overlap")
    print("Cross-check: WPT 47 href + 202 failure, parity 249 + 18 RFC")


def controls():
    bad = dict(status="indeterminate", reason="no_nonempty_text", raw={"port": 81})
    blank = dict.fromkeys(("scheme", "server", "user", "path", "query", "fragment"), "")
    combined = {"unsupported": "combined userinfo"}
    fields = dict(scheme="http", host="", path="", query="", fragment="",
                  user=combined, password=combined, serialization={"unsupported": "no serializer"},
                  port={"unavailable": "ambiguous or sentinel port"})
    sentinel = dict(status="ok", raw=dict(blank, port=-1, scheme="http"), fields=fields)
    xml_projection(sentinel)
    for obs, message in [
        (bad, "unsafe xml2 record"),
        (dict(status="ok", raw=dict(blank, port=81)), "xml2 text witness"),
        (dict(sentinel, fields=dict(fields, port="-1")), "xml2 projection"),
        (dict(sentinel, fields=dict(fields, user="")), "xml2 projection"),
        (dict(sentinel, fields=dict(fields, serialization="")), "xml2 projection"),
    ]:
        try:
            xml_projection(obs)
        except ValueError as exc:
            require(str(exc) == message, exc)
        else:
            raise ValueError("missed mutation: " + message)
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
        ("https://%43%7C/", "syntax", dict(host="%43%7C")),
        ("file://%43%7C/", "normalized", dict(host="c%7C")),
        ("https://h/a%2Fb#%EF", "whatwg", dict(path="/a%2Fb", fragment="%EF")),
        ("http://h/?#", "syntax", dict(query="", fragment="")),
        ("http://h/", "syntax", dict(query=None, fragment=None)),
        ("http://h%80/", "syntax", dict(host="h%80")),
        ("http://h%80/", "whatwg", dict(status="reject")),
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


def plan():
    records = evidence()
    header = next(records)
    r = header["pins"]["R"]
    pins = {k: r[k] for k in ("R", "locale", "platform", "libcurl")}
    pins["packages"] = {k: r["packages"][k] for k in ("curl", "httr2", "jsonlite")}
    tasks = {}
    for case in header["cases"]:
        for row in next(records)["review"]:
            peer, field = row["peer"], row["field"]
            if peer in ("curl", "curl_encoded", "httr2") and (
                    row["right"] == "peer_error" or row["states"][1] in ("build_error", "bytes")):
                task = dict(id=case["id"], peer=peer, field=field, input=case["input"])
                tasks[case["id"], peer, field] = task
    require(len(tasks) == 29, "probe tasks")
    return dict(pins=pins, tasks=list(tasks.values()))


def octets(x):
    return bytes.fromhex(x["hex"])


def fragment(record, trace, spelling):
    require(trace["decode"] is True and octets(trace["before"]) == spelling.encode()
            and octets(record["value"]["fragment"]) == b"\xef"
            and record["value"]["fragment"]["valid"] is False, "fragment trace")


def probes(path):
    digest(path, "544c034979c4a3f4fb52f79076d2a5f2f9a8289407bef780e19a8c140fca3f97")
    data = json.loads(path.read_bytes())
    expected = plan()
    require(data["pins"] == expected["pins"] and data["libcurl"] == expected["pins"]["libcurl"],
            "probe versions")
    calls = index(data["records"], "peer", "input")
    traces = index(data["fragment_trace"], "peer", "input")
    for peer in ("curl", "curl_encoded", "httr2"):
        bad = calls.pop((peer, "https://[x]/"))["error"]
        require(not bad["parse"]["has_result"] and "result" not in bad and "uppercase" not in bad
                and bad["call"].startswith("curl::curl_parse_url("), "native rejection control")
        good = calls.pop((peer, "https://example.com%C2%A0/"))["value"]
        host = good["hostname" if peer == "httr2" else "host"]
        require(host["valid"] and octets(host) == b"example.com\xc2\xa0", "valid UTF-8 control")
        if peer != "curl_encoded":
            key = peer, "http://example.org/test?a#%ef"
            fragment(calls.pop(key), traces.pop(key), "%ef")
    results = {}
    for task in expected["tasks"]:
        key = task["peer"], task["input"]
        record = calls.pop(key)
        require(task.items() <= record.items(), task)
        if task["field"] == "fragment":
            trace = traces.pop(key)
            require(task.items() <= trace.items(), task)
            fragment(record, trace, "%EF")
        results[task["id"], task["peer"], task["field"]] = record
    require(not calls and not traces, "foreign probe")
    return results


def supplement(row, obs, record):
    """Validate a positive observation at the right layer before reclassifying."""
    def error(event, original):
        require(event["class"][0] == original["kind"] and event["message"] == original["text"],
                "changed peer error")

    field = row["field"]
    if field == "status":
        event = record["error"]
        error(event, obs["error"])
        decode = row["peer"] != "curl_encoded"
        scheme, suffix = record["input"].split("://example.com%")
        require(scheme in ("ftp", "https") and suffix in ("80/", "A0/"), "host family")
        host = b"example.com" + bytes.fromhex(suffix[:2])
        result = event["result"]
        require(row["right"] == "peer_error" and "value" not in record
                and event["parse"] == dict(decode=decode, params=decode, has_result=True)
                and event["call"].startswith('gsub("(%..)"')
                and event["uppercase"] == dict(call="toupper_url_encoding(result$url)",
                                               x=result["url"])
                and octets(result["host"]) == host and not result["host"]["valid"]
                and octets(result["url"]) == scheme.encode() + b"://" + host + b"/"
                and not result["url"]["valid"], "native URL encoding")
        return "incomparable", "native host hex " + host.hex() + ", R encoding failed before return"
    if field == "serialization":
        event = record["build"]["error"]
        error(event, row["right"]["build_error"])
        parsed = {k: None if v is None else octets(v).decode() for k, v in record["value"].items()}
        require(record["class"] == "httr2_url" and row["peer"] == "httr2"
                and parsed == {k: v for k, v in obs["raw"].items() if k != field}
                and "value" not in record["build"] and event["call"].startswith("curl::curl_modify_url(")
                and event["modify"] == dict(host=record["value"]["hostname"], has_out=False)
                and "control.example/" in record["changed_host_only"]["value"], "builder control")
        return "incomparable", "httr2 build failed on parsed hostname, hostname substitution succeeded"
    require(field == "fragment" and row["right"] == {"bytes": "ef"}
            and row["left"] == "%EF", "fragment layer")
    return "presentation", "encoded fragment hex 254546 before decoding, public octet ef"


def verdict(row, fields, value):
    """Support for the requested form only. No vote on whole parsers."""
    key = row["field"]
    target = fields.get(key)
    left, right = row["left"], row["right"]
    posture = row["posture"]
    if fields["status"] == "reject" and key != "status":
        return "dependent", "fatal failure leaves no record"
    if row["kind"] == "incomparable":
        if row["peer"] == "xml2":
            return "incomparable", {
                "status": "no nonempty text witness, admission indeterminate",
                "port": "NA or sentinel port, no numeric observation",
                "user": "combined userinfo only",
                "password": "combined userinfo only",
                "serialization": "no xml2 serializer",
                "host": "decoded host bytes outside UTF-8, no text observation",
                "fragment": "decoded fragment bytes outside UTF-8, no text observation",
            }[key]
        if row["states"][0] == "unavailable":
            return "incomparable", "relative reference, no absolute serializer result without base"
        return {
            "pairs": ("incomparable", "parameter list cannot establish raw query spelling"),
        }[row["states"][1]]
    if key in ("user", "password") and posture in ("syntax", "normalized") and (
            fields["user"] is not None):
        return "unspecified", "RFC 3.2.1 defines userinfo, no separate credential fields"
    if left is None and right == "":
        if target == "" or row["peer"] in ("python", "node", "xml2"):
            return "presentation", "empty projection or getter conflating empty with absent"
        if row["peer"] == "httr" and key == "port" and fields["host"].startswith("["):
            return "rurl", "httr splits IPv6 at a colon and reports an empty port"
        require(row["peer"] in ("httr2", "curl", "curl_encoded")
                and key in ("user", "password") and fields["host"] is None, row)
        return "rurl", "empty credential reported on RFC path without authority"
    if key == "host" and posture == "syntax" and (posture, value) in HOSTS:
        return ("peer" if right == target else "neither",
                "unreserved host escape normalized in syntax column, source serializer intact")
    if key == "host" and posture == "normalized" and (posture, value) in HOSTS:
        require(left == derive(value, "syntax")[0]["host"] and right in ("C|", "C:"), row)
        return "neither", "exact normalized target missed, rurl keeps equivalent source reg-name"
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


def decide(row, value, derived, proof=None):
    fields, trace = derived
    support, reason = proof or verdict(row, fields, value)
    target = None if support == "unspecified" else fields.get(row["field"])
    return dict(**row, input=value, base=None, expected=target,
                trace=trace, support=support, reason=reason)


def study(replay, probe):
    supplemental = probes(probe)
    verified = set()
    coverage = Counter()
    records = evidence()
    header = next(records)
    provenance(header)
    inputs = {x["id"]: x["input"] for x in header["cases"]}
    crosscheck(inputs)
    fresh = index(lines(replay), "id", "posture")
    seen = set()
    for i, value in inputs.items():
        record = next(records)
        obs = record["observations"]
        queue(obs, record["review"])
        results = {}
        for p in ("default", "whatwg", "syntax", "normalized"):
            results[p] = derive(value, p)
            validate_fact(fresh.pop((i, p)), obs[p], value, p, results[p][0], seen)
        for row in record["review"]:
            p = row["posture"]
            task = (i, row["peer"], row["field"])
            proof = None
            if task in supplemental:
                require(row["kind"] == "incomparable", task)
                proof = supplement(row, obs[row["peer"]], supplemental[task])
                verified.add(task)
                coverage[row["field"]] += 1
            yield decide(dict(row, id=i, study=25, state=None), value, results[p], proof)
    require(verified == supplemental.keys()
            and coverage == {"status": 48, "serialization": 34, "fragment": 8},
            "supplement coverage")
    require(seen == set(HOSTS), "host delta roster")
    manifest = index(header["bench"], "id")
    xml_keys = {(f"pt-escaped-{i:04d}", state) for i in range(1, 33) for state in ("reset", "warm")}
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
        if item["api"] == "xml2":
            xml_keys.remove((i, item["state"]))
            require(k == "path" and left.count("%2F") == 80
                    and item["observed"] == left.replace("%2F", "/"), item)
        row = dict(study=27, id=i, batch=item["batch"], posture="whatwg", state=item["state"],
                   peer=item["api"], field=k, kind="qualification", left=left,
                   right=item["observed"], reference=item["expected"])
        yield decide(row, value, benchmark[i])
    require(not xml_keys and len(benchmark) == len(manifest) == 96
            and not fresh and not list(records), "roster")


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
    if mode == "plan":
        with paths[0].open("xb") as stream:
            stream.write(encode(plan()))
        return
    replay, probe, ledger = paths
    controls()
    require(mode in ("write", "check"), "write or check")
    counts = Counter()
    kinds = Counter()
    reference = {}
    example = None
    sink = gzip.open(ledger, "xb") if mode == "write" else None
    try:
        for row in study(replay, probe):
            k = key(row)
            require(k not in reference, ("duplicate source", k))
            payload = encode(row)
            reference[k] = sha256(payload).digest()
            counts[row["study"], row["support"]] += 1
            kinds[row["peer"] == "xml2", row["kind"]] += 1
            if row["support"] == "rurl":
                example = row
            if sink:
                sink.write(payload)
    finally:
        if sink:
            sink.close()
    require(Counter(k[0] for k in reference) == {25: 18018, 27: 768}, "study totals")
    require(kinds == {(False, "difference"): 11642, (False, "incomparable"): 754,
                      (True, "difference"): 2210, (True, "incomparable"): 3412,
                      (False, "qualification"): 704, (True, "qualification"): 64}, kinds)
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
