"""Schema 3 continuation. Keep the parent archive and its ledger reproducible."""
import gzip
import json
import lzma
import sys
from collections import Counter
from hashlib import sha256
from pathlib import Path

import ledger as base

MANIFEST = "4eed58db6df6d1a533d7a46cc786087cae9b09e5f2f78366968645d12349925a"
RELOCATABLE = "99af7aa8d8693af123c4a4d795e8a3f5d7aee384499ac7f3cc92fc6cedc2d9c2"
ARCHIVE = Path(__file__).with_name("six.jsonl.xz")
PIN = "0600c85f3d3ff54d39078a81fd638502786fabff5f2b54bb5117a8d257f97580"
PARENT_LEDGER = "322f8e0e8ac8d71a7126b5d996773bb2cb282877f5ceca75232025475e36038c"
LEDGER = "54e90b5c09f32b0eded539dbff27e906e9a49cab1e2faf07e2ff0c508e276c72"
PEERS = ("urlparse", "urlparse_v2", "adaR", "urltools", "XML", "nanonext")
NA = {"missing": "NA"}
UNAVAILABLE = {"unavailable": "NA or sentinel"}
UNSUPPORTED = {"unsupported": "no separate field"}
COMBINED = {"unsupported": "combined userinfo"}
require = base.require


def pack(first, second, out):
    require(not first.samefile(second), "supply two runs")
    for folder in (first, second):
        manifest = folder / "manifest.json"
        require(manifest.read_bytes() == (first / "manifest.json").read_bytes(), "runs differ")
        meta = json.loads(manifest.read_bytes())
        meta["extension"].pop("library")
        require(sha256(base.encode(meta)).hexdigest() == RELOCATABLE, "schema 3 drift")
        for name, pin in meta["files"].items():
            base.digest(folder / name, pin)
    parent = base.evidence()
    header = next(parent)
    cases = json.loads((first / "cases.json").read_bytes())
    require(meta["parent"] == base.MANIFEST and meta["pins"] == header["pins"]
            and cases == header["cases"] and tuple(meta["peers"][-6:]) == PEERS, "parent")
    observations = base.index(base.lines(first / "observations.jsonl.gz"), "id", "parser")
    pending = set(observations)
    for row in base.lines(first / "raw.jsonl.gz"):
        key = row["id"], row["parser"]
        pending.remove(key)
        require(row == {k: v for k, v in observations[key].items() if k != "fields"}, key)
    require(not pending and len(observations) == 6664, "raw coverage")
    reviews = {c["id"]: [] for c in cases}
    for row in base.lines(first / "review.jsonl.gz"):
        reviews[row.pop("id")].append(row)
    with lzma.open(out, "xb", preset=3) as sink:
        ext = meta["extension"]
        sink.write(base.encode(dict(manifest=MANIFEST, scripts=ext["scripts"], pins=ext["pins"])))
        for case in cases:
            i = case["id"]
            original = next(parent)
            for name, obs in original["observations"].items():
                require(observations.pop((i, name)) == dict(obs, id=i, input=case["input"],
                                                           parser=name), (i, name))
            n = len(original["review"])
            require(reviews[i][:n] == original["review"], ("original review", i))
            added = {}
            for name in PEERS:
                obs = observations.pop((i, name))
                require(obs.pop("input") == case["input"], i)
                added[name] = {k: v for k, v in obs.items() if k not in ("parser", "id")}
            sink.write(base.encode(dict(id=i, observations=added, review=reviews[i][n:])))
    require(not observations, "foreign observations")
    pin = sha256(lzma.decompress(out.read_bytes())).hexdigest()
    print(pin)
    require(pin == PIN, "extension drift")


def project(name, obs, value):
    """Derive status and every field solely from the raw return or exception."""
    require(obs["warnings"] == [], name)
    if "error" in obs:
        message = {"XML": "cannot parse URI " + value, "nanonext": "3 | Invalid argument"}[name]
        require(obs == dict(error=message, status="reject", warnings=[]), name)
        return
    raw = obs["raw"]
    if name == "adaR" and raw["protocol"] == NA:
        require(obs == dict(raw=raw, reason="missing_protocol", status="reject", warnings=[])
                and all(v == NA for k, v in raw.items() if k != "href"), name)
        return
    if name == "urlparse_v2":
        require(raw["href"] == value, "href echo")
    if not any(v and v != NA for k, v in raw.items() if k not in ("port", "href")):
        require(obs == dict(raw=raw, reason="no_nonempty_text", status="indeterminate",
                            warnings=[]), name)
        return
    if name == "adaR":
        require(raw["protocol"].endswith(":"), name)
        fields = dict(scheme=raw["protocol"][:-1], host=raw["hostname"], user=raw["username"],
                      password=raw["password"], port=raw["port"], path=raw["pathname"],
                      query=raw["search"].removeprefix("?"), fragment=raw["hash"].removeprefix("#"),
                      serialization=raw["href"])
    else:
        fields = dict(scheme=raw["scheme"], path=raw["path"], fragment=raw["fragment"],
                      serialization=UNSUPPORTED, port=raw["port"])
        if name.startswith("urlparse"):
            fields.update(user=raw["user"], password=raw["password"], host=raw["host"],
                          query=raw["raw_query"])
        elif name == "urltools":
            fields.update(user=UNSUPPORTED, password=UNSUPPORTED, host=raw["domain"],
                          query=raw["parameter"])
        else:
            fields.update(user=COMBINED, password=COMBINED, query=raw["query"],
                          host=raw["server" if name == "XML" else "hostname"])
            if name == "XML":
                port = raw["port"]
                fields["port"] = str(port) if type(port) is int and port > 0 else UNAVAILABLE
    fields = {k: UNAVAILABLE if v == NA else v for k, v in fields.items()}
    require(obs == dict(status="ok", fields=fields, raw=raw, warnings=[]), (name, value, fields))



def disposition(row, fields, value):
    k, peer, right = row["field"], row["peer"], row["right"]
    p = row["posture"]
    if row["kind"] == "incomparable":
        if k == "status":
            require(right == "indeterminate", row)
            return "incomparable", "no nonempty component witness outside port and href"
        if row["states"][1] == "bytes":
            return "incomparable", "decoded XML bytes outside UTF-8"
        return "incomparable", right[row["states"][1]]
    if k in ("user", "password") and p in ("syntax", "normalized") and fields["user"] is not None:
        return base.verdict(row, fields, value)
    if row["left"] is None and right == "":
        require(base.public(k, fields.get(k)) is None, row)
        return "presentation", "blank getter for absent or empty component"
    if k == "host" and (p, value) in base.HOSTS and p == "normalized":
        require(row["left"] == base.derive(value, "syntax")[0][k]
                and right in (row["left"].lower(), "C:", "C|") and right != fields[k], row)
        return "neither", "normalized reg-name missed, rurl keeps equivalent source spelling"
    support, reason = base.verdict(row, fields, value)
    if peer.startswith("urlparse") and k in ("path", "query"):
        reason = "decoded path getter" if k == "path" else "rebuilt query spelling"
    if peer == "urltools" and k == "path" and fields[k] == "/" + right:
        reason = "path getter omits leading slash"
    if peer == "nanonext" and k == "port" and fields[k] is None:
        reason = "numeric port returned where selected record has none"
    return support, reason


def compare_main(replay, current):
    original = base.index(base.lines(replay), "id", "posture")
    fresh = base.index(base.lines(current), "id", "posture")
    fixed = {value for p, value in base.HOSTS if p == "syntax"}
    for key, row in original.items():
        value = row["input"]
        if key[1] == "syntax" and value in fixed:
            row["host"] = base.derive(value, "syntax")[0]["host"]
            fixed.remove(value)
        require(fresh.pop(key) == row, ("main drift", key))
    require(not fixed and not fresh, "main replay roster")


def extension():
    payload = lzma.decompress(ARCHIVE.read_bytes())
    require(sha256(payload).hexdigest() == PIN, "extension digest")
    records = map(json.loads, payload.splitlines())
    require(next(records)["manifest"] == MANIFEST, "wrong study")
    parent = base.evidence()
    for case in next(parent)["cases"]:
        original, added = next(parent), next(records)
        i, value = case["id"], case["input"]
        require(i == added["id"] and set(added["observations"]) == set(PEERS), i)
        for peer, obs in added["observations"].items():
            project(peer, obs, value)
        base.queue(original["observations"] | added["observations"],
                   original["review"] + added["review"])
        targets = {p: base.derive(value, p) for p in ("default", "whatwg", "syntax", "normalized")}
        for row in added["review"]:
            derived = targets[row["posture"]]
            proof = disposition(row, derived[0], value)
            yield base.decide(dict(row, id=i, study=25, state=None), value, derived, proof)
    require(not list(records), "extra cases")


def verify(mode, replay, current, probe, output):
    require(mode in ("write", "check"), mode)
    base.controls()
    compare_main(replay, current)
    reference = {}
    counts, kinds = Counter(), Counter()
    digest = sha256()
    sink = gzip.open(output, "xb") if mode == "write" else None
    try:
        for source, pin in ((base.study(replay, probe), PARENT_LEDGER), (extension(), LEDGER)):
            for row in source:
                key = base.key(row)
                require(key not in reference, key)
                payload = base.encode(row)
                reference[key] = sha256(payload).digest()
                digest.update(payload)
                if sink:
                    sink.write(payload)
                counts[row["study"], row["support"]] += 1
                kinds[row["kind"]] += 1
                if row["peer"] in PEERS and row["support"] == "rurl":
                    sample = row
            require(digest.hexdigest() == pin, ("ledger drift", digest.hexdigest()))
    finally:
        if sink:
            sink.close()
    require(kinds == dict(difference=34589, incomparable=16488, qualification=768), kinds)
    base.reconcile(reference, base.lines(output))
    report = ARCHIVE.with_name("SIX.md").read_text(encoding="utf8").splitlines()
    order = ("rurl", "peer", "neither", "presentation", "unspecified", "incomparable",
             "dependent", "unresolved")
    for study, label in ((25, "Comparison"), (27, "Qualification")):
        cells = [counts[study, verdict] for verdict in order]
        summary = " | ".join(map(str, [label, *cells, sum(cells)]))
        require(f"| {summary} |" in report, ("stale table", summary))
    key = base.key(sample)
    for mutation, error in [
        ([], "missing disposition"), ([dict(sample, support="peer")], "unsupported disposition"),
        ([sample, sample], "extra or duplicate"), ([dict(sample, id="foreign")], "extra or duplicate")
    ]:
        try:
            base.reconcile({key: reference[key]}, mutation)
        except ValueError as exc:
            require(exc.args[0][0] == error, exc)
        else:
            raise ValueError(error)
    print("Missing, unsupported, duplicate and foreign dispositions detected")
    print(digest.hexdigest(), counts)


if __name__ == "__main__":
    mode, *args = sys.argv[1:]
    paths = list(map(Path, args))
    if mode == "pack":
        pack(*paths)
    else:
        verify(mode, *paths)
