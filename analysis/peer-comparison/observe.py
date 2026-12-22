"""Each adapter echoes its input. Preserve native output beside comparable fields."""
import json
import locale
from pathlib import Path
import platform
import shutil
import subprocess
import sys
import unicodedata
from urllib.parse import urlsplit

from corpus import HERE, ROOT, digest, inputs, require

RURL = ("default", "whatwg", "syntax", "normalized")
PEERS = ("python", "node", "httr", "httr2", "curl", "curl_encoded", "xml2")
UNAVAILABLE = ["urlparse::url_parse", "urlparse::url_parse_v2", "adaR::ada_url_parse",
               "urltools::url_parse", "XML::parseURI", "nanonext::parse_url"]
FIELDS = ("scheme", "user", "password", "host", "port", "path", "query",
          "fragment", "serialization")
COMMANDS = {
    "node": ["node", str(HERE / "node.mjs")],
    "R": ["Rscript", "--vanilla", str(HERE / "peers.R"), str(ROOT)],
}


def external(name, *paths):
    cmd = COMMANDS[name]
    result = subprocess.run([shutil.which(cmd[0]), *cmd[1:], *paths],
                            check=True, stdout=subprocess.PIPE)
    # Split on LF only. Unicode line separators can occur inside JSON strings.
    lines = result.stdout.decode("utf-8").rstrip("\n").split("\n")
    meta, *rows = map(json.loads, lines)
    if name == "R":
        require(Path(meta.pop("loaded")) == ROOT, "unexpected namespace")
        meta["xml2_sha256"] = digest(Path(meta.pop("xml2_dll")).read_bytes())
    return meta, rows


def inventory():
    require(platform.python_implementation() == "CPython", "need CPython")
    package = [ROOT / "DESCRIPTION", ROOT / "NAMESPACE", *sorted((ROOT / "R").glob("*.[Rr]"))]
    sources = {str(f.relative_to(ROOT)): digest(f.read_bytes()) for f in package}
    return dict(revision="6ecc01357e881a14309970adf2574a565fc7a630",
                package=digest(json.dumps(sources, sort_keys=True).encode()),
                inputs=inputs(), python=dict(version=sys.version, unicode=unicodedata.unidata_version,
                                             locale=locale.setlocale(locale.LC_ALL)),
                R=external("R")[0], node=external("node")[0])


def split(u):
    try:
        parts = urlsplit(u)
    except ValueError as e:
        return dict(status="reject", error=["split", str(e)])
    raw = parts._asdict()
    for key in ("username", "password", "hostname", "port"):
        try:
            raw[key] = getattr(parts, key)
        except ValueError as e:
            raw[key] = {"getter_error": str(e)}
    raw["serialization"] = parts.geturl()
    return dict(status="ok", raw=raw)


def python_rows(cases, adapter=split):
    for c in cases:
        try:
            result = adapter(c["input"])
        except Exception as e:
            result = dict(status="adapter_failure", error=[type(e).__name__, str(e)])
        yield dict(id=c["id"], input=c["input"], parser="python", **result)


def project(row):
    p, raw = row["parser"], row["raw"]
    # Map getter vocabulary only. Do not repair paths or synthesize query text.
    aliases = {}
    if p == "node":
        aliases = dict(scheme="protocol", user="username", host="hostname",
                       path="pathname", query="search", fragment="hash", serialization="href")
    elif p in ("python", "httr", "httr2"):
        aliases = dict(user="username", host="hostname")
    elif p == "xml2":
        aliases = dict(host="server")
        text = {"scheme", "server", "user", "path", "query", "fragment"}
        require(raw.keys() == text | {"port"}, "xml2 record shape")
        require(all(isinstance(raw[k], str) or
                    (isinstance(raw[k], dict) and raw[k].keys() == {"bytes"})
                    for k in text) and any(raw[k] for k in text), "xml2 text witness")
        require(type(raw["port"]) is int or raw["port"] == {"missing": "NA"}, "xml2 port")
    elif p in ("curl", "curl_encoded"):
        aliases = dict(serialization="url")
        if p == "curl" and "query" not in raw:
            aliases["query"] = "params"
    fields = {}
    for key in FIELDS:
        if p == "xml2":
            if key in ("user", "password", "serialization"):
                fields[key] = {"unsupported": "combined userinfo" if key != "serialization"
                               else "no serializer"}
                continue
            if key == "port" and (isinstance(raw[key], dict) or raw[key] < 0):
                fields[key] = {"unavailable": "ambiguous or sentinel port"}
                continue
        src = aliases.get(key, key)
        optional = p in ("curl", "curl_encoded") and src in ("user", "password", "query", "fragment")
        if not optional:
            require(src in raw, f"missing {p}.{src}")
        val = raw.get(src)
        if p == "node":
            if key == "scheme":
                val = val.removesuffix(":")
            if key in ("query", "fragment"):
                val = val.removeprefix("?" if key == "query" else "#")
        if key == "port" and isinstance(val, int):
            val = str(val)
        if val == {"missing": "NA"}:
            val = {"unavailable": "NA"} if key == "serialization" else None
        fields[key] = val
    return fields


def index(cases, rows, parsers=RURL + PEERS):
    expected = {c["id"]: c["input"] for c in cases}
    require(len(expected) == len(cases), "duplicate case")
    table = {p: {} for p in parsers}
    for row in rows:
        key, p = row["id"], row["parser"]
        require(key in expected and row["input"] == expected[key], "input changed")
        require(p in table and key not in table[p], "unexpected or duplicate observation")
        allowed = ("ok", "indeterminate") if p == "xml2" else ("ok", "reject", "peer_error")
        require(row["status"] in allowed, f"adapter failure {p} {key}")
        if row["status"] == "indeterminate":
            require(row.get("reason") == "no_nonempty_text" and
                    not {"raw", "fields", "error"}.intersection(row), "unsafe xml2 record")
        require("batch_error" not in row, f"batch failure {p} {key}")
        if row["status"] == "ok":
            row["fields"] = project(row)
        table[p][key] = row
    for p in parsers:
        require(table[p].keys() == expected.keys(), f"missing ID for {p}")
    return table


def state(v):
    if v is None:
        return "absent"
    if isinstance(v, dict):
        return next(iter(v))
    if isinstance(v, list):
        return "pairs"
    require(isinstance(v, str), f"unexpected value: {v!r}")
    return "empty" if v == "" else "value"


def pairs(cases, table, totals):
    for left in RURL:
        for right in PEERS:
            counts = {k: dict(compared=0, different=0, incomparable=0)
                      for k in ("status", *FIELDS)}
            mismatches = set()
            for case in cases:
                key = case["id"]
                a, b = table[left][key], table[right][key]
                for field, n in counts.items():
                    if field == "status":
                        x, y = a[field], b[field]
                    elif a["status"] != "ok" or b["status"] != "ok":
                        continue
                    else:
                        x, y = a["fields"][field], b["fields"][field]
                    sx, sy = state(x), state(y)
                    # Ordered decoded pairs cannot stand in for source text.
                    comparable = ({sx, sy} <= {"absent", "empty", "value"}
                                  and not (field == "status" and
                                           {x, y} & {"peer_error", "indeterminate"}))
                    if comparable:
                        n["compared"] += 1
                        if x == y:
                            continue
                        n["different"] += 1
                        mismatches.add(key)
                    else:
                        n["incomparable"] += 1
                    yield dict(id=key, posture=left, peer=right, field=field,
                               left=x, right=y, states=[sx, sy],
                               kind="difference" if comparable else "incomparable")
            totals[f"{left}/{right}"] = dict(fields=counts, differing_cases=len(mismatches))
