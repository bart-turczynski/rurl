"""Bridge July pair scores one change at a time, keeping frozen data separate."""
from collections import Counter

from corpus import JULY, read, require

CORE = ("scheme", "host", "port", "path")
PAIRS = [
    ("normalized", "rurl(rfc3986)", "python", "rfc-vs-python", 176),
    ("normalized", "rurl(rfc3986)", "curl", "rfc-vs-curl", 73),
    ("whatwg", "rurl(whatwg)", "adaR", "whatwg-vs-adaR", 2),
]


def legacy(row):
    if row["status"] in ("error", "reject", "peer_error"):
        return None
    d = row.get("fields", row)
    scheme, host, port, path = (d[k] or "" for k in CORE)
    if isinstance(port, dict) and "getter_error" in port:
        port = "<badport>"
    if not path.startswith("/"):
        path = "/" + path
    encoded = "".join(f"%{b:02X}" if b > 127 or b < 32 or chr(b) in ' "<>\x60{}|\\^'
                      else chr(b) for b in path.encode())
    return dict(scheme=scheme.removesuffix(":").lower(), host=host, port=port, path=encoded)


def score(a, b):
    if a is None or b is None:
        return [] if a == b else ["ACCEPT/REJECT"]
    return [k for k in CORE if a[k] != b[k]]


def bridge(cases, table, totals):
    common = {c["input"]: c["id"] for c in cases if c["population"] == "common"}
    require(len(common) == 336, "historical coverage")
    long = read(JULY / "disagreement-long.csv")
    old = {(r["parser"], r["input"]): r for r in long}
    require(len(old) == len(long) == 5 * len(common), "historical observations")
    for p, label, peer, slug, n in PAIRS:
        saved = read(JULY / f"diverge-{slug}.csv")
        published = {r["input"]: r["component"].split(",") for r in saved}
        require(len(saved) == len(published) == n and published.keys() <= common.keys(), slug)
        counts = Counter()
        denominators = Counter()
        for u, key in common.items():
            before = legacy(old[label, u])
            after = legacy(table[p][key])
            current = table[peer][key] if peer in table else None
            # July Python has only a divergence table. No imputed raw getters.
            historical = legacy(old[peer, u]) if peer != "python" else None
            original = published.get(u, [])
            if peer != "python":
                require(score(before, historical) == original, f"July pair drift {slug} {key}")
            other = legacy(current) if current else historical
            stages = dict(published=original, peer_update=score(before, other),
                          rurl_update=score(after, other))
            if current and current["status"] != "peer_error":
                a = table[p][key].get("fields")
                b = current.get("fields")
                stages["raw_core"] = score(a, b)
                if p == "normalized":
                    stages["syntax_core"] = score(table["syntax"][key].get("fields"), b)
            prev = original
            changed = []
            for name, fields in stages.items():
                denominators[name] += 1
                counts[name] += bool(fields)
                if fields != prev:
                    changed.append(name)
                prev = fields
            yield dict(id=key, posture=p, peer=peer, frozen_peer=current is None,
                       peer_error=bool(current and current["status"] == "peer_error"),
                       stages=stages, changed=changed,
                       old_rurl=old[label, u], old_peer=old.get((peer, u)))
        totals[peer] = dict(common=len(common), denominators=denominators, **counts)
