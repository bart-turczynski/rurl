"""py.py SETTINGS.json URLS.json OUT: w3lib, url-normalize and courlan. An exception is written down as a refusal."""
import json, sys
from urllib.parse import urlsplit
from courlan import normalize_url
from url_normalize import url_normalize
from w3lib.url import canonicalize_url
F = {"w3lib": lambda u, a: canonicalize_url(u, **a), "url-normalize": lambda u, a: url_normalize(u, **a), "courlan": lambda u, a: normalize_url(u, False, None, **a)}
settings, urls, out = json.load(open(sys.argv[1])), json.load(open(sys.argv[2])), open(sys.argv[3], "w")
for s in settings:
    if s["tool"] not in F: continue
    a = []
    for u in urls:
        try: r = F[s["tool"]](u, s["args"])
        except Exception as e: r = {"refused": type(e).__name__ + ": " + str(e)[:80]}
        a.append(r)
    out.write(json.dumps({"id": s["id"], "answer": a}) + "\n")
