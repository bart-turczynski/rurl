<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Encoded slashes in a path

Whether %2F in a path is data or a separator, and what each profile does with the case of its hex digits.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Encoded dots, and literal dot segments other than one ".." after an encoded slash.
- Encoded slashes in a host, a query or a fragment.
- Backslashes, literal or encoded.
- RFC 3986 profiles under a scheme other than https. The foo: inputs run only under the WHATWG profile.
- How many segments the RFC 3986 syntax profile recorded. Its path is observed as one string, and it removes no dot segment that would show the split.
- A split at %2F, with the triplet written back, that happens only under a scheme that is not special or only at the lowercase %2f. The double-dot cases use https and %2F.

Evidence: normative derivation, revision 2, 2026-12-23, by agent, from the clause text at the pinned revisions; reviewed by Bart Turczynski (maintainer).

Run one case, from the suite's root:

```sh
python3 runner/verify.py --case CASE --adapter COMMAND
```

Sources:

- [WHATWG URL Standard](https://url.spec.whatwg.org/), read at [9dc3827fc722](https://github.com/whatwg/url/blob/9dc3827fc722ac4af3f11061aa3e9adb44a17c8b/url.bs) (2026-07-06).
- [RFC 3986](https://www.rfc-editor.org/rfc/rfc3986.html), read at [RFC 3986](https://www.rfc-editor.org/rfc/rfc3986.txt) (2005-01).

## Profiles

| Profile | Operation | Meaning |
|---|---|---|
| `whatwg.parse` | parse | The basic URL parser with no base URL. |
| `rfc3986.syntax` | parse | Split a URI by the generic syntax. Nothing is normalized or resolved. |
| `rfc3986.normalized` | serialize | Syntax-based normalization (section 6.2.2) of a URI, then recomposition. |

## `slashes.encoded-data`

To the WHATWG parser %2F in a path is data: it does not end a segment and is never decoded to a slash. The RFC 3986 syntax reads it as part of a segment too, and RFC 3986 normalization leaves it encoded, because the slash is a reserved character. When WHATWG parsing or RFC 3986 normalization resolves a ".." after such a segment, it removes the whole segment.

Clauses: [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [WHATWG URL Standard double-dot-path-segment](https://url.spec.whatwg.org/#double-dot-path-segment); [WHATWG URL Standard pop-a-urls-path](https://url.spec.whatwg.org/#pop-a-urls-path); [WHATWG URL Standard path-percent-encode-set](https://url.spec.whatwg.org/#path-percent-encode-set); [WHATWG URL Standard url-path-serializer](https://url.spec.whatwg.org/#url-path-serializer); [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.4); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2); [RFC 3986 section-6.2.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://example.com/a%2Fb/c"` | `whatwg.parse` | path `"/a%2Fb/c"` | In this URL only the literal slashes separate segments. The percent sign is not in the path percent-encode set, so the three characters of the triplet are copied. | `slashes.whatwg.special.upper` |
| `"foo://h/a%2Fb/c"` | `whatwg.parse` | path `"/a%2Fb/c"` | The path state treats the triplet the same way when the scheme is not special. | `slashes.whatwg.general.upper` |
| `"https://example.com/x/a%2Fb/../c"` | `whatwg.parse` | path `"/x/c"` | The segment before the double-dot segment is the whole of a%2Fb, so shortening the path removes all of it. A parser that splits at the triplet removes only the b. | `slashes.whatwg.special.double-dot` |
| `"https://example.com/a%2Fb/c"` | `rfc3986.syntax` | path `"/a%2Fb/c"` | The grammar reads the triplet as one pchar of the first segment. Splitting a URI does not decode it. | `slashes.rfc3986.syntax.upper` |
| `"https://example.com/a%2Fb/c"` | `rfc3986.normalized` | serialized `"https://example.com/a%2Fb/c"` | Only a triplet for an unreserved character is decoded. The slash is reserved, and decoding it would give a URI that is not equivalent. | `slashes.rfc3986.normalized.upper` |
| `"https://example.com/x/a%2Fb/../c"` | `rfc3986.normalized` | serialized `"https://example.com/x/c"` | Removing dot segments takes away the last segment, up to the literal slash before it. The triplet stays encoded, so that segment is the whole of a%2Fb. | `slashes.rfc3986.normalized.double-dot` |

## `slashes.hex-case`

The WHATWG parser keeps the triplet's hex digits in the case they were written in, and so does the RFC 3986 syntax. Only RFC 3986 normalization changes them, to uppercase.

Clauses: [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [WHATWG URL Standard path-percent-encode-set](https://url.spec.whatwg.org/#path-percent-encode-set); [WHATWG URL Standard url-path-serializer](https://url.spec.whatwg.org/#url-path-serializer); [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-6.2.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.1); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://example.com/a%2fb/c"` | `whatwg.parse` | path `"/a%2fb/c"` | Neither the percent sign nor a hex digit is in the path percent-encode set, so both are copied and the lowercase f stays. | `slashes.whatwg.special.lower` |
| `"https://example.com/a%2fb/c"` | `rfc3986.syntax` | path `"/a%2fb/c"` | The two hex cases are equivalent, but splitting a URI normalizes neither. | `slashes.rfc3986.syntax.lower` |
| `"https://example.com/a%2fb/c"` | `rfc3986.normalized` | serialized `"https://example.com/a%2Fb/c"` | Case normalization makes the hex digits of a triplet uppercase. The triplet is still not decoded. | `slashes.rfc3986.normalized.lower` |

## `slashes.opaque-path`

To the WHATWG parser an opaque path is one string without separators. An encoded slash in it stays as written, and so does a literal one.

Clauses: [WHATWG URL Standard scheme-state](https://url.spec.whatwg.org/#scheme-state); [WHATWG URL Standard cannot-be-a-base-url-path-state](https://url.spec.whatwg.org/#cannot-be-a-base-url-path-state); [WHATWG URL Standard c0-control-percent-encode-set](https://url.spec.whatwg.org/#c0-control-percent-encode-set); [WHATWG URL Standard url-path-serializer](https://url.spec.whatwg.org/#url-path-serializer)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo:a%2fb/c"` | `whatwg.parse` | path `"a%2fb/c"` | No slash follows the scheme, so the path is one opaque string, and neither the percent sign nor the slash is in the C0 control percent-encode set. | `slashes.whatwg.general.opaque` |

## The same input under both standards

| Input | Expected |
|---|---|
| `"https://example.com/a%2Fb/c"` | `whatwg.parse`: path `"/a%2Fb/c"`<br>`rfc3986.syntax`: path `"/a%2Fb/c"` |
| `"https://example.com/a%2fb/c"` | `whatwg.parse`: path `"/a%2fb/c"`<br>`rfc3986.syntax`: path `"/a%2fb/c"` |
