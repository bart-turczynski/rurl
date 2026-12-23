<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Encoded dot segments

Whether a path segment spelled with %2e is a dot segment, and what each profile does with it.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Literal dot segments, and the merge with a base path.
- Encoded slashes.
- The file scheme's drive letter rules.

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

## `dots.encoded-segment`

To the WHATWG parser a whole segment spelled with %2e, in either case and mixed with literal dots, is a dot segment and is resolved. The RFC 3986 syntax keeps it as written, and only normalization decodes and then removes it.

Clauses: [WHATWG URL Standard single-dot-path-segment](https://url.spec.whatwg.org/#single-dot-path-segment); [WHATWG URL Standard double-dot-path-segment](https://url.spec.whatwg.org/#double-dot-path-segment); [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2); [RFC 3986 section-6.2.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://example.com/a/%2e%2E/b"` | `whatwg.parse` | path `"/b"` | The segment is an ASCII case-insensitive match for %2e%2e, so it removes the segment before it. | `dots.whatwg.special.double` |
| `"https://example.com/a/%2E/b"` | `whatwg.parse` | path `"/a/b"` | The segment is an ASCII case-insensitive match for %2e, so it is dropped and the segment before it stays. | `dots.whatwg.special.single` |
| `"foo://h/a/.%2e/b"` | `whatwg.parse` | path `"/b"` | One literal and one encoded dot match too, and the scheme does not matter. | `dots.whatwg.general.half-encoded` |
| `"https://example.com/a/%2e%2E/b"` | `rfc3986.syntax` | path `"/a/%2e%2E/b"` | Splitting a URI neither decodes a triplet nor removes a segment. | `dots.rfc3986.syntax.double` |
| `"https://example.com/a/%2e%2E/b"` | `rfc3986.normalized` | serialized `"https://example.com/b"` | The full stop is unreserved, so it is decoded first; the segment is then a dot segment and is removed. Removing segments before decoding would leave one behind. | `dots.rfc3986.normalized.double` |

## `dots.encoded-data`

To the WHATWG parser, encoded dots that are only part of a segment are data, and stay encoded in the path. RFC 3986 normalization does decode them, but the segment is still not a dot segment and is kept.

Clauses: [WHATWG URL Standard single-dot-path-segment](https://url.spec.whatwg.org/#single-dot-path-segment); [WHATWG URL Standard double-dot-path-segment](https://url.spec.whatwg.org/#double-dot-path-segment); [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2); [RFC 3986 section-6.2.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://example.com/a/b%2e%2ec"` | `whatwg.parse` | path `"/a/b%2e%2ec"` | The segment is longer than its dots, and the path percent-encode set never decodes. | `dots.whatwg.special.inside-segment` |
| `"https://example.com/a/b%2e%2ec"` | `rfc3986.normalized` | serialized `"https://example.com/a/b..c"` | Each encoded full stop is unreserved, so it is decoded. The complete segment is not "..", so nothing is removed. | `dots.rfc3986.normalized.inside-segment` |

## `dots.opaque-path`

To the WHATWG parser an opaque path has no segments, so nothing in it is a dot segment.

Clauses: [WHATWG URL Standard cannot-be-a-base-url-path-state](https://url.spec.whatwg.org/#cannot-be-a-base-url-path-state)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo:a/%2e%2e/b"` | `whatwg.parse` | path `"a/%2e%2e/b"` | No slash follows the scheme, so the path is one opaque string. | `dots.whatwg.general.opaque` |

## The same input under both standards

| Input | Expected |
|---|---|
| `"https://example.com/a/%2e%2E/b"` | `whatwg.parse`: path `"/b"`<br>`rfc3986.syntax`: path `"/a/%2e%2E/b"` |
