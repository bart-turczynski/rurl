<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Query and fragment presence

Whether a query and a fragment are absent, present but empty, or nonempty, after a parse and through serialization.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Which characters a query or fragment encode set escapes, beyond the one control character used as a representability case.
- Relative references and base resolution.
- Any implementation's public columns, which may merge empty and absent.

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
| `whatwg.serialize` | serialize | Parse with no base URL, then the URL serializer with the fragment included. |
| `rfc3986.source` | serialize | Split, then recompose the components as written. |

## `query.presence`

The first "?" before any "#" starts a query. With no such delimiter the query is null; with nothing between it and the "#" or the end of the input the query is the empty string.

Clauses: [WHATWG URL Standard concept-url-query](https://url.spec.whatwg.org/#concept-url-query); [WHATWG URL Standard path-start-state](https://url.spec.whatwg.org/#path-start-state); [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [WHATWG URL Standard cannot-be-a-base-url-path-state](https://url.spec.whatwg.org/#cannot-be-a-base-url-path-state); [WHATWG URL Standard query-state](https://url.spec.whatwg.org/#query-state); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo:///x"` | `whatwg.parse` | query `null`, fragment `null` | No delimiter is written, so both components keep their initial null. | `presence.whatwg.general.absent` |
| `"foo:///x?"` | `whatwg.parse` | query `""`, fragment `null` | The question mark sets the query to the empty string; the input then ends. | `presence.whatwg.general.empty-query` |
| `"foo:///x?q#f"` | `whatwg.parse` | query `"q"`, fragment `"f"` | Ordinary values, as the positive control. | `presence.whatwg.general.both-nonempty` |
| `"https://example.com/x"` | `whatwg.parse` | query `null`, fragment `null` | A special scheme follows the same rule: no delimiter, null. | `presence.whatwg.special.absent` |
| `"https://example.com/x?"` | `whatwg.parse` | query `""`, fragment `null` | A special scheme does not turn an empty query into an absent one. | `presence.whatwg.special.empty-query` |
| `"foo:///x?#"` | `rfc3986.syntax` | query `""`, fragment `""` | Both separators are present, so both components are defined and empty. | `presence.rfc3986.general.both-empty` |
| `"https://example.com/x?"` | `rfc3986.syntax` | query `""`, fragment `null` | The separator is present, so the query is defined and empty; the fragment is undefined. | `presence.rfc3986.http.empty-query` |

## `fragment.presence`

The first "#" starts a fragment. With no such delimiter the fragment is null; with nothing after it the fragment is the empty string.

Clauses: [WHATWG URL Standard concept-url-fragment](https://url.spec.whatwg.org/#concept-url-fragment); [WHATWG URL Standard path-start-state](https://url.spec.whatwg.org/#path-start-state); [WHATWG URL Standard path-state](https://url.spec.whatwg.org/#path-state); [WHATWG URL Standard cannot-be-a-base-url-path-state](https://url.spec.whatwg.org/#cannot-be-a-base-url-path-state); [WHATWG URL Standard query-state](https://url.spec.whatwg.org/#query-state); [WHATWG URL Standard fragment-state](https://url.spec.whatwg.org/#fragment-state); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo:///x#"` | `whatwg.parse` | query `null`, fragment `""` | The number sign sets the fragment to the empty string; no question mark was read. | `presence.whatwg.general.empty-fragment` |
| `"foo:///x?#"` | `whatwg.parse` | query `""`, fragment `""` | Each delimiter starts its own zero-length component. | `presence.whatwg.general.both-empty` |
| `"https://example.com/x#"` | `whatwg.parse` | query `null`, fragment `""` | A special scheme does not turn an empty fragment into an absent one. | `presence.whatwg.special.empty-fragment` |
| `"https://example.com/x?#"` | `whatwg.parse` | query `""`, fragment `""` | Both components are written and both are empty. | `presence.whatwg.special.both-empty` |
| `"https://example.com/x#"` | `rfc3986.syntax` | query `null`, fragment `""` | Only the number sign is present, so the fragment is defined and empty; the query is undefined. | `presence.rfc3986.http.empty-fragment` |

## `delimiters.data`

A "?" inside a query or fragment is data. A "#" inside a fragment is data to WHATWG and outside the RFC 3986 fragment grammar.

Clauses: [WHATWG URL Standard query-state](https://url.spec.whatwg.org/#query-state); [WHATWG URL Standard fragment-state](https://url.spec.whatwg.org/#fragment-state); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://example.com/x?a?b#c?d#e"` | `whatwg.parse` | query `"a?b"`, fragment `"c?d#e"` | Only the first of each delimiter delimits. The fragment percent-encode set does not hold the number sign, so it stays as written. | `presence.whatwg.special.delimiters-as-data` |
| `"https://example.com/x?\u0000a"` | `whatwg.parse` | query `"%00a"`, fragment not asserted | U+0000 is query data and is percent-encoded. Only the query is asserted. An implementation that cuts the input at U+0000 would report an empty query. | `presence.whatwg.special.nul-after-delimiter` |
| `"https://example.com/x?a?b#c?d"` | `rfc3986.syntax` | query `"a?b"`, fragment `"c?d"` | The query and fragment grammars both admit a question mark. | `presence.rfc3986.http.question-marks-as-data` |
| `"https://example.com/x?a#b#c"` | `rfc3986.syntax` | parse failure | The fragment grammar has no number sign, so this is not a URI. The appendix B expression would split it, but that is given for a well-formed reference. WHATWG accepts the same shape. | `presence.rfc3986.http.number-sign-in-fragment` |

## `delimiters.failure`

An input that does not parse has no query and no fragment, whatever delimiters it holds. RFC 3986 allows the empty host that WHATWG refuses for a special scheme.

Clauses: [WHATWG URL Standard host-state](https://url.spec.whatwg.org/#host-state); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"https://?#"` | `whatwg.parse` | parse failure | A special URL with an empty host is a parse failure, so its delimiters set nothing. | `presence.whatwg.special.no-host` |
| `"https://?#"` | `rfc3986.syntax` | query `""`, fragment `""` | Edge case, not a usable web address. The generic grammar allows an empty registered name, so the string splits. The http and https schemes forbid an empty host (RFC 9110 section 4.2), and WHATWG refuses it. | `presence.rfc3986.http.no-host` |

## `delimiters.serialize`

A serializer writes a delimiter exactly when its component is not null, so an empty component keeps its delimiter and reparses to the same state.

Clauses: [WHATWG URL Standard concept-url-serializer](https://url.spec.whatwg.org/#concept-url-serializer); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo:///x?#"` | `whatwg.serialize` | serialized `"foo:///x?#"`; reparsed: query `""`, fragment `""` | Both components are non-null, so both delimiters are written. | `presence.whatwg.serialize.general.both-empty` |
| `"https://example.com?#"` | `whatwg.serialize` | serialized `"https://example.com/?#"`; reparsed: query `""`, fragment `""` | The special URL gains its empty path segment, and both delimiters survive. | `presence.whatwg.serialize.special.both-empty` |
| `"https://example.com"` | `whatwg.serialize` | serialized `"https://example.com/"`; reparsed: query `null`, fragment `null` | No delimiter is invented for a null component. | `presence.whatwg.serialize.special.absent` |
| `"https://example.com?#"` | `rfc3986.source` | serialized `"https://example.com?#"`; reparsed: query `""`, fragment `""` | Recomposition keeps both separators and, unlike WHATWG, the empty path. | `presence.rfc3986.source.both-empty` |
| `"https://example.com"` | `rfc3986.source` | serialized `"https://example.com"`; reparsed: query `null`, fragment `null` | Recomposition writes no separator for an undefined component. | `presence.rfc3986.source.absent` |

## The same input under both standards

| Input | Expected |
|---|---|
| `"foo:///x?#"` | `whatwg.parse`: query `""`, fragment `""`<br>`rfc3986.syntax`: query `""`, fragment `""` |
| `"https://example.com/x?"` | `whatwg.parse`: query `""`, fragment `null`<br>`rfc3986.syntax`: query `""`, fragment `null` |
| `"https://example.com/x#"` | `whatwg.parse`: query `null`, fragment `""`<br>`rfc3986.syntax`: query `null`, fragment `""` |
| `"https://?#"` | `whatwg.parse`: parse failure<br>`rfc3986.syntax`: query `""`, fragment `""` |
| `"https://example.com?#"` | `whatwg.serialize`: serialized `"https://example.com/?#"`<br>`rfc3986.source`: serialized `"https://example.com?#"` |
| `"https://example.com"` | `whatwg.serialize`: serialized `"https://example.com/"`<br>`rfc3986.source`: serialized `"https://example.com"` |
