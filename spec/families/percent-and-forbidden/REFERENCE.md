<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Percent signs and forbidden characters

Which literal characters and percent-encoded octets the RFC 3986 grammar allows in paths, queries and fragments. The cases also check whitespace before the scheme and after its colon.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- The WHATWG URL Standard, whose parser encodes or removes many of these characters instead of failing.
- Decoding and the case of hex digits under normalization. The encoded-dots and encoded-slashes families hold cases for both.
- A number sign inside a fragment, which the query-fragment-presence family holds.
- Percent signs and forbidden characters in user information, a registered name or a port. The ip-literals family holds those inside brackets.
- U+0000.
- Extracting a URI from surrounding text or cleaning up user input (appendix C).
- Schemes other than foo. An implementation with its own parser for http or https needs the same inputs there.
- Resolving a relative reference.

Evidence: normative derivation, revision 1, 2026-12-31, by agent, from the clause text at the pinned revision, each expected answer then confirmed by hand by an agent on another provider's model; no person has reviewed these expectations yet.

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
| `rfc3986.syntax` | parse | Split a URI by the generic syntax. Nothing is normalized or resolved. |

## `characters.triplet`

A percent sign is valid only as the start of a triplet: two hexadecimal digits follow it in the same component.

Clauses: [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/a%"` | `rfc3986.syntax` | parse failure | The input ends where two digits must follow. | `characters.rfc3986.syntax.triplet.end-of-path` |
| `"foo://h/a%4"` | `rfc3986.syntax` | parse failure | The input ends after the first digit. | `characters.rfc3986.syntax.triplet.one-digit` |
| `"foo://h/%4g"` | `rfc3986.syntax` | parse failure | The letter g is not a hexadecimal digit. | `characters.rfc3986.syntax.triplet.second-not-hexadecimal` |
| `"foo://h/%%34"` | `rfc3986.syntax` | parse failure | The first percent sign is followed by another one, not by a digit; the triplet after it does not help. | `characters.rfc3986.syntax.triplet.double-percent` |
| `"foo://h/%u00e9"` | `rfc3986.syntax` | parse failure | A percent sign, a u and four digits are not a form of percent-encoding in this syntax. | `characters.rfc3986.syntax.triplet.letter-u` |
| `"foo://h/%４1"` | `rfc3986.syntax` | parse failure | The digit after the percent sign is U+FF14, which is not one of the ASCII digits. | `characters.rfc3986.syntax.triplet.full-width-digit` |
| `"foo://h/%4?1"` | `rfc3986.syntax` | parse failure | The question mark ends the path after one digit, and the 1 in the query cannot complete the triplet. | `characters.rfc3986.syntax.triplet.across-components` |
| `"foo://h?a=%"` | `rfc3986.syntax` | parse failure | The query grammar takes a percent sign only in a triplet too. | `characters.rfc3986.syntax.triplet.in-query` |
| `"foo://h#50%"` | `rfc3986.syntax` | parse failure | The fragment grammar takes a percent sign only in a triplet too. | `characters.rfc3986.syntax.triplet.in-fragment` |

## `characters.percent-data`

A percent sign used as data must be written as %25. This profile reports the path as written, so %25 stays %25.

Clauses: [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.4); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/%25"` | `rfc3986.syntax` | path `"/%25"`, query not asserted, fragment not asserted | The triplet stands for a percent sign; checking the string after decoding would refuse it. | `characters.rfc3986.syntax.percent-data.encoded` |
| `"foo://h/%2541"` | `rfc3986.syntax` | path `"/%2541"`, query not asserted, fragment not asserted | This is the triplet %25 and the characters 41, not a doubly encoded letter to unfold. | `characters.rfc3986.syntax.percent-data.encoded-then-digits` |

## `characters.encoded-octets`

Any octet may be written as a triplet, with hex digits in either case. The octets need not be ASCII, nor valid UTF-8.

Clauses: [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/%c3%A9%Ff"` | `rfc3986.syntax` | path `"/%c3%A9%Ff"`, query not asserted, fragment not asserted | The first two octets are UTF-8 and the last, FF, never is; the grammar asks only for hexadecimal digits, in either case. | `characters.rfc3986.syntax.encoded-octets.not-utf8` |
| `"foo://h/%E3%82%A2?%F0%9F%98%80#%C3%80"` | `rfc3986.syntax` | path `"/%E3%82%A2"`, query `"%F0%9F%98%80"`, fragment `"%C3%80"` | Encoded, the octets of non-ASCII characters are valid in the path, the query and the fragment, and stay as written. | `characters.rfc3986.syntax.encoded-octets.in-each-component` |

## `characters.non-ascii`

A path, query or fragment cannot contain a literal character outside US-ASCII. Non-ASCII data octets can be written as percent-encoded triplets.

Clauses: [RFC 3986 section-2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2); [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-2.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.5); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/é"` | `rfc3986.syntax` | parse failure | The letter U+00E9 is not in US-ASCII. | `characters.rfc3986.syntax.non-ascii.in-path` |
| `"foo://h?q=é"` | `rfc3986.syntax` | parse failure | The query grammar has no non-ASCII character either. | `characters.rfc3986.syntax.non-ascii.in-query` |
| `"foo://h#😀"` | `rfc3986.syntax` | parse failure | The fragment grammar has none either; U+1F600 also lies outside the Basic Multilingual Plane. | `characters.rfc3986.syntax.non-ascii.in-fragment` |
| `"foo://h/"` | `rfc3986.syntax` | parse failure | The input holds U+0080, the first character after US-ASCII. | `characters.rfc3986.syntax.non-ascii.first-after-ascii` |

## `characters.brackets`

Square brackets are allowed only around an IP literal, so neither one may stand in a path.

Clauses: [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/a[b"` | `rfc3986.syntax` | parse failure | The opening bracket (U+005B) is a reserved character that no path segment allows. | `characters.rfc3986.syntax.brackets.opening` |
| `"foo://h/a]b"` | `rfc3986.syntax` | parse failure | The closing bracket (U+005D) is a reserved character that no path segment allows. | `characters.rfc3986.syntax.brackets.closing` |

## `characters.excluded`

Printable ASCII characters that are neither unreserved nor reserved may not be written as themselves. The percent sign has its own rule.

Clauses: [RFC 3986 section-2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2); [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h/a\\b"` | `rfc3986.syntax` | parse failure | The backslash (U+005C) is in neither set, and it is not a second spelling of the slash. | `characters.rfc3986.syntax.excluded.backslash` |
| `"foo://h/a\|b"` | `rfc3986.syntax` | parse failure | The vertical bar (U+007C) is in neither set. | `characters.rfc3986.syntax.excluded.vertical-bar` |
| `"foo://h/a^b"` | `rfc3986.syntax` | parse failure | The caret (U+005E) is in neither set. | `characters.rfc3986.syntax.excluded.caret` |
| `"foo://h/a\u0060b"` | `rfc3986.syntax` | parse failure | The grave accent (U+0060) is in neither set. | `characters.rfc3986.syntax.excluded.grave-accent` |
| `"foo://h/a{b"` | `rfc3986.syntax` | parse failure | The opening brace (U+007B) is in neither set. | `characters.rfc3986.syntax.excluded.opening-brace` |
| `"foo://h/a}b"` | `rfc3986.syntax` | parse failure | The closing brace (U+007D) is in neither set. | `characters.rfc3986.syntax.excluded.closing-brace` |
| `"foo://h/a\"b"` | `rfc3986.syntax` | parse failure | The double quote (U+0022) is in neither set. | `characters.rfc3986.syntax.excluded.double-quote` |
| `"foo://h/a<b"` | `rfc3986.syntax` | parse failure | The less-than sign (U+003C) is in neither set. | `characters.rfc3986.syntax.excluded.less-than` |
| `"foo://h/a>b"` | `rfc3986.syntax` | parse failure | The greater-than sign (U+003E) is in neither set. | `characters.rfc3986.syntax.excluded.greater-than` |

## `characters.space-and-controls`

A literal space or control character anywhere in the input, including at either end, prevents a grammar match. This profile checks the whole string without trimming it.

Clauses: [RFC 3986 section-2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2); [RFC 3986 section-3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3); [RFC 3986 section-3.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.1); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `" foo://h/"` | `rfc3986.syntax` | parse failure | A scheme starts with a letter, so the leading space matches nothing. | `characters.rfc3986.syntax.space-and-controls.leading-space` |
| `"foo://h/ "` | `rfc3986.syntax` | parse failure | The space belongs to the path, which does not allow it. | `characters.rfc3986.syntax.space-and-controls.trailing-space` |
| `"foo://h/a\n"` | `rfc3986.syntax` | parse failure | The final line feed belongs to the path; a pattern that ends in $ may overlook it. | `characters.rfc3986.syntax.space-and-controls.trailing-line-feed` |
| `"foo://h/a\tb"` | `rfc3986.syntax` | parse failure | A tab in the path is an error, not a character to drop. | `characters.rfc3986.syntax.space-and-controls.tab-inside` |
| `"foo:\r\n//h/"` | `rfc3986.syntax` | parse failure | The two slashes would introduce an authority only if they came right after the colon. Neither a carriage return nor a line feed can start a path. | `characters.rfc3986.syntax.space-and-controls.line-break-after-scheme` |
| `"foo://h/a\u001fb"` | `rfc3986.syntax` | parse failure | The input holds U+001F, the last control before the space. | `characters.rfc3986.syntax.space-and-controls.last-c0-control` |
| `"foo://h/ab"` | `rfc3986.syntax` | parse failure | The input holds U+007F, the control after the printable characters. | `characters.rfc3986.syntax.space-and-controls.delete` |
