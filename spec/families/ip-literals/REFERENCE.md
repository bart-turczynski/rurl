<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# IP literals

Which bracketed hosts match the RFC 3986 grammar for IPv6 addresses and future IP literal formats.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- The WHATWG URL Standard, whose IPv6 parser has its own rules and which knows no IPvFuture.
- The host's kind and its value, because the profile has no field for them. Every success checks the path. The empty-port case also checks the query.
- Whether two spellings are the same address, and the recommended spelling.
- IPv4 addresses and registered names outside brackets.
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

## `literals.brackets`

The brackets and the IPv6 address or IPvFuture literal inside them make up the whole host. Within the authority, user information followed by @ may precede the host. A colon and a port, which may be empty, may follow it. An IPv6 host requires brackets.

Clauses: [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-3.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.1); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-3.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.3); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[192.0.2.1]/"` | `rfc3986.syntax` | parse failure | An IPv4 address stands without brackets, and it is neither of the two forms inside them. | `literals.rfc3986.syntax.brackets.ipv4-inside` |
| `"foo://[]/"` | `rfc3986.syntax` | parse failure | Neither form inside the brackets can be empty. | `literals.rfc3986.syntax.brackets.empty` |
| `"foo://[example.com]/"` | `rfc3986.syntax` | parse failure | The text example.com matches neither IPv6address nor IPvFuture. Square brackets rule out interpreting the host as a registered name. | `literals.rfc3986.syntax.brackets.name-inside` |
| `"foo://[::1/"` | `rfc3986.syntax` | parse failure | The closing bracket is part of the literal, and the authority ends without one. | `literals.rfc3986.syntax.brackets.unclosed` |
| `"foo://::1/"` | `rfc3986.syntax` | parse failure | Without brackets this can only be a registered name and a port, and neither may hold a colon. | `literals.rfc3986.syntax.brackets.missing` |
| `"foo://[::1]a/"` | `rfc3986.syntax` | parse failure | The a follows the closing bracket within the authority, where only a colon followed by a port is allowed. | `literals.rfc3986.syntax.brackets.text-after` |
| `"foo://a[::1]/"` | `rfc3986.syntax` | parse failure | A registered name takes no bracket, and an IP literal starts with one. | `literals.rfc3986.syntax.brackets.text-before` |
| `"foo://[ ::1]/"` | `rfc3986.syntax` | parse failure | Neither form allows a space, and the syntax has no step that trims one. | `literals.rfc3986.syntax.brackets.space-inside` |
| `"foo://[v1.a/b]/"` | `rfc3986.syntax` | parse failure | The first slash ends the authority, even inside brackets, so the literal is never closed. | `literals.rfc3986.syntax.brackets.slash-inside` |
| `"foo://u@[2001:DB8::A]:?q"` | `rfc3986.syntax` | path `""`, query `"q"` | The colon after the bracket introduces a port, which may be empty; the path is empty too, and the question mark starts the query. | `literals.rfc3986.syntax.brackets.userinfo-and-empty-port` |

## `literals.ipv6-digits`

An IPv6 address has eight 16-bit pieces. Each piece written in hexadecimal has one to four digits. Letters may be uppercase or lowercase, and leading zeros are allowed.

Clauses: [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[0:00:000:0000:abcd:ABCD:aBcD:9]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | The pieces have one, two, three and four digits, in lower, upper and mixed case. | `literals.rfc3986.syntax.ipv6-digits.one-to-four` |
| `"foo://[12345::]/"` | `rfc3986.syntax` | parse failure | A piece has at most four digits. | `literals.rfc3986.syntax.ipv6-digits.five` |
| `"foo://[::00001]/"` | `rfc3986.syntax` | parse failure | Leading zeros count as digits, so a small value does not make five of them valid. | `literals.rfc3986.syntax.ipv6-digits.five-with-zeros` |
| `"foo://[::g]/"` | `rfc3986.syntax` | parse failure | The letter g is not a hexadecimal digit. | `literals.rfc3986.syntax.ipv6-digits.not-hexadecimal` |
| `"foo://[::%31]/"` | `rfc3986.syntax` | parse failure | The IPv6 grammar has no percent-encoding, not even for a digit. | `literals.rfc3986.syntax.ipv6-digits.percent-encoded` |

## `literals.ipv6-count`

Without an elision an IPv6 address has exactly eight pieces.

Clauses: [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[1:2:3:4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Eight pieces fill the 128 bits. | `literals.rfc3986.syntax.ipv6-count.eight` |
| `"foo://[1:2:3:4:5:6:7]/"` | `rfc3986.syntax` | parse failure | Seven pieces without an elision are one too few. | `literals.rfc3986.syntax.ipv6-count.seven` |
| `"foo://[1:2:3:4:5:6:7:8:9]/"` | `rfc3986.syntax` | parse failure | Nine pieces are one too many. | `literals.rfc3986.syntax.ipv6-count.nine` |

## `literals.ipv6-elision`

A double colon (::) may appear once, at the start, in the middle or at the end. It stands for one or more consecutive 16-bit pieces whose value is zero. A single colon separates adjacent parts of the address.

Clauses: [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[1::2::3]/"` | `rfc3986.syntax` | parse failure | Every alternative of the grammar has at most one elision. | `literals.rfc3986.syntax.ipv6-elision.twice` |
| `"foo://[:::]/"` | `rfc3986.syntax` | parse failure | An elision is exactly two colons. | `literals.rfc3986.syntax.ipv6-elision.three-colons` |
| `"foo://[:1:2:3:4:5:6:7]/"` | `rfc3986.syntax` | parse failure | A piece must stand before a single colon. | `literals.rfc3986.syntax.ipv6-elision.single-colon-first` |
| `"foo://[1:2:3:4:5:6:7:]/"` | `rfc3986.syntax` | parse failure | A piece must stand after a single colon. | `literals.rfc3986.syntax.ipv6-elision.single-colon-last` |

## `literals.ipv6-elision-count`

An elision replaces at least one piece, so at most seven are written. The grammar has one alternative for each number of pieces after the elision and gives each its own limit before it. The cases hold the fewest, the most and one too many.

Clauses: [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[::2:3:4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | With seven pieces after it, the elision stands for the first one. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-7` |
| `"foo://[1::2:3:4:5:6:7:8]/"` | `rfc3986.syntax` | parse failure | One piece before the elision and seven after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-1-7` |
| `"foo://[::3:4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when six pieces follow it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-6` |
| `"foo://[1::3:4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | One piece before the elision and six after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-1-6` |
| `"foo://[1:2::3:4:5:6:7:8]/"` | `rfc3986.syntax` | parse failure | Two pieces before the elision and six after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-2-6` |
| `"foo://[::4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when five pieces follow it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-5` |
| `"foo://[1:2::4:5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Two pieces before the elision and five after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-2-5` |
| `"foo://[1:2:3::4:5:6:7:8]/"` | `rfc3986.syntax` | parse failure | Three pieces before the elision and five after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-3-5` |
| `"foo://[::5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when four pieces follow it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-4` |
| `"foo://[1:2:3::5:6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Three pieces before the elision and four after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-3-4` |
| `"foo://[1:2:3:4::5:6:7:8]/"` | `rfc3986.syntax` | parse failure | Four pieces before the elision and four after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-4-4` |
| `"foo://[::6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when three pieces follow it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-3` |
| `"foo://[1:2:3:4::6:7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Four pieces before the elision and three after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-4-3` |
| `"foo://[1:2:3:4:5::6:7:8]/"` | `rfc3986.syntax` | parse failure | Five pieces before the elision and three after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-5-3` |
| `"foo://[::7:8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when two pieces follow it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-2` |
| `"foo://[1:2:3:4:5::1.2.3.4]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Five pieces before the elision and the dotted address, which counts as two, leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-5-2` |
| `"foo://[1:2:3:4:5:6::7:8]/"` | `rfc3986.syntax` | parse failure | Six pieces before the elision and two after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-6-2` |
| `"foo://[::1]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Nothing has to stand before the elision when one piece follows it. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-1` |
| `"foo://[1:2:3:4:5:6::8]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Six pieces before the elision and one after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-6-1` |
| `"foo://[1:2:3:4:5:6:7::8]/"` | `rfc3986.syntax` | parse failure | Seven pieces before the elision and one after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-7-1` |
| `"foo://[::]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | The elision stands for all eight pieces. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-0` |
| `"foo://[1:2:3:4:5:6:7::]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Seven pieces before the elision and none after it leave exactly one piece to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-7-0` |
| `"foo://[1:2:3:4:5:6:7:8::]/"` | `rfc3986.syntax` | parse failure | Eight pieces before the elision and none after it leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-8-0` |
| `"foo://[::1:2:3:4:5:6:7:8]/"` | `rfc3986.syntax` | parse failure | Eight pieces after the elision leave nothing to elide. | `literals.rfc3986.syntax.ipv6-elision-count.pieces-0-8` |

## `literals.ipv6-ipv4-tail`

The last two pieces of an IPv6 address may be written as one dotted IPv4 address: four numbers from 0 to 255 without leading zeros. It counts as two pieces and stands only at the end.

Clauses: [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[::ffff:192.0.2.1]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | The dotted address takes the place of the last two pieces. | `literals.rfc3986.syntax.ipv6-ipv4-tail.after-elision` |
| `"foo://[1:2:3:4:5:6:1.2.3.4]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | Six pieces and the dotted address, which counts as two, make eight. | `literals.rfc3986.syntax.ipv6-ipv4-tail.after-six` |
| `"foo://[1:2:3:4:5:6:7:1.2.3.4]/"` | `rfc3986.syntax` | parse failure | Seven pieces and the dotted address make nine. | `literals.rfc3986.syntax.ipv6-ipv4-tail.after-seven` |
| `"foo://[1:2:3:4:5:6::1.2.3.4]/"` | `rfc3986.syntax` | parse failure | Six pieces and the dotted address already make eight and leave nothing to elide. | `literals.rfc3986.syntax.ipv6-ipv4-tail.six-and-elision` |
| `"foo://[::1.2.3.256]/"` | `rfc3986.syntax` | parse failure | The last number is 256. The largest decimal octet is 255. | `literals.rfc3986.syntax.ipv6-ipv4-tail.number-256` |
| `"foo://[::1.2.3.04]/"` | `rfc3986.syntax` | parse failure | A number other than 0 starts with a digit from 1 to 9. | `literals.rfc3986.syntax.ipv6-ipv4-tail.leading-zero` |
| `"foo://[::1.2.3]/"` | `rfc3986.syntax` | parse failure | The dotted form has exactly four numbers. | `literals.rfc3986.syntax.ipv6-ipv4-tail.three-numbers` |
| `"foo://[1.2.3.4::]/"` | `rfc3986.syntax` | parse failure | A dotted address can only take the place of the last two pieces, and here an elision follows it. | `literals.rfc3986.syntax.ipv6-ipv4-tail.at-the-start` |
| `"foo://[::1.2.3.4:5]/"` | `rfc3986.syntax` | parse failure | Nothing may follow the dotted address inside the brackets. | `literals.rfc3986.syntax.ipv6-ipv4-tail.piece-after` |

## `literals.ipv6-zone`

The syntax has no zone identifiers, whether the percent sign before one is encoded or not.

Clauses: [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[fe80::1%25eth0]/"` | `rfc3986.syntax` | parse failure | The syntax does not support zone identifiers, so nothing may follow the address before the closing bracket. | `literals.rfc3986.syntax.ipv6-zone.encoded-percent` |
| `"foo://[fe80::1%eth0]/"` | `rfc3986.syntax` | parse failure | A bare percent sign starts no zone either, and it is not a triplet. | `literals.rfc3986.syntax.ipv6-zone.bare-percent` |

## `literals.ipvfuture`

An IPvFuture literal is a "v" in either case, one or more hexadecimal digits, a period, and one or more unreserved characters, sub-delimiters or colons. It takes no percent-encoding.

Clauses: [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-3.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.1); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://[v1.a]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | One digit, the period and one character are enough. | `literals.rfc3986.syntax.ipvfuture.shortest` |
| `"foo://[V1F.Ab:C]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | The version flag is case-insensitive, and the hexadecimal digits after it may be uppercase too. | `literals.rfc3986.syntax.ipvfuture.letter-case` |
| `"foo://[vaF09.-._~!$&'()*+,;=::]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | After the period every punctuation mark of the unreserved set, every sub-delimiter and the colon are allowed. | `literals.rfc3986.syntax.ipvfuture.every-character` |
| `"foo://[v6.::1]/"` | `rfc3986.syntax` | path `"/"`, query not asserted | The grammar accepts it, although an implementation must not write an IPv6 address with a version flag. | `literals.rfc3986.syntax.ipvfuture.ipv6-text` |
| `"foo://[v1.]/"` | `rfc3986.syntax` | parse failure | At least one character must follow the period. | `literals.rfc3986.syntax.ipvfuture.nothing-after-period` |
| `"foo://[v.a]/"` | `rfc3986.syntax` | parse failure | At least one hexadecimal digit must follow the v. | `literals.rfc3986.syntax.ipvfuture.no-version-digit` |
| `"foo://[vg.a]/"` | `rfc3986.syntax` | parse failure | The letter g is not a hexadecimal digit. | `literals.rfc3986.syntax.ipvfuture.version-not-hexadecimal` |
| `"foo://[v1]/"` | `rfc3986.syntax` | parse failure | The period and what follows it are not optional. | `literals.rfc3986.syntax.ipvfuture.no-period` |
| `"foo://[1.a]/"` | `rfc3986.syntax` | parse failure | Without the v it is not IPvFuture, and a period cannot stand in a piece of an IPv6 address. | `literals.rfc3986.syntax.ipvfuture.no-flag` |
| `"foo://[v1.%41]/"` | `rfc3986.syntax` | parse failure | Unlike a registered name, IPvFuture has no percent-encoding. | `literals.rfc3986.syntax.ipvfuture.percent-encoded` |
| `"foo://[v1.a@b]/"` | `rfc3986.syntax` | parse failure | The at sign is not allowed in the literal, and as the end of the user information it would leave a bracket there. | `literals.rfc3986.syntax.ipvfuture.at-sign` |
