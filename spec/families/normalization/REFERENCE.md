<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Syntax-based normalization

Normalize the whole URI and recompose it. These cases give the same answer with or without default port removal and the slash for an empty path after a host.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Scheme-specific normalization and equivalence comparisons.
- Partial normalization and answers that depend on the order of the steps.

Evidence: normative derivation, revision 1, 2026-12-31, by agent from RFC 3986, checked against an independent implementation of the clauses by an agent on another provider's model; no person has reviewed these expectations yet.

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
| `rfc3986.normalized` | serialize | Syntax-based normalization (section 6.2.2) of a URI, then recomposition. |

## `normalization.combined`

Apply all three syntax-based steps before recomposing the URI.

Clauses: [RFC 3986 section-6.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"eXAMPLE://a/./b/../b/%63/%7bfoo%7d"` | `rfc3986.normalized` | serialized `"example://a/b/c/%7Bfoo%7D"` | All three steps of the syntax are needed to reach the other form of the example. | `normalize-rfc-001` |

## `normalization.case`

Lowercase the scheme and host, uppercase the hex digits of escapes and preserve case in the other components.

Clauses: [RFC 3986 section-6.2.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.1); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"HTTP://www.EXAMPLE.com/"` | `rfc3986.normalized` | serialized `"http://www.example.com/"` | Scheme and host go to lowercase. | `normalize-rfc-002` |
| `"http://a/%3a"` | `rfc3986.normalized` | serialized `"http://a/%3A"` | The digits of a triplet go to uppercase. | `normalize-rfc-003` |
| `"foo://%c3%89X.Example/"` | `rfc3986.normalized` | serialized `"foo://%C3%89x.example/"` | Host letters become lowercase and hex digits in escapes become uppercase. | `normalize-case-002` |
| `"foo://[2001:DB8::ABCD]:1/A"` | `rfc3986.normalized` | serialized `"foo://[2001:db8::abcd]:1/A"` | Hexadecimal addresses are written in lowercase. | `normalize-case-003` |
| `"foo://[V1F.Ab:C]/"` | `rfc3986.normalized` | serialized `"foo://[v1f.ab:c]/"` | The case rule for hosts also applies to an IPvFuture literal. | `normalize-case-004` |
| `"Foo:HTTP://EXAMPLE.com/"` | `rfc3986.normalized` | serialized `"foo:HTTP://EXAMPLE.com/"` | What looks like a second URI is the path and keeps its case. | `normalize-case-006` |
| `"foo://A@B/C"` | `rfc3986.normalized` | serialized `"foo://A@b/C"` | The userinfo is case-sensitive, the host is not. | `normalize-case-007` |

## `normalization.percent`

Decode escapes for unreserved characters once. Preserve all other escapes with uppercase hex digits.

Clauses: [RFC 3986 section-6.2.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.1); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2); [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.3); [RFC 3986 section-2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.4); [RFC 3986 section-2.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"http://h/Laguna%20Beach"` | `rfc3986.normalized` | serialized `"http://h/Laguna%20Beach"` | A space is not unreserved, so it stays encoded. | `normalize-rfc-011` |
| `"http://h/%7E"` | `rfc3986.normalized` | serialized `"http://h/~"` | The tilde may be decoded at any time. | `normalize-rfc-012` |
| `"http://a/%41%5a%61%7A%30%39%2D%2e%5f%7E"` | `rfc3986.normalized` | serialized `"http://a/AZaz09-._~"` | These are the first and last of each range and the four marks. | `normalize-percent-001` |
| `"http://a/%40%5B%60%7B%2F%3A%5E%7F"` | `rfc3986.normalized` | serialized `"http://a/%40%5B%60%7B%2F%3A%5E%7F"` | These are the neighbors of the ranges, none of them unreserved. | `normalize-percent-002` |
| `"http://a/%21%24%26%27%28%29%2A%2B%2C%3B%3D"` | `rfc3986.normalized` | serialized `"http://a/%21%24%26%27%28%29%2A%2B%2C%3B%3D"` | Reserved characters are protected from normalization. | `normalize-percent-003` |
| `"http://a/!$&'()*+,;=:@"` | `rfc3986.normalized` | serialized `"http://a/!$&'()*+,;=:@"` | Raw reserved characters are not encoded either. | `normalize-percent-004` |
| `"http://a/%2541"` | `rfc3986.normalized` | serialized `"http://a/%2541"` | %25 stays, because a percent sign is not unreserved. | `normalize-percent-005` |
| `"http://a/%25%34%31"` | `rfc3986.normalized` | serialized `"http://a/%2541"` | The digits are decoded once. The new text %2541 is not decoded again. | `normalize-percent-006` |
| `"http://a/%45x"` | `rfc3986.normalized` | serialized `"http://a/Ex"` | In a path the decoded letter keeps its case. | `normalize-percent-009` |
| `"http://192.0.2.%31/"` | `rfc3986.normalized` | serialized `"http://192.0.2.1/"` | Decoding the final digit gives the spelling of an IPv4 address. | `normalize-percent-010` |
| `"http://a/?%61=%26&%62#%2D%23"` | `rfc3986.normalized` | serialized `"http://a/?a=%26&b#-%23"` | Query and fragment are decoded by the same rule. | `normalize-percent-012` |
| `"http://a/%c3%a9"` | `rfc3986.normalized` | serialized `"http://a/%C3%A9"` | Octets outside ASCII are not unreserved and stay encoded. | `normalize-percent-013` |
| `"http://a/%d3%81%87"` | `rfc3986.normalized` | serialized `"http://a/%D3%81%87"` | Octets that are not UTF-8 are kept as well. | `normalize-percent-014` |
| `"http://a%2eb%2Fc/"` | `rfc3986.normalized` | serialized `"http://a.b%2Fc/"` | In a host the period is decoded and the slash is not. | `normalize-percent-015` |
| `"http://a/b?c%3dd%23e"` | `rfc3986.normalized` | serialized `"http://a/b?c%3Dd%23e"` | Decoding = or # would change what the query says or where it ends. | `normalize-percent-016` |

## `normalization.dots`

Remove complete dot segments from the path alone. An encoded slash stays inside its segment.

Clauses: [RFC 3986 section-6.2.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.1); [RFC 3986 section-6.2.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.2); [RFC 3986 section-6.2.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-6.2.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"http://h/a/b/c/./../../g"` | `rfc3986.normalized` | serialized `"http://h/a/g"` | The path is the first worked example of the algorithm. | `normalize-rfc-009` |
| `"x:mid/content=5/../6"` | `rfc3986.normalized` | serialized `"x:mid/6"` | The path is the second worked example of the algorithm. | `normalize-rfc-010` |
| `"http://a/.."` | `rfc3986.normalized` | serialized `"http://a/"` | Dot segments are removed from a full URI too. | `normalize-dots-001` |
| `"http://a/../../b/./"` | `rfc3986.normalized` | serialized `"http://a/b/"` | Spare ".." disappear, and the final "." leaves a slash. | `normalize-dots-002` |
| `"http://a/b/.."` | `rfc3986.normalized` | serialized `"http://a/"` | Removing b leaves the root. | `normalize-dots-003` |
| `"http://a/.../..b/c../.d"` | `rfc3986.normalized` | serialized `"http://a/.../..b/c../.d"` | No segment here is exactly "." or "..". | `normalize-dots-004` |
| `"http://a/b//../c"` | `rfc3986.normalized` | serialized `"http://a/b/c"` | ".." removes the empty segment. | `normalize-dots-005` |
| `"http://a/b/..//c"` | `rfc3986.normalized` | serialized `"http://a//c"` | The path left over starts with //, which the authority allows. | `normalize-dots-006` |
| `"http://a//.."` | `rfc3986.normalized` | serialized `"http://a/"` | The empty first segment is removed. | `normalize-dots-007` |
| `"http://a/b/../?x/../y#z/./w"` | `rfc3986.normalized` | serialized `"http://a/?x/../y#z/./w"` | Only the path loses dot segments. The query and fragment stay intact. | `normalize-dots-008` |
| `"http://a/b%2fc/../d"` | `rfc3986.normalized` | serialized `"http://a/d"` | "b%2Fc" is one segment, so one ".." removes all of it. | `normalize-dots-013` |
| `"http://a/b/..%2fc"` | `rfc3986.normalized` | serialized `"http://a/b/..%2Fc"` | The slash stays encoded, so "..%2Fc" is not a dot segment. | `normalize-dots-014` |
| `"x:a/../b"` | `rfc3986.normalized` | serialized `"x:/b"` | The slash that replaced "/../" stays, so the path gains a root. | `normalize-dots-015` |
| `"x:./a"` | `rfc3986.normalized` | serialized `"x:a"` | A leading "./" is dropped. | `normalize-dots-016` |
| `"x:.."` | `rfc3986.normalized` | serialized `"x:"` | A path that is only ".." becomes empty. | `normalize-dots-017` |
| `"x:a/.."` | `rfc3986.normalized` | serialized `"x:/"` | Removing a leaves the slash that replaced "/..". | `normalize-dots-018` |
| `"x:../a:b"` | `rfc3986.normalized` | serialized `"x:a:b"` | After the scheme a first segment with a colon is fine. | `normalize-dots-019` |
