<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Where the authority ends

Split URI references with and without an authority. Preserve the spelling of each part, including delimiters that introduce empty components.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Scheme-specific restrictions on hosts and ports.
- Validation of the address inside brackets, covered by the ip-literals family.
- Normalization and resolution.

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
| `rfc3986.syntax` | parse | Split a URI by the generic syntax. Nothing is normalized or resolved. |

## `authority.boundaries`

Two initial slashes after the scheme or at the start of a relative reference introduce the authority. It ends at the next slash, question mark, number sign or end of input. Its host can be empty.

Clauses: [RFC 3986 section-3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3); [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-3.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5); [RFC 3986 section-4.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-4.2); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `""`, query `null`, fragment `null` | // is present, so the authority is defined and empty, and so is its host. | `parse-authority-001` |
| `"//"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `""`, query `null`, fragment `null` | Without a scheme the two slashes still introduce an empty authority. | `parse-authority-002` |
| `"foo:///"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `"/"`, query `null`, fragment `null` | The authority is empty and the third slash starts the path. | `parse-authority-003` |
| `"foo:////a"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `"//a"`, query `null`, fragment `null` | With an authority, here an empty one, the path may start with //. | `parse-authority-004` |
| `"////"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `"//"`, query `null`, fragment `null` | An empty authority followed by the path //. | `parse-authority-005` |
| `"foo:/"` | `rfc3986.syntax` | userinfo `null`, host `null`, port `null`, path `"/"`, query `null`, fragment `null` | One slash is a path, not the start of an authority. | `parse-authority-006` |
| `"foo://h//"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `null`, path `"//"`, query `null`, fragment `null` | Path-abempty allows empty segments from the start. | `parse-authority-007` |
| `"foo://?q"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `""`, query `"q"`, fragment `null` | The ? ends an empty authority. | `parse-authority-008` |
| `"//?#"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `null`, path `""`, query `""`, fragment `""` | Authority, query and fragment are all present and all empty. | `parse-authority-009` |
| `"foo://h?a/b@c:1"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `null`, path `""`, query `"a/b@c:1"`, fragment `null` | The authority ended at the ?, so the slash, @ and colon are query data. | `parse-authority-010` |
| `"foo://h#a/b@c?d"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `null`, path `""`, query `null`, fragment `"a/b@c?d"` | The # ends the authority, and a later ? is part of the fragment. | `parse-authority-011` |
| `"foo://a/b@c:80"` | `rfc3986.syntax` | userinfo `null`, host `"a"`, port `null`, path `"/b@c:80"`, query `null`, fragment `null` | The slash comes before the @, so "a" is the host, not user information. | `parse-authority-012` |
| `"foo:/a//b@c"` | `rfc3986.syntax` | userinfo `null`, host `null`, port `null`, path `"/a//b@c"`, query `null`, fragment `null` | Only // directly after the scheme starts an authority. | `parse-authority-013` |
| `"foo:a//b"` | `rfc3986.syntax` | userinfo `null`, host `null`, port `null`, path `"a//b"`, query `null`, fragment `null` | // inside a rootless path is an empty segment. | `parse-authority-014` |

## `authority.userinfo`

A single unescaped @ separates user information from the host. Colons can occur in user information. Escaped delimiters remain data.

Clauses: [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-3.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.1); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.1); [RFC 3986 section-2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.2); [RFC 3986 section-2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-2.4)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://u:p:w@h:1"` | `rfc3986.syntax` | userinfo `"u:p:w"`, host `"h"`, port `"1"`, path `""`, query `null`, fragment `null` | Userinfo may hold several colons. The port colon comes after the host. | `parse-userinfo-001` |
| `"foo://@h/"` | `rfc3986.syntax` | userinfo `""`, host `"h"`, port `null`, path `"/"`, query `null`, fragment `null` | The @ is there, so the userinfo is empty, not absent. | `parse-userinfo-002` |
| `"foo://u@"` | `rfc3986.syntax` | userinfo `"u"`, host `""`, port `null`, path `""`, query `null`, fragment `null` | Nothing follows the @, so the host is empty. | `parse-userinfo-003` |
| `"foo://:@:/"` | `rfc3986.syntax` | userinfo `":"`, host `""`, port `""`, path `"/"`, query `null`, fragment `null` | Userinfo is a single colon, the host is empty and so is the port. | `parse-userinfo-004` |
| `"//@:?"` | `rfc3986.syntax` | userinfo `""`, host `""`, port `""`, path `""`, query `""`, fragment `null` | Userinfo, host, port and query are all present and empty. | `parse-userinfo-005` |
| `"foo://u:@h:/"` | `rfc3986.syntax` | userinfo `"u:"`, host `"h"`, port `""`, path `"/"`, query `null`, fragment `null` | The colon before the @ is part of the userinfo. The one after the host announces an empty port. | `parse-userinfo-006` |
| `"foo://a@b@c/"` | `rfc3986.syntax` | parse failure | Neither userinfo nor reg-name may contain a second @. | `parse-userinfo-007` |
| `"foo://a%40b%3a%2F@c/"` | `rfc3986.syntax` | userinfo `"a%40b%3a%2F"`, host `"c"`, port `null`, path `"/"`, query `null`, fragment `null` | Encoded delimiters are data and do not split the userinfo. | `parse-userinfo-008` |
| `"foo://-._~!$&'()*+,;=:@h"` | `rfc3986.syntax` | userinfo `"-._~!$&'()*+,;=:"`, host `"h"`, port `null`, path `""`, query `null`, fragment `null` | All marks of unreserved, all sub-delims and the colon are allowed in userinfo. | `parse-userinfo-009` |
| `"foo://u/x@h"` | `rfc3986.syntax` | userinfo `null`, host `"u"`, port `null`, path `"/x@h"`, query `null`, fragment `null` | A slash cannot be part of the userinfo. It ends the authority. | `parse-userinfo-010` |
| `"foo://u?x@h"` | `rfc3986.syntax` | userinfo `null`, host `"u"`, port `null`, path `""`, query `"x@h"`, fragment `null` | A ? cannot be part of the userinfo. It ends the authority. | `parse-userinfo-011` |
| `"foo://example.com:80@other.example/"` | `rfc3986.syntax` | userinfo `"example.com:80"`, host `"other.example"`, port `null`, path `"/"`, query `null`, fragment `null` | What looks like a host and a port is userinfo, because an @ follows. | `parse-userinfo-012` |
| `"foo://192.0.2.1@[::1]:9"` | `rfc3986.syntax` | userinfo `"192.0.2.1"`, host `"[::1]"`, port `"9"`, path `""`, query `null`, fragment `null` | An address before the @ is userinfo. The host is the bracketed literal. | `parse-userinfo-013` |
| `"foo://[::1]@h/"` | `rfc3986.syntax` | parse failure | Brackets are allowed only around the host, not in userinfo. | `parse-userinfo-014` |
| `"foo://u%@h/"` | `rfc3986.syntax` | parse failure | A percent sign needs two hexadecimal digits after it. | `parse-userinfo-015` |
| `"foo://u%4@h/"` | `rfc3986.syntax` | parse failure | One digit is not enough, and @ is not a hexadecimal digit. | `parse-userinfo-016` |
| `"foo://a\\@b/"` | `rfc3986.syntax` | parse failure | The backslash is not allowed in userinfo or anywhere else. | `parse-userinfo-017` |
| `"foo://ü@h/"` | `rfc3986.syntax` | parse failure | A character outside ASCII must be percent-encoded. | `parse-userinfo-018` |

## `authority.port`

A colon after the host introduces a port of zero or more ASCII digits. Keep the digits as written, including leading zeros.

Clauses: [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-3.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.2); [RFC 3986 section-3.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2.3); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"foo://h:/"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `""`, path `"/"`, query `null`, fragment `null` | The colon is there, so the port is empty, not absent. | `parse-port-001` |
| `"foo://h:0"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `"0"`, path `""`, query `null`, fragment `null` | Zero is a digit like any other. | `parse-port-002` |
| `"foo://h:0080/"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `"0080"`, path `"/"`, query `null`, fragment `null` | Leading zeros are allowed and kept. | `parse-port-003` |
| `"foo://h:65536/"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `"65536"`, path `"/"`, query `null`, fragment `null` | The grammar sets no upper limit. | `parse-port-004` |
| `"foo://h:123456789012345678901234567890/"` | `rfc3986.syntax` | userinfo `null`, host `"h"`, port `"123456789012345678901234567890"`, path `"/"`, query `null`, fragment `null` | Any number of digits matches, so the port has to be kept as text. | `parse-port-005` |
| `"foo://:80"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `"80"`, path `""`, query `null`, fragment `null` | An empty host may have a port. | `parse-port-006` |
| `"foo://:"` | `rfc3986.syntax` | userinfo `null`, host `""`, port `""`, path `""`, query `null`, fragment `null` | Host and port are both empty, and the port is present. | `parse-port-007` |
| `"foo://h:-1/"` | `rfc3986.syntax` | parse failure | A sign is not a digit. | `parse-port-008` |
| `"foo://h:+80/"` | `rfc3986.syntax` | parse failure | A plus sign is not a digit. | `parse-port-009` |
| `"foo://h:8o/"` | `rfc3986.syntax` | parse failure | A letter is not a digit, and no @ follows that would make it userinfo. | `parse-port-010` |
| `"foo://h::80/"` | `rfc3986.syntax` | parse failure | A second colon cannot occur in a registered name or in port digits. | `parse-port-011` |
| `"foo://h:80:/"` | `rfc3986.syntax` | parse failure | A second colon fits neither host nor port. | `parse-port-012` |
| `"foo://h:%38%30/"` | `rfc3986.syntax` | parse failure | A port takes no percent-encoding. | `parse-port-013` |
| `"foo://h: 80/"` | `rfc3986.syntax` | parse failure | A space is not a digit. | `parse-port-014` |
| `"foo://h:８０/"` | `rfc3986.syntax` | parse failure | Full-width digits are not DIGIT, which is %x30-39. | `parse-port-015` |
| `"foo://[::1]:80a/"` | `rfc3986.syntax` | parse failure | The rule for the port also holds after a literal. | `parse-port-016` |
