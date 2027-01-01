<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->
<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->

# Resolving URI references

Resolve a reference against a base URI and compare the entire target. The profile uses strict resolution even when the reference repeats the scheme of the base. It leaves the base as written before applying the algorithm.

Each row is a case that an implementation can run; none of it was read from an implementation. `null` is a component that is absent, `""` one that is present and empty. The format is in [the suite's README](../../README.md).

Not covered:

- Optional normalization of the base and non-strict handling of a repeated scheme.
- Invalid bases and scheme-specific processing of the target URI.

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
| `rfc3986.resolve` | resolve | Strict reference resolution (section 5.2) with the base as written, then recomposition (section 5.3). |

## `resolution.normal`

Resolve the normal examples in section 5.4.1, including the empty reference, parameters, queries and fragments.

Clauses: [RFC 3986 section-5.4.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.4.1); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"g:h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:h"` | The reference has its own scheme, so nothing comes from the base. | `resolve-rfc-001` |
| `"g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g"` | "g" replaces the last segment of the base path. | `resolve-rfc-002` |
| `"./g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g"` | The segment "." is removed. | `resolve-rfc-003` |
| `"g/"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/"` | The final slash is kept. | `resolve-rfc-004` |
| `"/g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | An absolute path replaces the whole path. | `resolve-rfc-005` |
| `"//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g"` | A new authority with an empty path. No slash is added. | `resolve-rfc-006` |
| `"?y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?y"` | The path is empty, so the base path stays and the query changes. | `resolve-rfc-007` |
| `"g?y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?y"` | Path merged, query from the reference. | `resolve-rfc-008` |
| `"#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?q#s"` | Path and query both come from the base. | `resolve-rfc-009` |
| `"g#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g#s"` | The base query is dropped, because the reference has a path. | `resolve-rfc-010` |
| `"g?y#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?y#s"` | Query and fragment from the reference. | `resolve-rfc-011` |
| `";x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/;x"` | ";x" is an ordinary segment, not a parameter added to "d". | `resolve-rfc-012` |
| `"g;x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g;x"` | The parameter is part of the segment. | `resolve-rfc-013` |
| `"g;x?y#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g;x?y#s"` | The last segment, query and fragment come from the reference. | `resolve-rfc-014` |
| `""` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?q"` | An empty reference gives the base. | `resolve-rfc-015` |
| `"."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/"` | "/." at the end becomes "/". | `resolve-rfc-016` |
| `"./"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/"` | "/./" becomes "/". | `resolve-rfc-017` |
| `".."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/"` | "/.." at the end becomes "/" and takes away one segment. | `resolve-rfc-018` |
| `"../"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/"` | The same with a slash. | `resolve-rfc-019` |
| `"../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/g"` | One level up. | `resolve-rfc-020` |
| `"../.."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/"` | Two levels up reach the root. | `resolve-rfc-021` |
| `"../../"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/"` | The same with a slash. | `resolve-rfc-022` |
| `"../../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | Two levels up, then g. | `resolve-rfc-023` |

## `resolution.abnormal`

Resolve the abnormal examples in section 5.4.2. Keep the query and fragment out of path processing and honor an explicit scheme.

Clauses: [RFC 3986 section-5.4.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.4.2); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"../../../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | The third ".." has nothing to remove and disappears. | `resolve-rfc-024` |
| `"../../../../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | Two spare ".." disappear. | `resolve-rfc-025` |
| `"/./g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | Dot segments are also removed from an absolute path. | `resolve-rfc-026` |
| `"/../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | A ".." at the root disappears. | `resolve-rfc-027` |
| `"g."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g."` | The dot is only part of a segment. | `resolve-rfc-028` |
| `".g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/.g"` | The dot is only part of a segment. | `resolve-rfc-029` |
| `"g.."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g.."` | The dots are only part of a segment. | `resolve-rfc-030` |
| `"..g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/..g"` | The dots are only part of a segment. | `resolve-rfc-031` |
| `"./../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/g"` | First "." and then ".." is removed. | `resolve-rfc-032` |
| `"./g/."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/"` | A final "." leaves the slash. | `resolve-rfc-033` |
| `"g/./h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/h"` | A "." in the middle disappears. | `resolve-rfc-034` |
| `"g/../h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/h"` | ".." removes "g". | `resolve-rfc-035` |
| `"g;x=1/./y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g;x=1/y"` | The parameter is part of its segment. | `resolve-rfc-036` |
| `"g;x=1/../y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/y"` | ".." removes the segment with its parameter. | `resolve-rfc-037` |
| `"g?y/./x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?y/./x"` | Dots in the query are data. | `resolve-rfc-038` |
| `"g?y/../x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?y/../x"` | Dots in the query are data. | `resolve-rfc-039` |
| `"g#s/./x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g#s/./x"` | Dots in the fragment are data. | `resolve-rfc-040` |
| `"g#s/../x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g#s/../x"` | Dots in the fragment are data. | `resolve-rfc-041` |
| `"http:g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http:g"` | A strict parser takes any scheme as the start of a full URI. | `resolve-rfc-042` |

## `resolution.empty`

With no scheme or authority and an empty reference path, inherit the base path and inherit the query only if the reference has none. Keep empty delimiters.

Clauses: [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-3.5](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.5)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"?"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?"` | The query is defined, though empty, so it replaces that of the base and its ? is written. | `resolve-empty-001` |
| `"#"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?q#"` | No query in the reference, so q stays. The empty fragment keeps its #. | `resolve-empty-002` |
| `"?#"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?#"` | Both are defined and empty. | `resolve-empty-003` |
| `"?y#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?y#s"` | The base supplies the scheme, authority and path. | `resolve-empty-004` |
| `"?a/../b"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?a/../b"` | The slashes and dots are query data and touch no path. | `resolve-empty-005` |
| `"#a/../b?c"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?q#a/../b?c"` | A ? after the # starts no query, so that of the base stays. | `resolve-empty-006` |
| `"g?"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?"` | The empty query is kept. | `resolve-empty-007` |
| `"g#"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g#"` | The empty fragment is kept and the base query is dropped. | `resolve-empty-008` |
| `"/?#"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/?#"` | Path from the reference, both delimiters kept. | `resolve-empty-009` |
| `"#f"` <br>Base `"http://a/b?"` | `rfc3986.resolve` | resolved `"http://a/b?#f"` | The empty query of the base is defined, so its ? is written. | `resolve-empty-010` |
| `""` <br>Base `"http://a/b?"` | `rfc3986.resolve` | resolved `"http://a/b?"` | An empty query is inherited like any other. | `resolve-empty-011` |
| `"g"` <br>Base `"http://a/b?"` | `rfc3986.resolve` | resolved `"http://a/g"` | The query of the base is not inherited when the reference has a path. | `resolve-empty-012` |
| `""` <br>Base `"foo://h/a?b?c/d"` | `rfc3986.resolve` | resolved `"foo://h/a?b?c/d"` | The query of the base may hold ? and /. | `resolve-empty-013` |

## `resolution.authority`

An explicit authority, even an empty one, replaces the whole base authority. Otherwise a relative reference inherits the base authority as written.

Clauses: [RFC 3986 section-3.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.2); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"//"` <br>Base `"foo://h/a?q"` | `rfc3986.resolve` | resolved `"foo://"` | The empty authority is defined and replaces h. The path is empty too. | `resolve-authority-001` |
| `"//?q"` <br>Base `"foo://h/a"` | `rfc3986.resolve` | resolved `"foo://?q"` | An empty authority and path with a query. | `resolve-authority-002` |
| `"///x"` <br>Base `"foo://h/a"` | `rfc3986.resolve` | resolved `"foo:///x"` | An empty authority replaces h and the path is /x. | `resolve-authority-003` |
| `"////x"` <br>Base `"foo://h/a"` | `rfc3986.resolve` | resolved `"foo:////x"` | The path is //x, and the empty authority keeps it readable. | `resolve-authority-004` |
| `"//g/x/../y?z#w"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g/y?z#w"` | Dot segments are removed after a new authority too. | `resolve-authority-005` |
| `"//g/.."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g/"` | ".." at the root leaves the slash and does not touch g. | `resolve-authority-006` |
| `"//g/../../h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g/h"` | Spare ".." disappear. | `resolve-authority-007` |
| `"//../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://../g"` | Here ".." is the authority, a registered name, and no segment. | `resolve-authority-008` |
| `"//g//h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g//h"` | An empty segment is kept. | `resolve-authority-009` |
| `"//u@G:/%7e"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://u@G:/%7e"` | Resolution copies the text. Case, empty port and encoding are left alone. | `resolve-authority-010` |
| `"//g?y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g?y"` | The empty path stays empty before the query. | `resolve-authority-011` |
| `"/c"` <br>Base `"http://u:p@a:81/b?q"` | `rfc3986.resolve` | resolved `"http://u:p@a:81/c"` | The whole authority is inherited, with userinfo and port. | `resolve-authority-012` |
| `"//x"` <br>Base `"http://u:p@a:81/b?q"` | `rfc3986.resolve` | resolved `"http://x"` | Nothing of the old authority stays, neither userinfo nor port. | `resolve-authority-013` |
| `"c=US"` <br>Base `"ldap://[2001:db8::7]/c=GB?objectClass?one"` | `rfc3986.resolve` | resolved `"ldap://[2001:db8::7]/c=US"` | The bracketed host stays and c=US replaces c=GB. | `resolve-authority-014` |
| `"a@h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/a@h"` | Without // this is a segment, not a user and a host. | `resolve-authority-015` |

## `resolution.scheme`

A reference with its own scheme takes nothing from the base. A colon in a later path segment or query does not introduce a scheme.

Clauses: [RFC 3986 section-3.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.1); [RFC 3986 section-4.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-4.2); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"g:"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:"` | A scheme alone is a full URI with an empty path. | `resolve-scheme-001` |
| `"g:?x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:?x"` | The base query is not used. | `resolve-scheme-002` |
| `"g:/../x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:/x"` | Dot segments are removed from a full URI as well. | `resolve-scheme-003` |
| `"g:../x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:x"` | A leading "../" of a rootless path is simply dropped. | `resolve-scheme-004` |
| `"g:."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:"` | A path that is only "." becomes empty. | `resolve-scheme-005` |
| `"g:a/./b"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:a/b"` | "/./" becomes "/". | `resolve-scheme-006` |
| `"g:a/../b"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g:/b"` | "a" goes from the output, and the slash that replaced "/../" stays before b. | `resolve-scheme-007` |
| `"g://h/a/../b?c/../d#e/../f"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"g://h/b?c/../d#e/../f"` | Only the path loses its dot segments. | `resolve-scheme-008` |
| `"http://g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://g"` | A full URI replaces everything, also with the scheme of the base. | `resolve-scheme-009` |
| `"./g:h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g:h"` | "./" protects the colon, so g is no scheme. | `resolve-scheme-010` |
| `"g/h:i"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/h:i"` | The slash comes before the colon, so there is no scheme. | `resolve-scheme-011` |
| `"?g:h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/d;p?g:h"` | The colon is in the query. | `resolve-scheme-012` |
| `"http:"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http:"` | Strictly this is a URI with an empty path. | `resolve-nonstrict-002` |
| `"http:?y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http:?y"` | Strictly nothing is taken from the base. | `resolve-nonstrict-004` |
| `"http:/g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http:/g"` | Strictly this has no authority. | `resolve-nonstrict-007` |
| `"http:../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http:g"` | Strictly the path "../g" loses its prefix. | `resolve-nonstrict-009` |
| `"x:c"` <br>Base `"x:a/b"` | `rfc3986.resolve` | resolved `"x:c"` | Strictly the reference is complete. | `resolve-nonstrict-014` |

## `resolution.dots`

Remove only complete literal dot segments. Preserve escaped characters and handle dots in the query and fragment as data.

Clauses: [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"/"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/"` | The root. | `resolve-dots-001` |
| `"/."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/"` | "/." as the whole path becomes "/". | `resolve-dots-002` |
| `"/.."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/"` | "/.." as the whole path becomes "/". | `resolve-dots-003` |
| `"/a/b/../../../c/."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/c/"` | Removing a and b reaches the root. The extra ".." disappears and the final "." leaves a slash. | `resolve-dots-004` |
| `"g/.."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/"` | Removing g leaves the slash. | `resolve-dots-005` |
| `"g/../"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/"` | The same with a slash. | `resolve-dots-006` |
| `"g/."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/"` | A final "." leaves the slash. | `resolve-dots-007` |
| `"../."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/"` | Up one level, then stay. | `resolve-dots-008` |
| `".././../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | Two levels up with a "." in between. | `resolve-dots-009` |
| `"..."` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/..."` | Three dots are an ordinary segment. | `resolve-dots-010` |
| `".../../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g"` | ".." removes the segment of three dots. | `resolve-dots-011` |
| `"..;x"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/..;x"` | "..;x" is not a complete "..". | `resolve-dots-012` |
| `"./.;x/../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g"` | ".;x" is an ordinary segment, which ".." removes. | `resolve-dots-013` |
| `"g;p/../h;q"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/h;q"` | ".." removes the segment with its parameter. | `resolve-dots-014` |
| `"..?y"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/?y"` | The query is split off before the dots are looked at. | `resolve-dots-015` |
| `"..#s"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/#s"` | The fragment is split off first. | `resolve-dots-016` |
| `"g?a/../b#c/../d"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g?a/../b#c/../d"` | Only the path is searched for dot segments. | `resolve-dots-017` |
| `"%2E%2E/g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/%2E%2E/g"` | The algorithm compares text and decodes nothing, so %2E%2E is no dot segment here. | `resolve-dots-018` |
| `".%2e/%2E/g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/.%2e/%2E/g"` | Partly encoded dots are not dot segments to the algorithm. | `resolve-dots-019` |
| `"../%2e%2E/g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/%2e%2E/g"` | The real ".." is removed, and the encoded one beside it stays. | `resolve-dots-020` |
| `"%2E%2E/../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g"` | The real ".." removes the encoded one as an ordinary segment. | `resolve-dots-021` |
| `"..%2Fg"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/..%2Fg"` | An encoded slash does not end a segment, so this is one segment. | `resolve-dots-022` |
| `"g%2F../h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g%2F../h"` | The segment is "g%2F..", which is not "..". | `resolve-dots-023` |
| `"%c3%a9/~%7e"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/%c3%a9/~%7e"` | Resolution does not normalize percent-encoding. | `resolve-dots-024` |

## `resolution.slashes`

Preserve empty segments when merging paths. A parent step can remove an empty segment.

Clauses: [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"g//../h"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c/g/h"` | ".." removes the empty segment between the two slashes, not g. | `resolve-slashes-001` |
| `"..//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b//g"` | After ".." is removed, //g remains and keeps its empty segment. | `resolve-slashes-002` |
| `".//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/b/c//g"` | "/./" becomes "/" and the next slash stays. | `resolve-slashes-003` |
| `"../..//../g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | The last ".." removes only the empty segment, which leads back to the root. | `resolve-slashes-004` |
| `"/.//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a//g"` | The path is //g, which is allowed because there is an authority. | `resolve-slashes-005` |
| `"/..//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a//g"` | The path is //g after the spare "..", and the authority is still a. | `resolve-slashes-006` |
| `"/a/..//g"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a//g"` | What remains starts with //, but g does not become a host. | `resolve-slashes-007` |
| `"/a//b///"` <br>Base `"http://a/b/c/d;p?q"` | `rfc3986.resolve` | resolved `"http://a/a//b///"` | Empty segments are not collapsed. | `resolve-slashes-008` |
| `"g"` <br>Base `"http://a/b//c"` | `rfc3986.resolve` | resolved `"http://a/b//g"` | Only the last segment is replaced. The empty one stays. | `resolve-slashes-009` |
| `"../g"` <br>Base `"http://a/b//c"` | `rfc3986.resolve` | resolved `"http://a/b/g"` | ".." removes the empty segment. | `resolve-slashes-010` |
| `"../../g"` <br>Base `"http://a/b//c"` | `rfc3986.resolve` | resolved `"http://a/g"` | The first ".." removes the empty segment and the second one b. | `resolve-slashes-011` |
| `"g"` <br>Base `"http://a//b"` | `rfc3986.resolve` | resolved `"http://a//g"` | The base path //b keeps its first slash pair. | `resolve-slashes-012` |
| `".."` <br>Base `"http://a//b"` | `rfc3986.resolve` | resolved `"http://a/"` | ".." removes the empty segment and the root remains. | `resolve-slashes-013` |

## `resolution.base`

Use the base as written. Copy the path when the reference calls for it. When merging a relative path, keep the base through its last slash or supply a slash for an authority with an empty path.

Clauses: [RFC 3986 section-5.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.1); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-3.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-3.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"g"` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a/g"` | An authority with an empty path gets a slash before the merged path. | `resolve-base-001` |
| `"g"` <br>Base `"http://a?q"` | `rfc3986.resolve` | resolved `"http://a/g"` | The query of the base does not matter for merging. | `resolve-base-002` |
| `"."` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a/"` | Merging gives "/.", which becomes "/". | `resolve-base-003` |
| `"../g"` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a/g"` | Merging gives "/../g". | `resolve-base-004` |
| `"g/.."` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a/"` | Merging gives "/g/..". | `resolve-base-005` |
| `""` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a"` | With the base as written the empty path stays empty. | `resolve-base-006` |
| `"?y"` <br>Base `"http://a"` | `rfc3986.resolve` | resolved `"http://a?y"` | An empty reference path does not go through merging, so no slash is added. | `resolve-base-007` |
| `"#s"` <br>Base `"http://a?q"` | `rfc3986.resolve` | resolved `"http://a?q#s"` | The empty path and the query q both come from the base. | `resolve-base-008` |
| `""` <br>Base `"http://a/b/../c/d"` | `rfc3986.resolve` | resolved `"http://a/b/../c/d"` | T.path = Base.path, with no removal of dot segments in this branch. | `resolve-base-009` |
| `"?y"` <br>Base `"http://a/b/../c/d"` | `rfc3986.resolve` | resolved `"http://a/b/../c/d?y"` | The base path is copied with its dots. | `resolve-base-010` |
| `"g"` <br>Base `"http://a/b/../c/d"` | `rfc3986.resolve` | resolved `"http://a/c/g"` | After merging, the dots of the base are removed as well. | `resolve-base-011` |
| `"../g"` <br>Base `"http://a/b/../c/d"` | `rfc3986.resolve` | resolved `"http://a/g"` | The path /b/../c/../g has two real dot segments. | `resolve-base-012` |
| `"g"` <br>Base `"http://a/b?x/y/../z"` | `rfc3986.resolve` | resolved `"http://a/g"` | Slashes in the query of the base do not count for the last segment. | `resolve-base-013` |
| `"../g"` <br>Base `"http://a/b/c/"` | `rfc3986.resolve` | resolved `"http://a/b/g"` | The base path ends in a slash, so its last segment is empty. | `resolve-base-014` |
| `"g"` <br>Base `"http://a/b/"` | `rfc3986.resolve` | resolved `"http://a/b/g"` | After a final slash the reference is appended. | `resolve-base-015` |
| `"?y"` <br>Base `"http://a/b/"` | `rfc3986.resolve` | resolved `"http://a/b/?y"` | The path of the base stays whole, with its slash. | `resolve-base-016` |
| `"."` <br>Base `"http://a/b"` | `rfc3986.resolve` | resolved `"http://a/"` | The last segment b is dropped before "." is looked at. | `resolve-base-017` |
| `"c"` <br>Base `"http://a/b;p/x;q"` | `rfc3986.resolve` | resolved `"http://a/b;p/c"` | Only the last segment is replaced. | `resolve-base-018` |
| `"g"` <br>Base `"foo://"` | `rfc3986.resolve` | resolved `"foo:///g"` | An empty authority is a defined one, so merging adds the slash. | `resolve-base-019` |
| `"c"` <br>Base `"file:///a/b"` | `rfc3986.resolve` | resolved `"file:///a/c"` | The empty authority is inherited and its // is written. | `resolve-base-020` |
| `"../../c"` <br>Base `"file:///a/b"` | `rfc3986.resolve` | resolved `"file:///c"` | Spare ".." disappear, and the empty authority stays. | `resolve-base-021` |
| `"//h/x"` <br>Base `"file:///a/b"` | `rfc3986.resolve` | resolved `"file://h/x"` | A new authority takes the place of the empty one. | `resolve-base-022` |

## `resolution.no-authority`

Without a base authority, merging adds no initial slash. Removing dot segments can still leave a leading slash.

Clauses: [RFC 3986 section-5.2.1](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.1); [RFC 3986 section-5.2.2](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.2); [RFC 3986 section-5.2.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.3); [RFC 3986 section-5.2.4](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.2.4); [RFC 3986 section-5.3](https://www.rfc-editor.org/rfc/rfc3986.html#section-5.3)

| Input | Profile | Expected | Why | Case |
|---|---|---|---|---|
| `"g"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:g"` | No authority, so the second rule of merging applies and adds no slash. | `resolve-noauthority-001` |
| `"../g"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:g"` | The merged path "../g" loses its prefix "../". | `resolve-noauthority-002` |
| `".."` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:"` | The merged path is only ".." and becomes empty. | `resolve-noauthority-003` |
| `"/g"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:/g"` | An absolute path without an authority. | `resolve-noauthority-004` |
| `"?q"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:?q"` | A scheme and a query are enough. | `resolve-noauthority-005` |
| `""` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:"` | A base may be a scheme alone. | `resolve-noauthority-006` |
| `"//h"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x://h"` | A reference can bring an authority to a base without one. | `resolve-noauthority-007` |
| `"a/b/../c"` <br>Base `"x:"` | `rfc3986.resolve` | resolved `"x:a/c"` | Removing b and its slash leaves a rootless path starting with a. | `resolve-noauthority-008` |
| `"#f"` <br>Base `"mailto:a@b.example"` | `rfc3986.resolve` | resolved `"mailto:a@b.example#f"` | The path of the base is copied, also a rootless one. | `resolve-noauthority-009` |
| `"?subject=x"` <br>Base `"mailto:a@b.example"` | `rfc3986.resolve` | resolved `"mailto:a@b.example?subject=x"` | Only the query is added. | `resolve-noauthority-010` |
| `"c@d.example"` <br>Base `"mailto:a@b.example"` | `rfc3986.resolve` | resolved `"mailto:c@d.example"` | A path without a slash is replaced as a whole. | `resolve-noauthority-011` |
| `"z/w"` <br>Base `"urn:x:y"` | `rfc3986.resolve` | resolved `"urn:z/w"` | Colons do not separate segments, so x:y is one segment and is replaced. | `resolve-noauthority-012` |
| `"./p:q"` <br>Base `"urn:x:y"` | `rfc3986.resolve` | resolved `"urn:p:q"` | "./" is removed, and after the scheme p:q is a valid rootless path. | `resolve-noauthority-013` |
| `"../../z"` <br>Base `"urn:x:y"` | `rfc3986.resolve` | resolved `"urn:z"` | Both "../" are dropped as prefixes. | `resolve-noauthority-014` |
| `"g"` <br>Base `"x:a/b/c"` | `rfc3986.resolve` | resolved `"x:a/b/g"` | The path stays rootless. | `resolve-noauthority-015` |
| `"../g"` <br>Base `"x:a/b/c"` | `rfc3986.resolve` | resolved `"x:a/g"` | "/b" is removed, and a stays without a slash before it. | `resolve-noauthority-016` |
| `"../../g"` <br>Base `"x:a/b/c"` | `rfc3986.resolve` | resolved `"x:/g"` | Removing a leaves the slash that replaced "/../", so the path gains a root. | `resolve-noauthority-017` |
| `"../.."` <br>Base `"x:a/b/c"` | `rfc3986.resolve` | resolved `"x:/"` | The same with nothing after it. | `resolve-noauthority-018` |
| `"../../g"` <br>Base `"x:/a/b"` | `rfc3986.resolve` | resolved `"x:/g"` | A spare ".." disappears without an authority too. | `resolve-noauthority-019` |
