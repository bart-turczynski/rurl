# What is right, and where it comes from

Written for rurl#158 before any tool ran on a case. `judge.mjs` holds the same rules as code. It is written from the help pages and
the standards, not from `R/`.

**Sources:** H = `?get_clean_url`, O = `?rurl_options`, P = `?url_profile` (all at b7549c72; for rules 24, 37, 40 and 49 to 53 at d5d7f53e), W = the URL Standard, R = RFC 3986,
S = the published text of the Public Suffix List (literal reading of a wildcard's parent, as pslr documents).

## How a row is judged

One row is one URL under one set of options. The answer is one of:

| Verdict | Meaning |
|---|---|
| agree | the answer has the expected meaning: scheme, host, port, path and query |
| **differs** | another meaning, or NA where a URL was expected, or the other way round |
| spelling | the same meaning, but not the spelling that the help promises |
| undecided | the help is silent. The judge lists the readings that are possible; an answer outside that list is **differs** |
| failed | no answer, an error, a warning, or an answer that isn't text. Never agreement |

"Meaning" is read by the URL parser of Node, so `https://a.example` and `https://a.example/` are one, and `/%2f` and `/%2F` are two.

The main question gets a net of its own. Under each set of options, two URLs with one clean URL must have one expected clean URL too.
If not, it is a **join** that the help doesn't announce. A changed **host** is looked at in the same way. In undecided rows the join is
counted under the topic on which the help is silent.

## Reading

| | Rule | Source |
|---|---|---|
| 1 | A URL reads as the URL Standard says, else the answer is NA. Node's `URL` does the reading | H `url_standard`, W 4.4 |
| 2 | `scheme_acceptance = "web"` gives NA for all but http, https, ftp, ftps, file | H |
| 3 | `example.com/a` is NA, and `http://example.com/a` with `scheme_policy = "infer"`. What "looks like a host" is only partly said | H; undecided: `infer-what` |
| 4 | `//example.com/a` is NA, or gets the scheme that `scheme_relative_handling` names | H |
| 5 | User name, password and fragment go. `credential_handling = "reject"` gives NA for a URL that has a user name or password. An empty one (`@`, `:@`): undecided `empty-login` | H |

## Scheme, host, port

| | Rule | Source |
|---|---|---|
| 6 | `protocol_handling` changes http and https only. `"none"` leaves off only a scheme that rurl added | H, O |
| 7 | Subdomains are trimmed first, then `www_handling` works on what is left | O `subdomain_levels_to_keep` |
| 8 | `www.` and `www2.` in front are no level. Where a level goes, `www2.` becomes `www.` | O |
| 9 | `"strip"` takes `www.` and `www<digits>.` off, `"add"` adds `www.` and writes `www2.` as `www.`, `"if_no_subdomain"` adds it to a bare domain only | H, O |
| 10 | A `www.` that belongs to the registrable domain, or to a public suffix, stays. None is added where the registrable domain would become another | H, O, S |
| 11 | IP addresses stay | H, O |
| 12 | `source` decides which domain a host belongs to for `subdomain_levels_to_keep` and for adding `www.` | H |
| 13 | Several `www.` in front: with `"strip"` none is left ("no `www.`") | H `profile`; without the profile undecided `www-twice` |
| 14 | A host without a suffix that the list knows (`www.intranet`), one with a dot at the end: undecided `unknown-suffix`, `final-dot` | silent |
| 15 | The host is lower case and in the `xn--` form. `host_encoding = "unicode"` is another spelling of the same host, and has to read back as it | H |
| 16 | No port with `"exclude"` and `"strip_all"`, for every scheme. `"strip_default"` drops only the usual port of the scheme that was given. `"keep"` shows it as written, `:80` on http too | H, O |
| 17 | `profile = "seo"` with a port that is kept: http stays http, unless `protocol_handling` is named | H, O, P |

## Path

| | Rule | Source |
|---|---|---|
| 18 | `.` and `..` are resolved, also as `%2e` | H, W |
| 19 | `path_normalization = "both"` writes repeated slashes as one | H |
| 20 | `index_page_handling = "strip"` takes `index` or `default` with one of the listed endings, in any letter case, off the end, and leaves the slash in front | O |
| 21 | `trailing_slash_handling = "strip"` removes every slash at the end, `"add"` adds a missing one | O |
| 22 | Both `"strip"`: neither is left at the end (`/a/index.html/` is `/a`). With the slash kept, `/a/index.html/` has no index page at the end: undecided `index-then-slash` | H `profile`; silent |
| 23 | `case_handling`: `"lower"` and `"upper"` change the letters of the path, escaped ones too, and no query. Letters whose case has several characters or depends on the language (ß, İ): undecided `odd-case` | O |
| 24 | `path_encoding = "keep"` leaves escapes. `"decode"` shows letters, digits, `-._~` and text outside ASCII; every other escape stays. `"encode"` is the spelling of the URL Standard: accents, the space and `"<>^{}` and the backtick become escapes, `\|`, `[` and `]` don't, and an escape that is there stays as written, `%c3` too. With `case_handling` beside it, the letter case of the two digits is open: undecided `escape-spelling` | H, O, W 1.3 |
| 25 | An index page or a dot that only shows after decoding: with `"decode"` it counts, else undecided `escaped-index` | H "readable"; silent |
| 49 | `case_handling` changes the letter inside an escape, and the escape stays one: with `"lower"`, `/%41` is `/%61`, not `/a`. With `path_encoding = "decode"` it is `/a` | O, W 4.6 |
| 48 | With `path_encoding = "keep"`, a path shows readable letters if and only if you gave them (http, https, ftp, file). `/é` and `/%C3%A9` stay two | H, Display |

## Query

| | Rule | Source |
|---|---|---|
| 26 | `"drop"` removes it, `"keep"` keeps it but for a bare `?`, `"filter"` drops trackers, `"allow"` keeps only `params_keep` | H |
| 27 | Known trackers are `utm_source` and `gclid`. The help names no others, so any other name of an advertising system is undecided `tracker-list` | H |
| 28 | `params_keep` saves a name from `"filter"`, `params_drop` adds names. `*` is any text, every other character is itself. Case counts with `params_case_sensitive` only. A name in both lists stays: `params_drop` counts under `"filter"` only, and `params_keep` saves a name from it | H, O |
| 29 | Names are compared as a server reads them (`utm%5Fsource`): undecided `escaped-name` | silent |
| 30 | A parameter that stays is written as the standard writes it. `?a` and `?a=` are two, and so are `,` and `%2C` | O |
| 31 | `empty_param_handling = "drop"` removes `ref=` and `ref`, but no name that `params_keep` saves under `"filter"` | H, O |
| 32 | `sort_params`: by name, same names in their order. Order of names that aren't plain lower-case ASCII: undecided `sort-order` | H, O |
| 33 | `decode_plus`: `+` in a value becomes `%20`. A value with a stray `%` stays | H |
| 34 | Empty parts (`a=1&&b=2`) go if you filter or sort, and stay with `"keep"` alone. With `decode_plus` or `empty_param_handling`: undecided `empty-part` | O |

## Joins that the help names

| | Rule | Source |
|---|---|---|
| 52 | With `"strip"` and a port that stays, `https://tel:123/a` and `tel:123/a` both give `tel:123/a`, under both standards. Only if that text is the expected one for each | H `protocol_handling` |

## Which URLs an option reaches

| | Rule | Source |
|---|---|---|
| 35 | `www.`, subdomains, trailing slash, index page and query: http and https only. With `scheme_acceptance = "web"` also ftp, ftps and file | H, O |
| 36 | An ftps host keeps `www.` and its subdomains | H, O |
| 37 | `case_handling` changes the path of an ftp URL with a host, and of no scheme but http, https, ftp, ftps, file, ws and wss. The path on ftps, file, ws and wss, with `"web"` too, and slashes and the spelling of the path on schemes other than http and https: undecided `other-scheme`. `"encode"` (24) names no scheme, so it counts for each | O; silent |
| 38 | Addresses inside an opaque path (`jdbc:`) and logins there: rules of H, "What is lost". Only a few cases by hand | H |

## Under `url_standard = "rfc3986"`

| | Rule | Source |
|---|---|---|
| 39 | A URL reads by the grammar of appendix A, US-ASCII only, a port up to 2147483647; else NA | R 3, A; the help of `get_port` |
| 40 | Letter case of scheme and host, `%7E` for `~`, `%2f` for `%2F` and the steps `.` and `..` make no difference. In the answer, 53 asks for more | R 6.2.2, 5.2.4 |
| 41 | `//example.com/a` has a host, and its clean URL starts with `http://` | H |
| 42 | A path without a host (`example.com/a`): undecided `rfc-reference`; an empty host: `no-host`; blanks at the ends: `blank`; a host with escapes that stay, such as those of letters outside ASCII, under the host options: `encoded-host` | silent |
| 43 | A host such as `0x7f.1` is a name, not an address, so its suffix is unknown | R 3.2.2 |
| 45 | `"unicode"` and `"decode"` give text to show there, so letters outside ASCII in an answer are read as their escapes | O, Display |
| 46 | The exception for ftps hosts (36) is WHATWG's alone | O |
| 47 | `//example.com/a` with `protocol_handling = "none"` keeps its `http://`: `"none"` takes off only the scheme added to `example.com/a` | H |
| 50 | `example.com:8080` and `tel:123` are a scheme and a path with `"infer"` too. So `"web"` gives NA, and `"general"` leaves them | O `missing_scheme`, `scheme_policy`, `scheme_acceptance`; R 3.1 |
| 51 | `protocol_handling = "strip"` leaves the scheme on an http or https URL without a host (`https:example.com/a`, `///p`) | H, O; R 3 |
| 53 | The answer has the scheme and the host in their normal form, for every scheme, with a host or without: lower case, no needless escape, `%C3` and not `%c3`. Else it is a spelling | H `case_handling`; R 6.2.2.1, 6.2.2.2; NEWS (#160) |
| 54 | `host_encoding` works on http, https, ftp, ftps and file. On another scheme, the escapes that the normal form (53) leaves stay | ADR 0012, amendment of 31 December 2026 |
| 44 | `case_handling` and `path_normalization` can't be set | O |

## Changed after the first run

Each change is a sentence of the help that the judge had missed, or a case on which the help is silent. None follows from what rurl does.

| Change | Why |
|---|---|
| `case_handling = "upper"` writes the scheme in capitals too | H: "The letter case of the clean URL"; the meaning is the same |
| Logins in an opaque path go, and `user:pw@host.example/x` is NA | H, "What is lost". Rule 38 named it, the code didn't have it |
| An answer without a scheme is read as such only where the options take it off; `mailto:a@b` holds no login | a fault of the judge |
| `ftps:///a`, without a host, with `scheme_acceptance = "web"`: undecided `no-host` | silent |
| The letter case of an escape that isn't text (`%2f`, `%2F`) under `path_encoding` or `case_handling`: undecided `escape-spelling`. At first the comparison ignored it | R 6.2.2.1 calls them one, W two; H: "every other escape stays" |
| A host of dots only (`https:///...`): undecided `final-dot` | the judge took it for an IP address; silent |
| Σ at the end of a word, and an index page that appears by changing the case (`ındex.html`): `odd-case` | silent |
| RFC 3986: a login rule for opaque paths doesn't touch a reference without a scheme (`user@example.com`), and `256.1.1.1` is a name | faults of the judge; R 3.2.2 |
| RFC 3986: a URL without a host keeps its path (`https:/www./a`), or the path options work on it: undecided `no-host` | silent |
| RFC 3986: an escaped host such as `www.de%2f` is taken as a name or left alone: undecided `encoded-host` | silent |

## Changed after the review

A reviewer who hadn't seen the work read the rules against the help. `selftest.mjs` holds the wrong answers that got through before.

| Change | Why |
|---|---|
| Joins: the answer that two URLs share must be a possible one for each of them. Two URLs for which NA is expected are never joined "as the help says" | two refusals counted as one page, and one open question about either URL was enough to call a join silent |
| 47, 48, and a name in both lists (28) | the help does say it |
| A reference (`/a`, `a?x`) mustn't get a scheme or a host in the answer | the judge didn't look |
| Under RFC 3986 a host with escaped letters is read as a browser would only with `"unicode"` and `"idna"` | H: `"keep"` leaves it |
| An unknown suffix: `"strip"` can only remove `www.`, `"add"` only add it | the judge took both for both |
| `port_handling = "keep"`: the port as written, `:080` too. `:080` and `:80` are one port, so this is spelling and no join | H |
| A bare `?` counts under RFC 3986 too, repeated names keep their order there, and an opaque path isn't read as another path | H, O; faults of the judge |
| More than 4096 possible queries: `unchecked`. It didn't occur | was hidden |

## Changed for the run on d5d7f53e

The first run led to changes in rurl and its help. These rules follow the tickets, the help and the RFC as they are now, and were settled
before rurl's new answers were looked at. `selftest.mjs` has a case for each.

| Rule | Before | Why |
|---|---|---|
| 50 (#163) | with `"infer"`, "what looks like a host" was open for `example.com:8080` and `tel:123` | O says that RFC 3986 reads both as a scheme and a path |
| 51 (#164) | `"strip"` took the scheme off every http and https URL | H says that `https:example.com/a` stays as it is: it has no host |
| 47 (#165) | the same | rurl does now what the rule says, and H no longer names an exception |
| 49 (#167) | an escaped letter became the letter in the other case, `/%41` was `/a` | O: `/%41` becomes `/%61`. W doesn't call `/%61` and `/a` one |
| 37 (#167) | the letter case of the path was open on every other scheme | O names the schemes now |
| 52 (#164) | such a join was unannounced | H names it now |
| 53 (#160) | the spelling of the host in the answer wasn't looked at under RFC 3986 | the host is in its normal form for every scheme. #161 is about `"rfc-syntax"`, which isn't compared |
| 42 (#160) | every host with an escape was `encoded-host` | an escape such as `%41` goes with the normal form, so nothing is open there |
| 24 (#153) | which ASCII characters `"encode"` escapes was open, topic `encode-ascii` | H and O name them, and say that escapes stay as written |

A reviewer who hadn't seen the work read these changes and found six ways to miss a wrong answer, and one case where the judge asked for
too much. They are repaired, among them 54, and `selftest.mjs` has them. One stays as it was: `"encode"` leaves escapes as written, and
`case_handling` writes accented letters anew, so for `%2f` with both the help of d5d7f53e doesn't say which one counts.

`escape-spelling` now covers the letter case of the two digits only. Before, it let `%61` pass for `a` as well.

Five causes went from `compare.mjs`, so that a row of #163, #164, #165 or #167 would show up as a new one. The causes of #166, #168 and #169
are still there: those tickets changed the help, not rurl, and the rules 33, 14 and 16 are still those of the first run. So their rows
differ from the first help, not from today's.

## Known gaps of the judge

A second review found these. They are not repaired. For the runs of #158 a separate look at every recorded answer showed that none of them
hid a difference there; look again before you use the judge on other cases.

- `:0` and no port count as one port in the join check.
- Two URLs with the same expected clean URL count as joined as the help says, also if the answer is another one. The row itself still differs.
- 48 compares which readable letters the path shows, not where: `/é%C3%A9` and `/%C3%A9é` look alike. `zq…qz` in a path confuses it.
- More than 4096 possible queries: two such URLs look alike to the join check.
- `CAUSE` in `compare.mjs` looks at the URL and the options, not at the answer. Read the rows behind a cause.
- `data:` and `data:/`, and an empty reference and `/`, look alike.
- A row with a port with zeros in front, for which the help is silent too, shows up as an unannounced join. Two did.

A review of the changes for d5d7f53e found three more:

- `:0443` and a rule 52 join: if rurl wrote the port with its zeros, `https://example.com:0443/a` and `example.com:0443/a` would share an
  answer as the help says, and the judge would call it unannounced. rurl writes `:443`, so it didn't occur. It is a false alarm and hides nothing.
- `/a%2fb` with `"encode"` and `case_handling`: rurl gives `/a%2Fb`, and the judge calls that undecided (24). The help of d5d7f53e could also be
  read as a promise to keep `%2f`. Then 178 more rows would differ, and in 4 cases two URLs would share an answer that is right for one of
  them only. RFC 3986 (6.2.2.1) calls the two spellings the same. Since #172 the help says that they get capitals.
- Under RFC 3986 with `host_encoding = "unicode"`, `ssh://bücher.de/` passes as the answer for `ssh://b%C3%BCcher.de/`, against 54.
  `generate.mjs` makes no such URL.

## Known, and counted apart

#151 (reading of a wildcard's parent), #152 (symbols in mail domains, not reached here) and pagerankr#88 (`/über` and `/%C3%BCber`
stay two with `path_encoding = "keep"`, which H says too).

## Other tools

A tool is set to the same rules as far as it can be. What can't be set equal is left out by name in `tools.mjs`, before the comparison.
A tool that disagrees is no proof: the judge decides, and where the tools agree with each other against the judge, a person looks.
