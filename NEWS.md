## rurl (development version)

- `vignette("upgrading")` shows the changes most likely to affect your code, most of them silent, and what to write instead (#56).
- `vignette("comparing-parsers")` shows how to compare rurl with another URL parser, and `?rurl_options` explains every option by group (#56).
- New `tidy_url()` gives one tidy address per page. It drops the query and every port; a message names dropped parameters that are no known trackers, and ports that may be other sites (#105).
- A stray `%` in a query or fragment no longer changes the letters after it: 3.1.0 read `?sale=100%&city=rome` as `City=rome`. `serialize_url()`, `get_query()` and URL keys are fixed (WHATWG URL §4.4).
- The default `url_standard` is now `"whatwg"`, and `NULL` means `"whatwg"`; `get_mailto_recipients()` keeps its `"rfc3986"` default. Pass `url_standard = "rfc3986"` for the RFC 3986 reading (`RURL-mbhuhwzk`).
- Under the new default, a host ending in a number goes through the IPv4 parser (`http://127.1/` is `127.0.0.1`), and forbidden host code points fail (WHATWG URL, host parsing).
- Under the new default, hosts are UTS-46 mapped, `%2e` dot segments resolve, triplets keep their hex case, and a backslash separates path segments under a special scheme.
- Under `"whatwg"`, `host_encoding = "keep"` gives the host as WHATWG parses it, in ASCII, in `host`, `domain`, `tld` and `clean_url`: `bücher.de` is `xn--bcher-kva.de` (WHATWG URL, host parsing) (`RURL-ofortppo`).
- WHATWG parsing and ACE diagnostics use the 16384-octet A-label limit when punycoder offers its extended profile (WHATWG URL, domain to ASCII) (#14).
- `scheme_policy` now defaults to `"require"`: a bare host is an error under WHATWG and a path under RFC 3986. `missing_scheme = "http"` reads it as before (WHATWG URL §4.4, RFC 3986 §4.2) (#6).
- Under `"rfc3986"`, the host is in its normal form for every scheme: `ssh://EX%41MPLE.com/` has the host `example.com`, as `https:` has (RFC 3986 §6.2.2) (#160).
- `profile = "rfc-syntax"` keeps the scheme as written for every URL: `HTTP://a/` has the scheme `HTTP`, not `http`. Compare schemes in lower case there (RFC 3986 §6.2.2.1) (#161).
- Under `"rfc3986"` with inference off, web admission checks the scheme in numeric forms such as `file:1234` and `tel:1234` (RFC 3986 §3.1).
- `scheme_acceptance` now defaults to `"general"`, admitting `mailto:`, `ws:` and other valid schemes (WHATWG URL §4.4, RFC 3986 §3.1). Use `"web"` for the previous allowlist (#2).
- Under general admission, `clean_url` keeps non-HTTP(S) queries and `query_param_summary()` reports those parameters as retained.
- Under general admission, WebSocket and FTP endpoints keep index pages and trailing slashes. Hostless HTTP(S) URLs now honor `query_handling` under RFC 3986 (§3.4).
- Under general admission, non-HTTP(S) URLs retain empty query delimiters and root slashes. RFC FTPS hosts honor `host_encoding` alongside their domains (RFC 3986 §3.2.2).
- A dotted decimal opaque host such as `ssh://127.0.0.1/` no longer counts as IPv4 under WHATWG (WHATWG URL §3.5).
- Under the new default, WHATWG percent-encode sets apply to query, fragment and userinfo, a default port is `NA`, edge C0 controls and spaces are stripped, and tabs and newlines anywhere.
- Under the new default, an address that a browser repairs has the status `"ok"`: `https://h.com/a b`, `https:/h.com` and `https:h.com` (WHATWG URL §4.4) (#129).
- Under the new default, `file:` URLs follow the WHATWG `file:` states, and `resolve_url()` the WHATWG reference rules (WHATWG URL §4.4).
- Under `"whatwg"`, explicit `case_handling` or `path_normalization = "both"` shapes only `clean_url`; `case_handling = "keep"`, `path_normalization = "none"` and `"collapse_slashes"` are errors (ADR 0020).
- `www_handling` and `subdomain_levels_to_keep` affect only `clean_url`, no longer the host, domain and subdomain (WHATWG URL host parser, RFC 3986 §3.2.2) (#5).
- `profile = "rfc-syntax"` paths keep a percent-triplet's hex case (`/%7e` stays `/%7e`), so `get_clean_url()` no longer equates `%2f` and `%2F` there.
- With `profile = "rfc-syntax"`, `host` preserves percent escapes and their hex case. Escaped numeric hosts now give `is_ip_host = FALSE` (RFC 3986 §§3.2.2, 6.2.2) (#28).
- An explicit `url_standard = NULL` beside a `profile` overrides the bundle's standard as `"whatwg"` does.
- Without a base, `//host` now fails by default and with explicit `"keep"` (WHATWG URL, no scheme state). Use `url_standard = "rfc3986"` to retain references (RFC 3986 §4.2) (#3).
- `profile = "rfc-syntax"` with `url_standard = "whatwg"` or `NULL` resolves dot segments (`/a/../b` is `/b`), and `url_profile()` no longer lists its case and path exceptions there (WHATWG URL, path state) (`RURL-wvqchweq`).
- Changing a profile's `url_standard` now checks explicit `case_handling` and `path_normalization` against the new standard (WHATWG URL, host parsing and path state; RFC 3986 §6.2.2) (#12).
- Under `"whatwg"`, `path` and `get_path()` now percent-encode list paths by default (`/école` becomes `/%C3%A9cole`). `clean_url` stays readable (WHATWG URL, path state) (#4).
- Profiles `"whatwg"`, `"browser"` and `"seo"`: `path_normalization = "both"` shapes only `clean_url`; `"none"`, `"collapse_slashes"` and `case_handling = "keep"` now stop the call (WHATWG URL §4.4) (#62).
- Under named WHATWG profiles, `case_handling = "upper"` or `"lower"` now changes only `clean_url`, preserving parsed path case and percent escapes (WHATWG URL §4.4) (#23).
- `path_encoding = "encode"` only adds escapes: `/@jane/a+b`, `%2F` and empty segments stay as they are (RFC 3986 §3.3) (`RURL-dbyavcjt`).
- `path_encoding = "decode"` decodes only unreserved and non-ASCII UTF-8 triplets; `%2F`, `%26` and a space stay encoded, so `/a%20b` no longer reads `/a b` (RFC 3986 §2.2) (`RURL-eokizmdi`).
- Under `"rfc3986"`, `host_encoding = "idna"` and `"unicode"` keep a host whose triplets cannot safely decode (reserved, `%25`, control, invalid UTF-8) as written: `a%2Fb` no longer becomes `a/b` (RFC 3986 §2.2) (`RURL-rhwcrezl`).
- `get_query()` keeps every ASCII percent-triplet outside the unreserved set (`%26`, `%20`, `%7C`) encoded in the string form, so `a=%26b&c=1` no longer reads as three parameters (RFC 3986 §2.2) (`RURL-utkkuuaz`).
- `get_query()` returns `""` for a present but empty query (`https://example.com/?`) and keeps `NA` for an absent one; the `query` column of `safe_parse_urls()` stays `NA` (WHATWG URL, query state; RFC 3986 §3.4) (`RURL-qvbkrrbm`).
- `get_fragment()` returns `""` for an empty fragment (`https://example.com/#`) and `NA` for an absent one (WHATWG URL §4.4, RFC 3986 §3.5) (#13).
- A `mailto:` URL has no host or user: the host, user, domain, TLD and subdomain accessors give `NA`; `get_host_type()`, `check_hosts()`, `is_valid_host()` see none (WHATWG URL, opaque path state; RFC 3986 §3) (`RURL-ezzhzoyf`).
- `get_mailto_recipients()` gains a `mailto_domain_raw` column, where a recipient's domain is now read, after `mailto_local_part_form`, moving every later column one place right (`RURL-ezzhzoyf`).
- In quoted local parts, `get_mailto_recipients()` rejects spaces and tabs even when escaped (RFC 6068 §2 item 3). SMTP accepts bare and escaped spaces and rejects tabs (RFC 5321 §4.1.2).
- Under `"rfc3986"`, an IPvFuture host such as `http://[v1.x]/` parses as an IP literal, and `get_host_type()` reports it as `"ipvfuture"` (RFC 3986 §3.2.2) (`RURL-zniwbsdh`).
- Under `"rfc3986"`, IPvFuture hosts now accept an uppercase `V` as in `http://[V1.x]/` (RFC 3986 §3.2.2, RFC 5234 §2.3).
- rurl now requires pslr 1.2.2 or later, which fixes every parse failing under a Turkish or Azerbaijani locale (`RURL-tnsrcqwi`).
- `get_mailto_recipients()` gains a `mailto_local_part_raw` column before `mailto_local_part_form`, moving every later column one place right (`RURL-xwsyfkwh`).
- `get_mailto_recipients()` reports a backslash-escaped null octet in a quoted local part as `"quoted-string"`, and a quoted U+007F projects as `"unavailable"`, not `"ascii"` (RFC 5322 §4.1) (`RURL-mxsyzrho`).
- Under `"rfc3986"`, directly written non-ASCII is a parse error in every component; percent-encode it as UTF-8 or use `"whatwg"` (RFC 3986 §2.5) (`RURL-pntbujzc`).
- `get_url_diagnostics(url_standard = "rfc3986")` reports `unicode-outside-rfc3986-uri` for such a failed row whose percent-encoded twin parses, under either `scheme_acceptance` value.
- Under `"rfc3986"`, `resolve_url()` gives `NA` for a reference that is no URI-reference, such as `10.0.0.7:8080/foo.html` (RFC 3986 §4.1, §4.2) (`RURL-pntbujzc`).
- `get_mailto_recipients()` gains `parse_status` and `url_diagnostics` columns; under `"whatwg"` it splits recipients after the parser's control and whitespace stripping (`RURL-pntbujzc`).
- `resolve_url()` gives `NA` against a base the selected standard's parser refuses, an empty base under `"whatwg"` included; pass `NA` for a missing base (`RURL-vrvxxfvm`).
- `get_mailto_recipients()` no longer errors on a recipient whose decoded octets are not valid UTF-8; that field is `"invalid"` (RFC 6068 §2) (`RURL-lotjvpnt`).
- Under `"rfc3986"`, a row holding an octet that is not valid UTF-8 now fails alone instead of stopping the whole vector, in every `query_handling` (`RURL-otrpfhmq`).
- Under `"rfc3986"`, `path_encoding = "encode"` and `"decode"` keep a `%XX` that decodes to invalid UTF-8 as written (`/caf%E9`) (`RURL-yarkccco`).
- `resolve_url()` reads latin1 and invalid-UTF-8 references and bases as the parser does, with one answer in every locale (`RURL-ummmdiwu`).
- An element marked `"bytes"` is now a row that does not parse in every function, instead of an error that lost the whole call (`RURL-cwzickqy`).
- Very long components and hosts of very many labels now parse row by row in linear time, instead of failing the vector, mis-parsing or taking minutes (`RURL-vewhvxnb`).
- On R before 4.6.0, a URL component longer than 1,000,000 characters is no longer truncated (`RURL-hxeaefzp`).
- `profile = "browser"` repairs `scheme;` only for ASCII case variants of special schemes, so `httpſ;h.com` stays as written (WHATWG URL, ASCII case-insensitive) (`RURL-oahhlnvf`).
- A trailing U+0085, U+2028 or U+2029 no longer ends the URL early: `example.com:8080<U+2028>` parses as scheme `example.com` under `scheme_acceptance = "general"` (`RURL-oahhlnvf`).
- `*` in `params_keep`, `params_drop` and the built-in denylist now matches line terminators; `params_case_sensitive = TRUE` compares names octet for octet (`RURL-yyeohqah`).
- Under `"rfc3986"`, a `//` row with an empty host (`///p`) reads as an empty authority and path `/p`, not host `p` (RFC 3986 §3.2) (`RURL-ozpxupgq`).
- Under `"rfc3986"` with `scheme_relative_handling = "http"` or `"https"`, a `//` row with no host (`///p`) now fails under explicit `scheme_acceptance = "web"`, as `http:///p` does (`RURL-kmkyicpt`).
- `serialize_url()` and `format_url()` no longer invent credentials for a `file:` URL with a backslash: `file:\p@q` is `file:///p@q` (WHATWG URL §4.4) (#67).
- Under `"whatwg"`, a raw U+000B, U+000C, U+0085, U+2028 or U+2029 inside the part behind the host is percent-encoded; it no longer fails the URL or vanishes (WHATWG URL §4.4) (#68).
- Under `"whatwg"`, a `file:` path keeps a drive letter that `..` brings to its root: `file:/x/../C:/../p` is `file:///C:/p`, not `file:///p` (WHATWG URL §4.4) (#78).
- Under `"whatwg"`, `scheme_relative_handling = "http"` or `"https"` reads `//good.com\@evil.com` as host `good.com`, not `evil.com`, and skips every separator before a host: `\\h`, `///h` (WHATWG URL §4.4) (#69).
- Under `"whatwg"`, an inferred scheme reads `\` as `/`: `good.com\@evil.com` names `good.com`. Its key and joins change with it, and `h.com\p` now has a key (WHATWG URL §4.4) (#71).
- Under `"whatwg"`, a `file:` host that maps to a forbidden character is refused: `file://a：b/x` was read as host `a:b` (WHATWG URL §3.5) (#72).
- Under `"whatwg"`, `resolve_url()` reads `\` as `/` before it resolves `..`: against a `file:` base, `//good.com\a/../evil.com/` named host `good.comevil.com` (WHATWG URL §4.4) (#73).
- Under `"whatwg"`, `resolve_url()` resolves `%2e%2e` and `..` in one pass: `a/%2e%2e/../x` no longer keeps the wrong folder (WHATWG URL §4.4) (#79).
- Under `"whatwg"`, `resolve_url()` keeps the right drive letter: `//D:/x/../C:/../p` against `file:///` is `file:///D:/p`, not `file:///D:/C:/p` (WHATWG URL §4.4) (#80).
- Under `"whatwg"`, an `ftps:` URL has an opaque host and no domain, by default and with `scheme_acceptance = "web"`, and a missing path stays empty (WHATWG URL §3.5) (#70).
- Under `"whatwg"`, `clean_url` percent-encodes a space or control character in a `file:` path, as in an `http:` one: `file://h/a ?q` lost the space when parsed again (WHATWG URL §4.4) (#70).
- Under `"whatwg"` with `scheme_acceptance = "web"`, `ftps:///h` and `ftps:80/x` give the verdicts of `ftps:h.com/x`: valid syntax, scheme not admitted (WHATWG URL §4.4) (#66).
- `serialize_url(url_standard = "rfc3986")` returns `NA` for a `//host` network-path reference instead of inventing an `http:` scheme (RFC 3986 §4.2) (`RURL-xjyrhqin`).
- Under `"whatwg"`, a percent-encoded U+3002, U+FF0E or U+FF61 in a host is a full stop, as its raw spelling is (UTS #46 §4) (`RURL-esztpdhx`).
- Under `"whatwg"`, `www_handling` and `subdomain_levels_to_keep` act on the UTS-46 mapped host, so a fullwidth or mark-led `www` counts as `www` (`RURL-fobwctml`).
- Under its `whatwg` policy, `get_url_key()` keys path and query as the standard serializes them, so `http://h/p{` and `http://h/p%7B` share a key (`RURL-ommuyaqi`).
- Slash collapsing, index-page, trailing-slash and case handling no longer alter the `path` of a general-routed row; dot segments still resolve, so it matches its `clean_url` (`RURL-kbjzwrkt`).
- A leading U+FEFF in a host or path is now data in `case_handling`, `subdomain_levels_to_keep`, `www_handling` and `get_subdomain()`, as U+200B already was (`RURL-opwjlnla`).
- `get_url_key()`, `resolve_url()` under `"whatwg"` and `host_encoding = "unicode"` under `"rfc3986"` keep a leading U+FEFF instead of dropping it as a byte-order mark (`RURL-dquaxcaz`).
- Under `url_standard = "rfc3986"` with `scheme_acceptance = "general"`, `path_normalization` now governs `clean_url` too: `foo:/a/../b` cleans to `foo:/b` (RFC 3986 §6.2.2.3) (`RURL-rwlrcvnh`).
- `serialize_url(url_standard = "rfc3986", form = "normalized")` removes dot segments from rootless paths too (`foo:a/../b` gives `foo:/b`), but never leaves an authority-less path starting `//` (RFC 3986 §5.2.4, §3.3) (`RURL-yvaapvkg`).
- Under `url_standard = "rfc3986"`, `path_encoding`, `trailing_slash_handling` and `index_page_handling` keep a U+FEFF that starts the path instead of adding a leading `/` (RFC 3986 §3.3) (`RURL-zxnxczsw`).
- A latin1-marked input now parses as its UTF-8 twin under every `url_standard`, where it gave lone octets, parse errors or call-order-dependent results (RFC 3986 §2.5) (`RURL-buemdwcq`).
- Under `url_standard = "whatwg"` with `scheme_acceptance = "general"`, a non-special hierarchical URL's `clean_url` drops the `.` and `..` segments its `path` drops: `foo:/a/../b` cleans to `foo:/b` (`RURL-lzsjlxgu`).
- Under `url_standard = "whatwg"`, `resolve_url()` reads a reference with a scheme other than the base's special scheme alone: `foo:a/../b` stays `foo:a/../b`, `file:/C:/../x` gives `file:///C:/x` (`RURL-rdkewxlx`).
- Under `url_standard = "whatwg"` with `scheme_acceptance = "general"`, a non-special URL with text after a bracketed host's `]`, such as `foo://[::1]x/`, now fails to parse (WHATWG host parsing) (`RURL-rrqzdahp`).
- Under `url_standard = "whatwg"`, `get_url_diagnostics()` reports `leading-trailing-stripped` only when a leading or trailing C0 control or space was removed, not for non-ASCII URLs in a C locale (`RURL-bnorcgbv`).
- Under `profile = "browser"` with `url_standard = "rfc3986"`, a fixed-up URL (trim, `;` to `:`, `//` insertion) parses as its fixed spelling typed directly, `file:`, `ws:` and `wss:` included (`RURL-vmsmlflr`).
- Under that combination, `//` is completed on every `http:`, `https:`, `ftp:`, `ws:` and `wss:` URL with zero or one slash: `http:/a` and `http:a/b` now have host `a` (`RURL-vmsmlflr`).
- Under `url_standard = "rfc3986"`, an existing percent-triplet in `http`, `https`, `ftp` and `ftps` userinfo keeps its hex-digit case; `form = "normalized"` still uppercases it (RFC 3986 §6.2.2.1) (`RURL-bxrbpzet`).
- Under `url_standard = "whatwg"`, existing percent-triplets in the userinfo, query and fragment keep their hex-digit case; `get_url_key()` follows (`RURL-djvqopjk`).
- Under `url_standard = "whatwg"`, a `file:` URL with an invalid bracketed IPv6 host, such as `file://[1:]/`, now fails to parse like its `http:` twin (WHATWG IPv6 parser) (`RURL-ohtwkdgi`).
- `profile = "browser"` no longer inserts `//` after a `file:` with no slashes, so `file:p` parses as `file:///p`, not host `p` (WHATWG file state) (`RURL-anubcmpd`).
- `profile = "browser"` reads input starting with a single `/` as a local file path (`file:///Users/me/a.pdf`); `scheme_policy = "require"` or `url_standard = "rfc3986"` turns this off (`RURL-anubcmpd`).
- Under `url_standard = "whatwg"`, a `file:` URL with no authority and a colon before any slash now parses: `file:C:/x` is `file:///C:/x`, `file:ab:cd` is `file:///ab:cd` (WHATWG file state) (`RURL-otfaotzq`).
- Under `url_standard = "whatwg"`, a `file:` URL with a backslash-introduced empty host and no following separator gets path `/`: `file:\\` serializes as `file:///`, not `file:////` (`RURL-vhuozous`).
- Under `url_standard = "whatwg"`, a `file:` host holding a `%` not followed by two hex digits, such as `file://a%41%/p`, now fails to parse (WHATWG host parsing) (`RURL-zkirywwb`).
- Under `url_standard = "whatwg"`, a leading U+FEFF is kept in a `file:` path and in userinfo and maps away in a `file:` host; a host of the mark alone fails (WHATWG host parsing) (`RURL-azcvukyh`).
- `resolve_url()` keeps a U+FEFF that starts a path segment instead of dropping it or reading `\ufeff..` as a dot segment, under both standards (RFC 3986 §5.2.4) (`RURL-xrjtdnko`).
- A URL that starts with U+FEFF no longer has a scheme under either `url_standard`, so `\ufeffhttp://a.com/p` fails, and a host starting with it no longer shortens the path (RFC 3986 §3.1) (`RURL-vhionecz`).
- Under `url_standard = "whatwg"`, a host made only of U+FEFF fails its own row instead of failing the whole call, and caches no longer confuse URLs differing by a leading U+FEFF (`RURL-iiehsbfg`).
- Under `url_standard = "rfc3986"`, an IPv6 literal with an IPv4 tail parses wherever `IPv6address` allows (`[fe80::5efe:1.2.3.4]`), and a leading-zero octet is rejected on every route (RFC 3986 §3.2.2) (`RURL-escneidz`).
- Under `url_standard = "whatwg"`, U+3002, U+FF0E and U+FF61 map to `.` in the host only: an IPv6 literal holding one fails, and userinfo percent-encodes them (WHATWG host parsing) (`RURL-mkbfseqs`).
- Under `url_standard = "whatwg"`, an IPv6 host ending in `::` is serialized canonically (`[1:2:3:4:5:6:7::]` becomes `[1:2:3:4:5:6:7:0]`); `serialize_url()`, `clean_url` and `get_url_key()` follow (WHATWG IPv6 serializer) (`RURL-sqmhtldq`).
- `url_key_policy()` and `get_url_key()` now carry key version 2: no key minted by rurl 3.1.0 matches a new one under either policy, so regenerate persisted keys from their URLs (`RURL-rntskojq`).
- New `url_readings()` shows how the WHATWG URL Standard and RFC 3986 read each URL, side by side, and says whether they name different hosts (#55).
- `get_url_diagnostics()` gains `host-depends-on-parser`: under `"whatwg"`, an `@` follows the `\` that ends the host, so curl can read another host: `http://good.com\@evil.com/` (#77).
- `check_schemes()` and `get_url_diagnostics()` give the code `scheme-inferred` when an option such as `missing_scheme` supplied the scheme (#139).
- `get_url_diagnostics()` reports `ipv6-non-canonical` and `ipv6-embedded-ipv4`, which also join `check_hosts()`'s `reasons`; rurl now imports raddr (>= 0.1.2) (`RURL-dxwsksor`).
- For a host with an empty label, `get_url_diagnostics()` and `check_hosts()` depend on punycoder: its `-v3` profile also reports hyphen, STD3 and length defects, and parses `http://café..com/` under `"whatwg"` (UTS #46 §4.2) (`RURL-tsmevksk`).
- `rurl` now requires R >= 4.1.0 (was 4.0.0), as its dependency `pslr` already did (`SEOR-nxycpzlk`).
- On R 4.1, `url_standard = "whatwg"` writes an IPv6 host with the shortest hexadecimal pieces (`[::7f00:1]`, not `[::7f00:0001]`) (WHATWG IPv6 serializer) (`SEOR-nxycpzlk`).
- `check_schemes()` lowercases `allowed_schemes` as ASCII, so `"FILE"` admits `file:` URLs under a Turkish or Azeri locale (`SEOR-rxxuzhmc`).
- WHATWG percent-encoding in `serialize_url()`, `safe_parse_urls()` and `get_url_key()` runs once per call, about 20 to 40 times faster; long runs of bytes to escape parse faster too (`RURL-khcicsca`).
- Rows above about 10 MB no longer read userinfo as the host, keep `:port` on the host, or skip the trailing C0-or-space trim (`RURL-atlidhyh`).
- Multi-megabyte rows no longer warn "PCRE error 'match limit exceeded'", and finding the last `@` or `:` is no longer quadratic in the number of matches (`RURL-rweowcfz`).
- `get_url_diagnostics()` no longer reports authority facts (`invalid-credentials`, `ipv4-*`, domain-shape tokens) on a URL whose parse has no authority, such as `mailto:a@x.de` (`RURL-cjxdaqym`).
- `get_user()` and `get_userinfo()` on a `mailto:` URL return `NA` when the decoded local part is not valid UTF-8, instead of an invalid string (RFC 6068 §2) (`RURL-gndbrpam`).
- Under `url_standard = "whatwg"`, `resolve_url()` merges against the parsed base: surrounding spaces, tabs and newlines are stripped and `http:x` becomes `http://x/`, as `new URL()` does (`RURL-vgmyrgxb`).
- Under `url_standard = "whatwg"`, `resolve_url()` returns `NA` for a relative reference against a base with an opaque path (`mailto:x`); a fragment-only reference still resolves (WHATWG no scheme state) (`RURL-mvjgpthk`).
- A `%00` in a `mailto:` local part or domain, other than a backslash-escaped one in quotes, makes that half `"invalid"` and its accessors `NA` (RFC 5322 §3.2.3) (`RURL-rujjbahq`).
- A `%00` in a path or query no longer truncates the percent-decoded value in `get_clean_url()` or `get_query()`: the triplet stays as written and the rest decodes (RFC 3986 §2.4) (`RURL-fpujlvoq`).
- `protocol_handling` now shapes only the scheme in `clean_url`, and `"strip"`, `"http"` and `"https"` act only on http(s) URLs; every other column reports the parse (WHATWG URL, scheme state; RFC 3986 §3) (`RURL-uxkksgtu`).
- `protocol_handling = "none"` no longer adds `http://` to a scheme-less `host:port` input such as `example.com:8080/a` in `clean_url` (WHATWG URL, scheme state) (`RURL-ndwnalfe`).
- Under `"rfc3986"` with `scheme_policy = "infer"` and `scheme_acceptance = "web"`, `example.com:8080/a` and `tel:123` fail: each is a scheme and a path (RFC 3986 §3.1) (#163).
- Under `"rfc3986"`, `protocol_handling = "none"` keeps the `http://` in the clean URL of `//example.com/a`, which has a host; `example.com/a` is a path there (RFC 3986 §4.2) (#165).
- Under `"rfc3986"`, `protocol_handling = "strip"` leaves the scheme on an http or https URL without a host, such as `https:example.com/a` (RFC 3986 §3) (#164).
- `trailing_slash_handling` and `index_page_handling` now shape only `clean_url`; the `path` column and `get_path()` keep the parsed path (WHATWG URL, path state; RFC 3986 §6.2.3) (`RURL-sudxboym`).
- Under `url_standard = "whatwg"`, `port_handling = "keep"` shapes only `clean_url`; the `port` column stays `NA` for a default port, as `get_port()` reports (WHATWG URL, port state) (`RURL-eglhowqo`).
- `serialize_url(url_standard = "rfc3986", form = "source")` writes the port as given: `:080` and an empty `:` survive (RFC 3986 §5.3) (`RURL-zrvhcsud`).
- Under `"rfc3986"`, a port above 2147483647 is a parse error on every scheme, reported as `port-out-of-integer-range`; the `port` column is an integer (RFC 3986 §3.2.3; RUL-036) (`RURL-halyfkxf`).
- Under `"rfc3986"` with `scheme_acceptance = "web"`, a number in a hostless URL's path is no longer its `host`: `file:////127.1/a` has none, `http:////127.1/a` now fails (RFC 3986 §3.2, RFC 9110 §4.2.1) (#35).
- URLs with `.` or `..` path segments, `%2e` included, parse and serialize faster, most of all when the path has very many segments (#30).
- `get_query()` is faster on vectors that repeat query strings, in every `format` and with the query filters (#31).
- `serialize_url()` is faster on vectors with repeated URLs: each distinct URL is serialized once per call (#29).
- Parsing URLs with schemes such as `mailto:` or `ssh:` again in one session is faster: rurl no longer repeats their parse when the cached result is used (#32).
- A call on a single URL takes about a quarter less time: rurl checks its own patterns once per session (#98).
- `serialize_url()`, `format_url()` and `get_url_key()` are faster when a URL comes back in the same session: they now use the parse cache, and their URLs count toward `max_full_parse` (#33).
- Under a UTF-8 locale, one URL with an invalid byte in its port gives `NA` instead of aborting `rfc3986` `serialize_url()` or `get_url_key()` (#34).
- Under `"rfc3986"` with `scheme_acceptance = "web"`, hostless `http:example.com/a`, `ftp:example.com`, `ws:example.com` and `file:80` now fail and `file:/etc/hosts` parses (RFC 9110 §4.2.1, RFC 1738 §3.1, RFC 8089 §2) (#37).
- The `rfc3986` URL key and the `url_*_join()` family read a `//host` reference's host as written: `//a%7eb.com/p` and `//a~b.com/p` no longer match (RFC 3986 §4.2) (#43).
- The same holds for a host without a scheme: under the `rfc3986` policy, `a%7eb.com/p` and `a~b.com/p` no longer share a key (RFC 3986 §3.2.2) (#59).
- Under the `rfc3986` policy, a URL key records the scheme of `h.com:80/p` or `tel:1` as written, not inferred, so `tel:1` and `tel:1#f` now match (RFC 3986 §3.1) (#60).
- With `scheme_policy = "infer"`, except under `rfc3986` with general acceptance, and in `whatwg` URL keys, `localhost:3000?x=1` is read as host and port, like `localhost:3000/?x=1` (RFC 3986 §3.2) (#61).
- `javascript:` and `vbscript:` are always read as a scheme, also before a number and with `scheme_policy = "infer"`; `localhost:3000` is still a host and a port (WHATWG URL §4.4, RFC 3986 §3.1) (#139).
- The `url_*_join()` functions are faster with the default `warnings = "allow"`: they no longer work out which rows carry warnings (#49).
- `url_semi_join()` and `url_anti_join()` need memory for the rows, not for every matching pair (#128).
- `warnings = "reject"` and `"error"` in the `url_*_join()` functions also catch `"warning-public-suffix"`: `http://co.uk/` matched without a word, in 3.1.0 too (#113).
- The joins take whole rows of a data frame or matrix column of `y` (an error if `x` is a data.table), and keep a column without a name; both were wrong before (#124).
- `get_url_diagnostics()` and the other host helpers no longer slow down sharply on vectors with many unusual numeric hosts such as `0x7f.1` (#50).
- `resolve_url()` is faster on many links, most of all when they share one base URL: each distinct base is prepared once per call (#51).
- `get_url_diagnostics()`, `get_host_type()` and `check_hosts()` are faster when a URL comes back in the same session: they now use the parse cache, and their URLs count toward `max_full_parse` (#40).
- Parsing many new URLs in one call is faster, most of all when the session has parsed many before: the time per URL no longer grows with the cache (#40).
- A time limit that you set with `setTimeLimit()` or `R.utils::withTimeout()` ends a rurl call with R's own error in every step that rurl takes itself (#121).
- `check_hosts()`, `is_valid_host()` and `check_schemes()` are faster, also on a first call: each reads the parse once instead of up to three times (#53).
- `get_url_diagnostics()` and `check_hosts()` now report the `ipv4-*` facts of a number behind a trailing dot, percent-escapes or fullwidth digits, such as `http://134744072./` (WHATWG URL §3.5) (#63).
- Under `"whatwg"` with `scheme_acceptance = "web"`, `get_parse_verdicts()` reports a hostless `http:` or `HTTPS:#f` as a syntax failure, not a rejected scheme (WHATWG URL §4.4) (#64).
- `host_encoding = "unicode"` and `profile = "seo"` keep a host in ASCII when its decoded form is invalid: `xn--evil-.test` no longer becomes `evil.test` (WHATWG URL §3.3) (#83).
- `format_url()` shows a host in ASCII when its decoded form is invalid (`http://xn--evil-.test/`) or its scheme is not special (`foo://xn--bcher-kva.test/`) (WHATWG URL §3.3, §3.5) (#96).
- Under `"rfc3986"`, `host_encoding = "idna"` and `"unicode"` keep `evil.com%EF%BC%8F.good.test` as written: decoded, its full-width slash passes for a real one; 3.1.0 decoded it (UTS #46 §4) (#112).
- `case_handling = "upper"` leaves a host letter without its own capital as it is: with `host_encoding = "unicode"`, `faß.de` gives `FAß.DE`, not `FASS.DE`, another domain (UTS #46 §4) (#110).
- Under `"whatwg"`, a host with a full stop such as `。` and an invalid `xn--` label now fails: `http://a。xn--a/` no longer reads as `a.xn--a` (WHATWG URL §3.3) (#84).
- An `xn--` label over 16,384 octets gets `domain-invalid-ace-label` without being decoded, and long `xn--` labels take far less time, in the parse too (#97).
- The time to parse a long host that is not ASCII grows with its length (#154).
- Under `"whatwg"`, a Unicode label beside a valid `xn--` label with a `_` parses: `http://bücher.xn--a_-wia/` failed with some punycoder builds, in 3.1.0 too (WHATWG URL §3.3) (#99).
- Under `"whatwg"`, a Unicode host of a web address fails if an `xn--` label in it decodes to another one, as in browsers: `http://xn--xn---ooa.ß/`; 3.1.0 took it (UTS #46 §4.1) (#103).
- `get_url_diagnostics()` and `check_hosts()` give `domain-empty-label` for a label of invisible characters alone, such as U+200B, if the installed punycoder accepts the host; 3.1.0 did not (UTS #46 §4) (#100).
- Under `"whatwg"`, `get_url_diagnostics()` and `check_hosts()` judge an `xn--` label as it maps, not as typed: `http://xn--bcher－kva.example.com/` no longer gets `domain-invalid-ace-label` (UTS #46 §4) (#104).
- `is_valid_host()` and `check_hosts()` fail a host with two dots at the end: `http://a.com../` passed `web` and `dns`, in 3.1.0 too (RFC 1035 §2.3.4) (#115).
- `get_mailto_recipients()` calls `[192.0.2.1.]` `invalid`, not an `address-literal`: no dot ends an IPv4 literal; 3.1.0 took it (RFC 5321 §4.1.3) (#115).
- Under `"whatwg"`, `<` or `>` before U+0338 passes in a host, since normalization joins the two to `≮` or `≯`: `http://%3E%CC%B8.com/` was an error, in 3.1.0 too (WHATWG URL §3.5) (#117).
- A host with letters beyond ASCII no longer gives the warning "input string 1 is invalid in this locale" in a session such as `ja_JP.eucJP`, in 3.1.0 too (#133).
- `get_userinfo()` returns `":p"` for `http://:p@h.test/`, a password without a user name; it gave `NA`, in 3.1.0 too (WHATWG URL §4.5, RFC 3986 §3.2.1) (#85).
- `get_clean_url()` percent-encodes all of a query it keeps, as `serialize_url()` does: under `file:`, `ftp:`, `ws:` and `wss:`, and in a value with a stray `%` (WHATWG URL §4.4) (#86).
- A clean URL that keeps its query writes `+` as it stands, no longer `%2B`: `?q=red+shoes` asked for a plus sign, in 3.1.0 too (WHATWG URL §1.3) (#82).
- A clean URL and `get_query()` write a parameter that they keep as it stands: `?size=40,41`, `?print` and `?a=%2b` stay so, and match their source in a join (WHATWG URL §4.4) (#134).
- `get_query(format = "list")` keeps a value whole: `?k=YQ==` gives `YQ==`. Without a query option it gave `YQ=`, one `=` short, in 3.1.0 too (WHATWG URL §5.1) (#114).
- Under `"rfc3986"`, one raw U+FFFE or U+FFFF in an `xn--` label no longer stops `check_hosts()`, `is_valid_host()`, `get_host_type()` and `get_url_diagnostics()` with an error, as in 3.1.0 (#116).
- `get_query(format = "list")` and `query_param_summary()` return valid UTF-8: `%E9` alone becomes U+FFFD, and stays `%E9` under `"rfc3986"`; it was a broken string, in 3.1.0 too (WHATWG URL §5.1) (#87).
- `get_query(format = "list")` with a query option, and `query_param_summary()`, decode a token with a stray `%`: `caf%C3%A9%` is `café%`, in 3.1.0 it was not (WHATWG URL §1.3) (#94).
- `get_path(path_encoding = "decode")`, `get_clean_url()`, `get_query()` and `format_url()` no longer build a new triplet: `/%2%65` stays, and does not become `/%2e`, a dot; 3.1.0 did (WHATWG URL §1.3) (#95).
- Under `"rfc3986"`, an IP address in brackets is written in lower case under every scheme, with its zeros: `[0ABC::1]` is `[0abc::1]`; 3.1.0 gave `[abc::1]` (RFC 3986 §3.2.2) (#88).
- `www_handling` and `profile = "seo"` leave a `www.` that is part of the registered domain or the whole host: `www.de` became `de`, and `file://www./a` became `file:///a`, in 3.1.0 too (#90).
- `index_page_handling = "strip"` leaves the slash: `/a/index.html` becomes `/a/`; it became `/a`, another path, in 3.1.0 too. `profile = "seo"` is unchanged (RFC 3986 §6.2.3) (#91).
- `index_page_handling = "strip"`, `tidy_url()` and `profile = "seo"` remove only the index pages that `?rurl_options` lists: `index.xml`, `index.js` and `default.png` stay; 3.1.0 removed them (#126).
- `profile = "seo"` drops every port, so `example.com:8080`, which can be another site, becomes `example.com`; keep it with `port_handling = "strip_default"`, and http stays http beside it (#107).
- New argument `missing_scheme`: `"https"` or `"http"` reads `example.com/a` and `//example.com/a` alike, in `safe_parse_urls()`, `serialize_url()` and most `get_*()` and `check_*()` functions, but not in `get_clean_url()` or `get_url_key()` (#105).
- `www_handling` and `trailing_slash_handling` take `"add"`, a new name for `"keep"`: it adds a `www.` or a slash where one is missing. `"keep"` still works (#105).
- `resolve_url()` now returns the whole address, with its query, port, user name, password and `#` part. Up to 3.1.0 it cleaned the result; for that use `get_clean_url(resolve_url(link, page))` (#105).
- `resolve_url()` takes no option that cleans, and `output = "clean"` is an error. `form = "normalized"` moves to `serialize_url()` and works here with a warning until 5.0.0 (#106).
- `resolve_url()` stops at, say, 5 links and 3 base URLs, where it used bases again, and gives `NA` for an element that isn't a string, such as `NULL` or a number (#125).
- One name for one thing: `url_standard` replaces `standard` in `serialize_url()` and `url_key_policy()`, and `tld_source` replaces `source` in `get_domain()`, `get_subdomain()`, `get_tld()` and `get_parse_status()` (#106).
- Outside `get_clean_url()`, `safe_parse_url()` and `safe_parse_urls()`, most old option names give a warning with the call to write instead, and stop working in 5.0.0; see "Old names" in `?rurl_options` (#106).
- An option that can't change the answer is an error that says what to write, such as `www_handling` in `get_host()` or `trailing_slash_handling` in `get_path()` (#106).
- Options need their full name: `safe_parse_urls(x, "https")` and `get_host(x, url_std = "rfc3986")` are errors. Only `get_clean_url()` still takes them by position (#106).
- `get_query()` and `query_param_summary()` choose parameters as `tidy_url()` does, with `query`, `params_keep` and `params_drop`; `query_param_summary()` also takes `missing_scheme` (#106).
- `params_keep = "id"` alone now keeps only `id` in `get_query()`, which ignored it, and in `query_param_summary()`, where it spared `id` from the trackers (#106).
- `subdomain_levels_to_keep` keeps the dot at the end of a host: `shop.h.com.` becomes `h.com.`; it became `h.com`, another host, in 3.1.0 too (WHATWG URL §3.1) (#92).
- `subdomain_levels_to_keep` and `www_handling = "if_no_subdomain"` follow the domain list: with `"icann"`, `a.user.github.io` is cut to `github.io`; 3.1.0 cut it to `user.github.io` (#93).
- Under `"rfc3986"`, both options read a percent-encoded suffix too, as `domain` does: `http://h.%D1%80%D1%84/` gets its `www.`; 3.1.0 left such hosts alone (RFC 3986 §3.2.2) (#109).
- URL keys and joins take `file:/x`, `file:x` and `file:///x` as one URL under `"whatwg"`, and ignore `:21` under ftp, `:80` under ws and `:443` under wss (WHATWG URL §4.6) (#89).
- `www_handling` leaves `www.` on a host that is a public suffix itself, such as `www.kobe.jp`: `kobe.jp` is another site (#136).
- `trailing_slash_handling = "strip"` removes every slash at the end, `index_page_handling = "strip"` every index page, and `www_handling = "strip"` every `www.` (#136).
- `trailing_slash_handling = "add"` gives an empty path its slash under RFC 3986 too: `https://example.com` becomes `https://example.com/` (RFC 3986 §6.2.3) (#136).
- `subdomain_levels_to_keep` now works before `www_handling`, and writes `www2.` as `www.` where it removes a level: with `profile = "seo"` and `1`, `blog.www.example.com` gives `example.com` (#136).
- `subdomain_levels_to_keep` no longer writes `www.` twice: with `1`, `www.x.www.example.com` gives `www.example.com` (#146).
- `case_handling = "lower"` and `"upper"` also change escaped letters and write them as escapes: `/%C3%89` and `/É` both become `/%C3%A9` (WHATWG URL §4.4) (#136).
- `case_handling = "lower"` and `"upper"` also change an escaped letter from A to Z, which stays an escape: with `"lower"`, `/%41` becomes `/%61` (WHATWG URL §4.4) (#167).
- `index_page_handling = "strip"` with `path_encoding = "decode"` also removes `/index%2Ehtml` (RFC 3986 §6.2.2.2) (#136).
- Keys from `get_url_key()` sort and order fast, and in the same order in every locale: 20,000 take less than 0.1 seconds (#135).
- A key prints as a short checksum, `<url_key 1b2f9a04>`, so different keys look different. An error of `relationship` in a join names the rows by number (#135).
- `get_url_key()` and the joins refuse a `url_key_policy()` object saved by another version of rurl. Make a new one (#135).
- `c()`, `key[i] <- value` and `rbind()` of data frames keep `attr(key, "keyability")`, the reasons why keys are `NA` (#135).
- `format_url()` hides the user name and password of an address inside another one too, as in `jdbc:postgresql://user:pw@db.example/x`, and the password in `user:pw@host.example` (WHATWG URL §4.8.3) (#123).
- `get_clean_url()` removes the user name and password behind schemes such as `jdbc:`, and gives `NA` for `user:pw@host.example/x`, where `user` reads as the scheme (WHATWG URL §4.4) (#123).
- `format_url()` writes the ASCII form of an international host as `<host: xn--mnchen-3ya.de>`, in angle brackets, which it never takes from the URL (WHATWG URL §4.8.3) (#122).
- `format_url()` shows every invisible character, line break and unusual blank as a code, such as `<U+2028>`; most, such as hidden tag characters, were raw, in 3.1.0 too (WHATWG URL §4.8.3) (#108).
- After `pslr::psl_use()`, domains, suffixes and the parse status of cached URLs now follow the new list, where the installed `pslr` has `psl_identity()` (#65).
- A parameter, an address or a column called `NA` is told apart from a missing value on every supported version of R (#142).
- `srsltid`, `_ga` and `hsa_*` count as known trackers: `query = "drop_trackers"` and `query_handling = "filter"` drop them, and `tidy_url()` no longer names them in its message (#120).
- `www_handling` adds no `www.` where that names another site: `http://kobe.jp/` stays, since `www.kobe.jp` is a public suffix (#143).
- `get_mailto_recipients()` checks an IPv6 literal against the whole grammar: `[IPv6:::1.]` and `[IPv6:1::2::3]` are `invalid`, not an `address-literal` (RFC 5321 §4.1.3) (#119).
- Under `"rfc3986"`, `host_encoding = "idna"` and `"unicode"` map a percent-encoded host first: `b%C3%9Ccher.de` gives `xn--bcher-kva.de`, as `domain` does (UTS #46 §4) (#118).
- Under `"rfc3986"`, `domain`, `tld`, `get_subdomain()` and the `www.` and subdomain options read that mapped name: `a.b%C3%BCcher.de` has the subdomain `a` (RFC 3986 §3.2.2) (#118).
- Under `"rfc3986"`, `check_hosts()` and `get_url_diagnostics()` judge the name that a percent-encoded host holds: `b%C3%BCcher.de` gets no `domain-std3-violation` (RFC 3986 §3.2.2) (#118).
- Every function that takes a vector of URLs reads a factor by its labels, and a logical column of nothing but `NA` as missing URLs (#137).
- `http://com/` has the status `"warning-public-suffix"`, as `http://co.uk/` has, and `"known"` in `layer3_annotation_state` (#137).
- Under `"rfc3986"` with `scheme_acceptance = "web"`, a URL refused for its missing host, such as `http:example.com`, has no parts: `safe_parse_url()` gives `NULL` (RFC 9110 §4.2.1) (#137).
- `get_url_diagnostics()` judges the resolved path and leaves opaque ones alone: `data:,a/%2e%2e/b` has no `encoded-dot-segment`. `ws://e.com/#` has a fragment (WHATWG URL §4.4) (#137).
- `get_mailto_recipients()` calls a domain in brackets `"invalid"` unless all between them is printable ASCII (RFC 6068 §2) (#137).
- `check_hosts()` stops at a name in `rules` that is no rule, and `rules = NULL` means all five (#137).
- `url_profile()` lists every option that you add, such as `scheme_policy`, and an option given twice is an error (#137).
- A wrong value of an option is an error with the option's name in `get_query()`, `get_subdomain()`, `query_param_summary()` and the joins, whose errors all have the class `rurl_url_join_error` (#137).
- `path_normalization = NULL` means the default, as `NULL` does for the other options (#137).
- `params_keep` and `params_drop` patterns with several `*` take time in proportion to the length of the name (#137).

### Breaking changes

- `canonical_join()` is gone. To match the same URL, use `url_inner_join()` and the other `url_*_join()` functions; to match cleaned URLs, `merge(..., incomparables = NA)` on `get_clean_url()` columns (#8).

## rurl 3.1.0

### New features

- British spellings are accepted as aliases: `serialise_url()` for `serialize_url()`, `path_normalisation` for `path_normalization`; supplying both is an error, and `path_normal =` no longer partially matches (`SEOR-qwomlgjd`).
- `check_schemes()` reports a new reasons token, `no-authority`, for a URL with a scheme but no authority, such as `mailto:someone@example.com`, per RFC 3986 §3 or WHATWG (`RURL-ktpjscne`).
- `get_url_diagnostics()` and `check_hosts()` report `domain-invalid-ace-label` for an `xn--` label that is not a genuine A-label, per UTS #46 §4.1; parsing is unchanged (`RURL-vicyvlvh`).

### Bug fixes

- `host_encoding = "unicode"` again decodes an A-label with non-LDH code points, `xn--a_-wia.example` to `a_ä.example`, under punycoder 1.3.0, per RFC 3492 §6.2 (`RURL-oizpyvdz`).
- Under `url_standard = "whatwg"`, a host whose UTS-46 mapping yields a forbidden domain code point, such as fullwidth `＃`, now fails the parse, per WHATWG host parsing (`RURL-crsrkcoh`).
- `safe_parse_url()`, `safe_parse_urls()` and their accessors no longer fail on very long URLs with "variable names are limited to 10000 bytes" (`RURL-tlmoybsl`).

## rurl 3.0.1

No user-facing changes.

## rurl 3.0.0

### Breaking changes

- `profile = "seo"` (and `"canonical"`) now sets `url_standard = "whatwg"` and `host_encoding = "unicode"`, so cleaned URLs resolve `.`/`..` segments and render hosts in Unicode (ADR 0017).
- `trailing_slash_handling = "strip"` keeps the `/` when the host is only dots: `get_clean_url("http://./", profile = "seo")` now returns `"https://./"` (ADR 0017).
- `profile = "seo"` now keeps non-default ports, and `port_handling = "strip_default"` judges the default on the input scheme, not the rendered one, per RFC 3986 §6.2.3 (`RURL-msybcxgq`).
- Under `url_standard = "whatwg"`, the default and `"unicode"` host renderings apply UTS-46 mapping, so `BÜCHER.example` renders `bücher.example`, per WHATWG host parsing (`RURL-nuqhbxvc`).
- `profile = "seo"` now drops the whole query (`query_handling = "drop"`, was `"filter"`); pass `query_handling = "filter"` to keep non-tracker parameters (ADR 0017).
- rurl no longer depends on `curl` or the system `libcurl`; parsing is in-tree with unchanged output, so code relying on rurl to load `curl` must declare it.
- `canonical_join()` warns, with class `"rurl_legacy_join_dial_warning"`, when a presentation dial is passed through `...`; results are unchanged.
- `safe_parse_url()` no longer reports `host`, `user`, `domain` or `tld` for a `mailto:` URL under `scheme_acceptance = "general"`; `get_host()` and the other accessors still decompose it.
- Under `url_standard = "whatwg"`, `resolve_url()` applies WHATWG reference parsing before the merge, so `"http:g"` is relative and `\` reads as `/`; `NULL` is unchanged.
- Under a named `url_standard`, `resolve_url()` matches a scheme per RFC 3986 §3.1, so a colon in a relative first segment is no longer a scheme; such a base returns `NA`.
- `get_host_type()`, `get_url_diagnostics()` and `get_scheme_class()` now require `url_standard` (`"whatwg"` or `"rfc3986"`); omitting it or passing `NULL` is an error.

### Bug fixes

- `serialize_url(standard = "rfc3986", form = "source")` reproduces the input's scheme, query and fragment as written, including hex case and raw bytes ≥ 0x80 (RFC 3986 §5.3) (`RURL-gkmwqpos`).
- Under `url_standard = "rfc3986"`, the `query` and `fragment` columns, `get_query(decode = FALSE)`, `get_fragment()` and the `rfc3986` URL key keep source hex case and raw non-ASCII bytes (`RURL-bpfumnbj`).
- `serialize_url(standard = "rfc3986", form = "normalized")` now percent-encodes raw non-ASCII query and fragment bytes on the general route too (`foo://h/p?q=ü` → `foo://h/p?q=%C3%BC`) (`RURL-bpfumnbj`).
- With `profile = "whatwg"` and `scheme_policy = "require"`, a dotted scheme that looks like `host:port` (`www.php.net:80/index.php`) parses as a scheme instead of failing (WHATWG URL scheme state) (`RURL-lxdwuacn`).
- `resolve_url()` keeps the `/.` guard when a resolved path starts with `//` and has no authority: `non-spec:/.//path`, not `non-spec://path` (RFC 3986 §3.3) (`RURL-bedensww`).
- `resolve_url(url_standard = "whatwg")` applies the WHATWG `file:` drive-letter rules against a `file:` base, and `file://C:/` now parses as `file:///C:/` (`RURL-ufsltsit`).
- Under `url_standard = "whatwg"`, `..` no longer removes a lone drive letter from a `file:` path: `file:///C:/../` stays `file:///C:/` (WHATWG URL "shorten a URL's path") (`RURL-msefniuz`).
- The WHATWG host "ends in a number" check runs after percent-decoding and UTS-46 mapping, so encoded or fullwidth IPv4 hosts parse as addresses (WHATWG URL host parser) (`RURL-lxdwuacn`).
- `serialize_url(standard = NULL)` is now an error instead of silently serializing as `"whatwg"` (`RURL-ouorolhb`).
- `index_page_handling = "strip"` no longer leaves a path ending in `.` or `..`: `http://example.com/../index.html` now cleans to `http://example.com/`.
- `host_encoding = "unicode"`, and so `profile = "seo"`, keeps a trailing root dot: `example.com.` no longer becomes `example.com`.
- Error rows, including hostless `file:` errors such as `file:C:/W` and `file:.`, now return `NA` for `clean_url` instead of a string with a fabricated authority.
- Index-page and trailing-slash stripping no longer treat an encoded `%2F` as a path separator when combined with `path_encoding = "decode"` or `"encode"`.
- An input element marked `Encoding(x) <- "bytes"` becomes a `parse_status = "error"` row instead of aborting the whole vectorized call.
- Under `url_standard = "rfc3986"`, an authority-only URL has an empty path, not `"/"`; `form = "normalized"` adds the `/` for every scheme (RFC 3986 §6.2.3) (`RURL-epoinamh`).
- Under `url_standard = "rfc3986"`, a percent-encoded internationalized host gets `domain` and `tld` again, and `parse_status` is `ok` instead of `warning-invalid-tld`.
- Host acceptance of the 15 WHATWG code points (`whatwg`) and the 11 `sub-delims` (`rfc3986`) no longer depends on slash count, control characters elsewhere or the scheme. (ADR 0013)
- Under `url_standard = "rfc3986"`, a component ending in a raw LF, VT, FF or CR is rejected, and `foo://h:80\v/` no longer reads as port 80.
- Under `url_standard = "rfc3986"`, host percent-decoding happens only in `form = "normalized"`, for every scheme, and non-unreserved triplets like `%7C` stay encoded (RFC 3986 §6.2.2.2).
- Under `url_standard = "rfc3986"`, a `%7F` in the host stays encoded instead of decoding to a raw DEL, and surviving host triplets keep uppercase hex (RFC 3986 §6.2.2).
- A host-less `file:` URL has an empty host under `whatwg`, so `serialize_url()` emits `//`: `file:C|/m/` → `file:///C:/m/` (`RURL-uhwivndf`).
- `serialize_url()` no longer invents userinfo or drops the host for backslash inputs in the CVE-2020-26291 hostname-confusion family (`RURL-yeikpnan`).
- `url_standard = "whatwg"` percent-encodes the `user` and `password` columns with the userinfo percent-encode set: `a^b` becomes `a%5Eb`, `é` becomes `%C3%A9`.
- The general/opaque route now reports `user` and `password` instead of `NA`, splitting the userinfo at the first `:`.
- `url_standard = "whatwg"` accepts a userinfo containing a space, C0 control or DEL, percent-encoding it: `http://a b@host/` gives user `a%20b`.
- `url_standard = "whatwg"` strips leading and trailing C0 control or space from the input and reports `leading-trailing-stripped` in `get_url_diagnostics()` (WHATWG URL basic parser step 1) (`RURL-yvxpanix`).
- Under `scheme_acceptance = "general"`, opaque paths are C0-percent-encoded and VT or FF no longer fail the parse; under `whatwg`, `path_encoding = "encode"` encodes `^` (`RURL-qxpgcwie`).
- Under `scheme_acceptance = "general"`, non-special IPv6 hosts are WHATWG-serialized: `[1:2:0:0:5:0:0:0]` → `[1:2:0:0:5::]` (`RURL-cyxegfjs`).
- Under `scheme_acceptance = "general"`, tab, LF and CR are stripped for non-special schemes too, so `foo://ho<TAB>st/` gives host `host` (`RURL-lsgdeisl`).
- Under `scheme_acceptance = "general"`, an opaque URL ending in `:<digits>`, such as `urn:ietf:rfc:2648`, now parses instead of failing (`RURL-jnvtttfm`).
- `url_standard = "whatwg"` with `scheme_acceptance = "general"` rejects host-missing authorities such as `sc://@/`, `sc://:/` and `data://:` (WHATWG URL host state).
- `url_standard = "rfc3986"` applies RFC 3986's generic grammar to every scheme, rejecting raw `|`, `\`, `"` and a repeated `@` in an authority (RFC 3986 Appendix A).
- `safe_parse_urls()` turns a list element of the wrong length into an error row instead of failing the call.
- `safe_parse_urls()` no longer copies input names into the result's row names.
- `get_mailto_recipients()` no longer errors when `scheme_acceptance` is left at its default.

### New features

- New `check_schemes()` reports each URL's scheme, class and `allowed` status against an `allowed_schemes` allowlist; it never changes how a URL parses (ADR 0006) (`RURL-zfycisur`).
- New `credential_handling = c("strip", "reject")` on `get_clean_url()`, `safe_parse_url()`, `safe_parse_urls()` and profiles; `"reject"` returns `NA` for URLs carrying userinfo (RFC 3986 §3.2.1) (`RURL-kjrjbhef`).
- New `get_url_key()` and `url_key_policy()` return a versioned identity key that no cleaning option affects; unparseable input keys to `NA`, with the reason in `attr(, "keyability")`.
- New `url_inner_join()`, `url_left_join()`, `url_right_join()`, `url_full_join()`, `url_semi_join()` and `url_anti_join()` join data frames on `get_url_key()`, keeping duplicate matches; `canonical_join()` is unchanged.
- New `serialize_url()` returns the full standard serialization, credentials and fragment included; `standard = "rfc3986"` takes `form = "source"` or `"normalized"` (RFC 3986 §5.3, §6.2.2). Scheme-less input returns `NA`.
- New `format_url()` renders a URL for display: credentials become `<redacted>`, invisible and bidirectional-control code points become `<U+XXXX>`, and IDN hosts show both spellings.
- `resolve_url()` gains `output = "serialized"`, returning the resolved URL through `serialize_url()`; it requires an explicit `url_standard`. The default `output = "clean"` is unchanged.
- New `get_parse_verdicts()` splits `parse_status` into syntax, policy and Public Suffix List annotation verdicts; `parse_status` is unchanged and not deprecated.
- `get_password()`, `get_query()`, `get_fragment()` and `get_port()` gain `url_standard`, `scheme_policy` and `scheme_acceptance`; output at the defaults is unchanged.

### Documentation

- `?get_url_diagnostics` gains a canonical list of all 32 diagnostic tokens, their meanings and the postures they fire under.
- `safe_parse_url()` documents that its `query` and `fragment` columns are percent-encoded under `url_standard = "whatwg"`.
- `vignette("url-standard")` gains a *Conformance posture* section with the WHATWG and RFC 3986 conformance figures and their limits.
- `vignette("url-standard")` documents `scheme_acceptance` as its own axis: `"general"` parses `mailto:`, `data:` and `tel:`, and `url_standard` decides how the result reads.

### Dependencies

- rurl now requires punycoder 1.2.1 and pslr 1.1.1 or later, both installed from CRAN; the GitHub `Remotes:` pins are gone.

## rurl 2.7.0

### Breaking changes

- `file:` URLs under `url_standard = "rfc3986"` and the default (`NULL`) are parsed by rurl, not libcurl, so results no longer differ by operating system (`RURL-obsweger`).
- Under `url_standard = "rfc3986"` and `NULL`, `file:` URLs must be valid RFC 3986: `file://C|/x`, backslash paths and `file://[example]/` are errors; `file://C%7C` still parses (RFC 8089 Appendix E).
- Under `url_standard = "rfc3986"` and `NULL`, a port in a `file:` URL is a parse error, and userinfo is now reported in the `user` column (RFC 8089 §2, Appendix E.1).
- Diagnostic `file-forbidden-component` is replaced by `file-userinfo-extension` and `file-component-outside-rfc8089`.
- Returned non-ASCII character components are marked `Encoding() == "UTF-8"` (was `"unknown"`); bytes are unchanged, but `identical()` against unmarked strings can differ.

### New features

- New `engine` argument on `safe_parse_url()`, `get_domain()`, `get_tld()` and related functions resolves against a given `pslr::psl_engine()`; requires `pslr` (>= 1.1.0) (`RURL-mhibnqbd`).
- New `scheme_acceptance` argument (`"web"` default, `"general"`): `"general"` parses opaque, non-special, generic and `file:` URLs, and recognizes `ws:`/`wss:` (ADR 0012).
- Under `scheme_acceptance = "general"`, `get_host()`, `get_domain()`, `get_tld()`, `get_subdomain()`, `get_user()` and `get_userinfo()` extract a `mailto:` first recipient's parts (ADR 0012).
- `get_scheme()` and `get_scheme_class()` gain `scheme_acceptance`, `scheme_policy` and `url_standard`; under `"general"` `mailto:` is `"mailto"` and `"non-special"`.
- New `get_mailto_recipients()` returns one row of structural facts per `mailto:` recipient; `smtp_wire = TRUE` adds SMTP wire facts (RFC 6068 §2, RFC 5321).
- New `profile` argument (`"browser"`, `"whatwg"`, `"rfc-syntax"`, `"seo"`/`"canonical"`) and `url_profile()` inspector; explicit arguments override the profile (ADR 0012).
- `get_url_diagnostics()` reports 11 new facts for general-mode parsing, only under `scheme_acceptance = "general"` (ADR 0012).
- New `is_valid_host()` and `check_hosts()` test whether a parsed host is a practical `web`, `dns`, `registrable`, `seo` or `url` host.

### Bug fixes

- Output no longer depends on the session character set: under `LC_ALL=C`, IDN `domain`/`tld` were `NA` and non-ASCII paths were mis-encoded (`RURL-vzqmwthu`).
- Scheme and host case folding is ASCII-only (RFC 3986 §6.2.2.1), so Turkish or Azeri sessions no longer yield `wıkı.example.com` or reject `FILE:` (`RURL-ugfpuotu`).

## rurl 2.5.0

### New features

- `path_encoding` now combines with any `url_standard` profile instead of raising an error; `"encode"` gives the browser form, e.g. `/école` to `/%C3%A9cole` (ADR 0011).

### Bug fixes

- `url_standard = "rfc3986"` accepts RFC 3986 `reg-name` sub-delimiters (`! $ & ' ( ) * + , ; =`) in hosts (RFC 3986 §3.2.2).
- `url_standard = "whatwg"` accepts IPv4 hosts with empty hex parts, such as `https://0x.0x.0`, serialized as `0.0.0.0`.
- `url_standard = "whatwg"` with `host_encoding = "idna"` applies UTS-46 ignored-code-point mappings, so `https://a%C2%ADb/` becomes `https://ab/`.

## rurl 2.4.0

### New features

- New `scheme_policy` argument: `"infer"` (default) adds `http://` to scheme-less hosts, `"require"` makes them `parse_status = "error"` (ADR 0010).

## rurl 2.3.0

### Bug fixes

- `url_standard = "whatwg"` strips ASCII tab, LF and CR from input before parsing and reports `control-char-stripped` (WHATWG URL basic parser).
- `url_standard = "whatwg"` rejects forbidden host code points and failed domain-to-ASCII hosts as `parse_status = "error"` (WHATWG URL host parsing).
- `url_standard = "whatwg"` maps U+3002, U+FF0E and U+FF61 to `.` in the authority, so `http://127。0。0。1/` becomes `http://127.0.0.1/` (UTS-46).
- `url_standard = "whatwg"` accepts host code points `! " $ & ' ( ) * + , ; = ` { }` that libcurl rejects and reports `host-charset-shimmed` (ADR 0009).

### Diagnostics

- New `get_url_diagnostics()` tokens `control-char-stripped` and `host-charset-shimmed`, emitted under `"whatwg"`.

## rurl 2.2.2

### Bug fixes

- `url_standard = "whatwg"` rejects hosts ending in an invalid numeric label, such as `http://foo.09` or `http://1.2.3.08` (WHATWG URL IPv4 parser).

## rurl 2.2.1

### Packaging

- `Remotes:` now pin `pslr@v1.0.2` and `punycoder@v1.2.0`, so a fresh `pak` install resolves again.

## rurl 2.2.0

### New features

- New `url_standard` selector (`NULL` default, `"rfc3986"`, `"whatwg"`) on the parsers, accessors and `canonical_join()`; conflicting `path_encoding`, `path_normalization` or `case_handling` values error.
- New `port_handling` option for `clean_url`: `"exclude"` (default), `"keep"`, `"strip_default"`, `"strip_all"`.
- Under `url_standard = "whatwg"`, a literal backslash is a path separator for `http`, `https` and `ftp`; `%5C` never is.
- New `resolve_url()` resolves relative references against a base URL and returns the resolved `clean_url` (RFC 3986 §5).

### Diagnostics and classification helpers

- New `get_host_type()`, `get_scheme_class()` and `get_url_diagnostics()`, returning `NA` unless `url_standard` is set.

### Documentation

- New `url_standard` vignette comparing RFC 3986 and WHATWG on canonical cases.

## rurl 2.1.0

### New features

- `safe_parse_url()` and `safe_parse_urls()` gain `domain_ascii`, `domain_unicode`, `tld_ascii` and `tld_unicode` columns, independent of `host_encoding`.

## rurl 2.0.0

### New features

- New `query_handling` option (`"drop"` default, `"filter"`, `"allow"`, `"keep"`) with `params_keep`, `params_drop`, `sort_params` and related options keeps query parameters in `clean_url`.
- `get_clean_url()` and `get_query()` gain the query-filter arguments; `get_query()` defaults to `query_handling = "keep"`.
- New `query_param_summary()` tabulates query parameters across URLs, with a `would_drop` preview of `query_handling = "filter"`.
- The `clean_url` query is exempt from `case_handling`.

### Breaking changes

- `path_normalization = "none"` keeps `.`/`..` segments, and `%2e` is never resolved as traversal (RFC 3986 §5.2.4).
- Scheme-less input that is not host-shaped, such as `"example"` or `"/relative/path"`, returns `parse_status = "error"`; `localhost` is still accepted.
- Non-canonical IP literals (integer, hex, octal, short-form, out-of-range, leading-zero octets) return `"error"` instead of a coerced address.
- Only `http`, `https`, `ftp` and `ftps` are supported; any other scheme, including `mailto:` and `ws://`, returns `"error"`.
- New `parse_status` `"warning-userinfo"` for scheme-less userinfo input such as `"user@example.com"`, with `clean_url = NA`.

### Performance

- `safe_parse_urls()` parses each unique URL once, and accessors with different options share one cache entry per URL.

### Behavior changes

- `get_*()` accessors return unnamed vectors instead of vectors named by the input URLs.
- The `full_parse` cache is bounded at 100000 entries by default; `rurl_cache_config(max_full_parse = Inf)` restores the old behavior.
- An empty `query`, `fragment`, `user` or `password` is reported as `NA` on every libcurl version.
- `safe_parse_urls()` accepts factor input.

### Bug fixes

- Scheme-less `host:port` input such as `"example.com:8080/x"` now reports `"ok"` instead of `"error"`.
- Path, fragment and userinfo are no longer percent-decoded during parsing, so `clean_url` changes for percent-encoded paths.

## rurl 1.4.1

### Bug fixes

- IPv6 literals with an embedded IPv4 tail, such as `[::ffff:127.0.0.1]`, report `is_ip_host = TRUE` and `"ok"` (RFC 4291 §2.2).

### Infrastructure

- `oysteR` and `rosv` added to Suggests for dependency vulnerability audits.

## rurl 1.4.0

### Dependencies

- Requires `pslr` (>= 1.0.2) and `punycoder` (>= 1.2.0).

### Accessor improvements

- `get_path()` gains `path_normalization`, `index_page_handling`, `trailing_slash_handling` and `path_encoding`.
- `get_scheme()` gains `scheme_relative_handling`; `get_parse_status()`, `get_clean_url()` and `get_host()` gain `source`.
- `get_host()`, `get_domain()`, `get_tld()` and `get_subdomain()` gain `host_encoding`.

### Behavior change

- `get_domain()`, `get_tld()` and `get_subdomain()` follow `host_encoding` (default `"keep"`); pass `"unicode"` for the previous output.

### Documentation & metadata

- New package help page, `?rurl`.

## rurl 1.3.0

### Dependencies

- Public Suffix List matching is delegated to `pslr` (>= 1.0.1); `punycoder` (>= 1.1.0) is required.

### Behavior changes (PSL correctness)

- Wildcard and exception rules are honored, e.g. `get_tld("a.b.kobe.jp")` is `"b.kobe.jp"` and `get_tld("www.ck")` is `"ck"`.
- IDN hosts resolve a registered domain in every section, e.g. `get_domain("example.рф")`.
- `domain` follows `tld_source`, so a host with no suffix in that section gets `domain = NA`.

### Cache changes

- The `domain` and `tld` caches and their `rurl_cache_config()` arguments are removed.

## rurl 1.2.0

### Dependencies

- Requires `punycoder` (>= 1.0.0), now on CRAN.

### Behavior changes

- `case_handling` defaults to `"lower_host"` everywhere, so `get_path()` no longer lowercases paths (RFC 3986 §6.2.2.1).

## rurl 1.1.0

### New features

- `canonical_join()` gains `name_A` and `name_B` to set output column names.
- `canonical_join()` gains `join_parse_status`; `"ok_or_warning"` also joins `warning-*` rows.
- New `rurl_cache_info()` and `rurl_cache_config()` inspect and configure the memoization caches.

### Bug fixes

- `safe_parse_url()` returns `port` as an integer, and `safe_parse_urls()` no longer errors on URLs with a port.
- Bracketed IPv6 hosts are detected as IP hosts, with `parse_status = "ok"`.

### Behavior changes (potentially breaking)

- `subdomain_levels_to_keep = N` keeps the `N` rightmost subdomain labels instead of all of them.

---

## rurl 1.0.0

- First stable release, tagged `v1` on GitHub on 2026-02-16.

---

## rurl 0.3.0

### Highlights

- New `case_handling` and `trailing_slash_handling` parameters in `safe_parse_url()` and `get_clean_url()`.
- New `canonical_join()` joins datasets on normalized URL keys.
- Better handling of malformed schemes like `htp://`, scheme-less URLs with ports, and IPv6.

---

## rurl 0.2.0

### Highlights

- Accurate TLD extraction for ASCII and Unicode domains.
- Falls back gracefully when `urltools` is unavailable.
- NFC normalization with `stringi`.

## rurl 0.1.3

### Improvements

- Dropped the `psl` dependency; registered domains come from a built-in Public Suffix List.

### Documentation

- LICENSE clarifies MIT plus Mozilla Public Suffix List attribution.

## rurl 0.1.2

### Stabilization & Coverage

- Examples for all exported functions.
- Removed `hello()`.

## rurl 0.1.0

- All `get_*()` functions are vectorized over character vectors.
- Uses `curl` and `psl` for parsing.
