# URL parsing: public parse functions, scalar wrapper, and impl orchestration.

#' Parse a URL comprehensively, extracting and deriving all relevant components.
#'
#' This function serves as the core URL processing engine. It parses a URL,
#' handles protocol and www prefix modifications, detects IP addresses,
#' and derives components like the registered domain and top-level domain (TLD).
#' Results are memoized for performance when processing large datasets.
#'
#' @param url A single URL string to be parsed. For vectors, use
#'   \code{\link{safe_parse_urls}}.
#' @param protocol_handling A character string specifying how the scheme is
#'   presented in \code{clean_url}. Defaults to "keep". It changes nothing
#'   else: the \code{scheme} column, \code{get_scheme()}, the other components
#'   and \code{parse_status} always report the parse of the input (ADR 0010).
#'   `scheme_acceptance` controls admission. For example, `mailto:`
#'   and `ws:` are admitted by default and rejected under `"web"`.
#'   See `scheme_policy` for scheme-less inputs.
#'   \itemize{
#'     \item{"keep": \code{clean_url} carries the parsed scheme, including
#'     HTTP when you opt into scheme inference.}
#'     \item{"none": \code{clean_url} carries the input's own scheme, and
#'     no scheme for a scheme-less host, a \code{host:port} form such as
#'     \code{"example.com:8080"} included where rurl reads it as host and
#'     port (under \code{"rfc3986"} with general acceptance it reads
#'     \code{example.com} as the scheme, which is kept).}
#'     \item{"strip": \code{clean_url} drops the scheme of an http or https
#'     URL; any other scheme (\code{ftp:}, \code{file:}, \code{mailto:}) is
#'     kept.}
#'     \item{"http": \code{clean_url} presents an http or https URL as
#'     "http"; any other scheme (\code{ftp:}, \code{mailto:}) is kept.}
#'     \item{"https": \code{clean_url} presents an http or https URL as
#'     "https"; any other scheme is kept.}
#'   }
#' @param www_handling A character string specifying how to handle "www"
#'   and `www[number]` prefixes in `clean_url` only. Defaults to "none".
#'   With `scheme_acceptance = "general"`, only HTTP(S) hosts receive
#'   www and subdomain cleaning. The parsed host, domain, TLD and status
#'   always describe the input.
#'   `get_host()`, `get_domain()` and `get_subdomain()` error if the requested
#'   cleaning would change the component they return for any input.
#'   \itemize{
#'     \item{"none": (Default) Leaves the host's www prefix (or lack thereof)
#'     untouched.}
#'     \item{"strip": Removes any "www." or `www[number].` prefix.}
#'     \item{"keep": Ensures the host starts with "www.". If it has
#'     `www[number].`, it's normalized to "www.". If no www prefix, "www." is
#'     added. An empty input host remains empty.}
#'     \item{"if_no_subdomain": If the host is a bare registered domain (e.g.,
#'     "example.com"), "www." is added. If the host already has a "www." or
#'     `www[number].` prefix, it is normalized to "www." (e.g.,
#'     "www1.example.com" becomes "www.example.com"; "www1.sub.example.com"
#'     becomes "www.sub.example.com"). If a non-www subdomain exists (e.g.,
#'     "sub.example.com" or the normalized "www.sub.example.com"), the host is
#'     not further altered. An empty input host remains empty.}
#'   }
#' @param tld_source Which TLD source to use for TLD extraction: "all", "icann",
#'   or "private". Defaults to "all".
#' @param case_handling A character string specifying how to handle the case of
#'                      the cleaned URL. Defaults to "lower_host", the
#'                      RFC 3986 §6.2.2.1 normalization (scheme and host are
#'                      case-insensitive and folded to lowercase; the path is
#'                      case-sensitive and preserved).
#'   \itemize{
#'     \item{"lower_host": (Default) Lowercases scheme and host only; the path
#'     keeps its original casing.}
#'     \item{"keep": Preserves casing of the reconstructed URL.}
#'     \item{"lower": Converts the cleaned URL to lowercase.}
#'     \item{"upper": Converts the cleaned URL to uppercase.}
#'   }
#'   `case_handling` is governed by `url_standard` (ADR 0020 D4a). Under
#'   `"whatwg"`, the default, the parsed `scheme`, `host` and `path` always
#'   carry the WHATWG case ("lower_host"); `"lower"` and `"upper"` then
#'   shape `clean_url` only, and `"keep"` is an error, since the parsed URL
#'   no longer holds the input's scheme and host case. Under `"rfc3986"`
#'   only `"lower_host"` is accepted. `profile = "rfc-syntax"` takes any
#'   value.
#' @param trailing_slash_handling A character string specifying how to handle
#'   trailing slashes in the path of `clean_url`. Defaults to "none". It
#'   shapes `clean_url` only: the `path` column is the input's path, since
#'   `/dir` and `/dir/` are different paths (WHATWG URL path state, RFC 3986
#'   section 6.2.3). Under general admission, WebSocket and FTP URLs
#'   keep their index pages and trailing slashes.
#'   \itemize{
#'     \item{"none": (Default) No specific handling is applied. Path remains as
#'     is after initial parsing.}
#'     \item{"keep": Ensures a trailing slash. If a path exists and doesn't end
#'     with one, it's added. If path is just "/", it's kept.}
#'     \item{"strip": Removes a trailing slash if present, unless the path is
#'     solely "/".}
#'   }
#' @param index_page_handling A character string specifying how to handle
#' index/default pages in `clean_url`. Defaults to "keep". Like
#' `trailing_slash_handling`, it never changes the `path` column.
#'   \itemize{
#'     \item{"keep": (Default) Leave index/default page segments untouched.}
#'     \item{"strip": Remove a trailing index.* or default.* segment
#'     (case-insensitive).}
#'   }
#' @param path_normalization,path_normalisation How to normalize path
#' structure. Defaults to "none". \code{path_normalisation} is the British
#' spelling, accepted as an alias: pass one or the other, not both. rurl owns
#' dot-segment resolution: the path is read from the input verbatim (never
#' from a pre-normalized path), so \code{"none"} preserves
#' \code{.} / \code{..} segments (\code{/a/../b} stays \code{/a/../b}) and only
#' the settings below change them. Resolution follows RFC 3986 section 5.2.4 and
#' acts on \emph{literal} \code{.}/\code{..} segments only — a percent-encoded
#' \code{\%2e} is a normal path byte, never a dot segment, so it is never
#' treated as traversal.
#'   \itemize{
#'     \item{"none": (Default) No normalization; dot and slash structure is
#'     preserved exactly as written.}
#'     \item{"collapse_slashes": Collapse duplicate slashes in the path.}
#'     \item{"dot_segments": Resolve . and .. segments per RFC 3986.}
#'     \item{"both": Apply both collapse_slashes and dot_segments.}
#'   }
#'   `path_normalization` is governed by `url_standard` (ADR 0020 D4a): both
#'   standards resolve dot segments ("dot_segments"), so under the default
#'   `"whatwg"` the dot segments of the parsed `path` are always resolved, the
#'   WHATWG path state's way (`%2e` included), whatever this argument says.
#'   There an explicit `"both"` collapses repeated slashes in `clean_url`
#'   only, after the parse removed the dot segments; `"none"` and
#'   `"collapse_slashes"` are an error, since they ask for the dot segments
#'   the parse removed. Under `"rfc3986"` only `"dot_segments"` is accepted.
#'   A reference without a scheme or authority keeps its dot segments
#'   until resolution.
#'   `profile = "rfc-syntax"` takes any value; its own is `"none"`.
#' @param scheme_relative_handling How to handle a reference like
#'   `//example.com/p`. By default, or with explicit `"keep"`, leave the
#'   scheme absent. Under `"whatwg"` (including `url_standard = NULL`) this
#'   gives a parse error because there is no base. Use [resolve_url()] with
#'   a base instead. Under `"rfc3986"` the reference parses with scheme
#'   `NA` and can have status `"ok-scheme-relative"`. Its `clean_url` can
#'   still show the HTTP stand-in. Choose `"error"` to reject references
#'   under either standard, or `"http"` or `"https"` to supply a scheme
#'   before parsing. The `"browser"` profile supplies `"http"` by default.
#' @param host_encoding How to present the host in `clean_url`. Defaults to
#' "keep".
#'   \itemize{
#'     \item{"keep": Leave the host as parsed (may preserve original case).}
#'     \item{"idna": Convert Unicode host labels to Punycode (IDNA) for the
#'     cleaned URL.}
#'     \item{"unicode": Decode Punycode labels to Unicode for the cleaned URL.}
#'   }
#'   Under `url_standard = "whatwg"` every value renders the UTS-46-mapped
#'   host, because mapping is part of WHATWG host parsing rather than a
#'   feature of the `idna` dial (RUL-002). There `"keep"` returns the host as
#'   the WHATWG host parser records it, its ASCII form, so it equals `"idna"`
#'   (`BÜCHER.example` and `xn--bcher-kva.example` both give
#'   `xn--bcher-kva.example`; RUL-034), and `"unicode"` gives
#'   `bücher.example`. `get_host()` and `get_domain()` agree on the same row.
#'   `"rfc3986"` is unaffected.
#'
#'   `"unicode"` is a display form. Under `url_standard = "rfc3986"` it can
#'   present a host that the same standard rejects on re-parse:
#'   `http://xn--bcher-kva.de/` presents as `http://bücher.de/`, and RFC 3986
#'   writes a non-ASCII host only percent-encoded as UTF-8 (sections 2.5,
#'   3.2.2). Use `"idna"` or `"keep"` for a host that parses again. A
#'   `path_encoding = "decode"` path is a display form in the same way: under
#'   `"rfc3986"`, `http://h.de/%C3%A4` presents as `http://h.de/ä`.
#' @param path_encoding How to present the path. All three values work
#' with either standard. Under WHATWG, the default "keep" gives the
#' percent-encoded path in `path` and `get_path()` while `clean_url` can
#' keep readable text. For example, `/école` becomes `/%C3%A9cole` in
#' the record and stays `/école` in a cleaned HTTP URL. Opaque paths
#' such as the payload of `mailto:` keep their opaque path encoding.
#'   \itemize{
#'     \item{"keep": Preserve the standard's path spelling.
#'     Under `url_standard = "rfc3986"`,
#'     the profile's RFC 3986
#'     §6.2.2.2 normalization applies: a triplet encoding an unreserved byte is
#'     decoded, every other triplet stays encoded with uppercased hex, so
#'     `%7E` becomes `~` while `%2F` stays `%2F`. A reference without
#'     a scheme or authority keeps encoded dots in `.` and `..` segments
#'     until resolution. Under
#'     `url_standard = "whatwg"`, existing percent-triplet
#'     spelling is preserved byte-for-byte. Use "encode" to escape
#'     readable text in the cleaned HTTP path too.}
#'     \item{"encode": The browser/percent-encoded rendering. Percent-encodes
#'     every octet the selected standard does not allow in a path and decodes
#'     nothing, so a readable non-ASCII path is emitted in its percent-encoded
#'     UTF-8 form while `%2F`, `/a//` and every other existing triplet stay as
#'     written. Under `url_standard = "whatwg"` the escaped octets are the
#'     WHATWG path percent-encode set; otherwise they are those outside
#'     RFC 3986 `pchar` (sub-delimiters, `:` and `@` stay literal) and a `%`
#'     that does not begin a triplet, which becomes `%25`.
#'     }
#'     \item{"decode": The readable rendering. Percent-decodes a triplet
#'     for an RFC 3986 unreserved octet (`A-Z`, `a-z`, `0-9`, `-`, `.`, `_`,
#'     `~`; section 6.2.2.2) and a run of triplets that forms well-formed
#'     non-ASCII UTF-8, so a percent-encoded segment is shown as readable
#'     text: `/%7Ecaf%C3%A9` becomes `/~café`. Every other ASCII triplet
#'     stays as written, hex case included: reserved octets (`%2F`, `%3F`,
#'     `%23`, ...), `%25`, controls, space and the rest, since RFC 3986
#'     section 2.2 makes a reserved character and its triplet
#'     non-equivalent. So `/a%2Fb` stays `/a%2Fb` and `/a%2541` stays
#'     `/a%2541`. A triplet run that is not well-formed UTF-8 (`%E9`) stays
#'     as its uppercase triplet.}
#'   }
#' @param subdomain_levels_to_keep An integer or NULL. Determines how many
#'   levels of subdomains are kept in `clean_url` only,
#'   in addition to any 'www.' prefix handled by `www_handling`.
#'   \itemize{
#'     \item{`NULL`: (Default) No specific subdomain stripping is performed
#'     beyond `www_handling`.}
#'     \item{`0`: All subdomains are stripped. If `www_handling` preserved or
#'     added 'www.',
#'          it remains (e.g., 'www.sub.example.com' becomes 'www.example.com';
#'          'sub.example.com' becomes 'example.com').}
#'     \item{`N > 0`: Keeps up to N levels of subdomains, counted from
#'     right-to-left (closest to the registered domain),
#'          in addition to any 'www.' prefix. E.g., if N=1,
#'          'three.two.one.example.com' becomes 'one.example.com';
#'          'www.three.two.one.example.com' (post www_handling) becomes
#'          'www.one.example.com'.}
#'   }
#' @param query_handling A character string controlling whether (and how) the
#' query string is included in `clean_url`. Under general admission these
#' options apply to HTTP(S) only. Other schemes retain their queries.
#' With `scheme_acceptance = "web"` the options apply to all admitted schemes.
#' The raw `query` result field is unaffected.
#'   \itemize{
#'     \item{"drop": (Default) Omit the query.}
#'     \item{"filter": Keep contentful params, dropping known trackers via a
#'     built-in denylist (e.g. `utm_*`, `fbclid`, `gclid`). `params_drop`
#'     extends the denylist; `params_keep` rescues names (winning over both the
#'     denylist and empty-dropping).}
#'     \item{"allow": Keep only params whose names match `params_keep`; all
#'     others are dropped. Here `params_keep` is an inclusion criterion only,
#'     not an empty-rescue.}
#'     \item{"keep": Keep every param, re-encoded into canonical form (not the
#'     verbatim original — that stays on the `query` field).}
#'   }
#'   In every non-"drop" mode the surviving query is re-encoded canonically
#'   (uppercase percent-hex, spaces as `%20`) and appended after the path. The
#'   query is intentionally EXEMPT from `case_handling` (query values are
#'   case-sensitive — tokens, IDs, signatures), so under
#'   `case_handling = "lower"` or `"upper"` the `clean_url` is no longer
#'   uniformly cased: scheme/host/path fold but the query keeps its original
#'   case. Because `clean_url` is the key of the deprecated
#'   \code{\link{canonical_join}}, any
#'   non-"drop" mode also brings the query into that join key (so `?id=1` and
#'   `?id=2` stop collapsing, while `utm`-only differences still collapse under
#'   "filter").
#' @param params_keep Character vector of parameter-name globs (only `*` is
#'   special), or `NULL` (default). In "filter" mode this is the rescue list; in
#'   "allow" mode it is the allowlist. Ignored in "drop"/"keep".
#' @param params_drop Character vector of parameter-name globs to add to the
#'   built-in denylist in "filter" mode, or `NULL` (default). Ignored in
#'   "drop"/"allow"/"keep".
#' @param sort_params Logical (default `FALSE`). When `TRUE`, surviving params
#'   are stably sorted by decoded key. Active in "filter"/"allow"/"keep".
#' @param empty_param_handling One of "keep" (default) or "drop". "drop" removes
#'   empty-valued params (e.g. `?ref=`), except those rescued by `params_keep`
#'   in "filter" mode.
#' @param params_case_sensitive Logical (default `FALSE`). Controls whether the
#'   denylist and `params_keep`/`params_drop` matching is case-sensitive.
#' @param decode_plus Logical (default `FALSE`). When `TRUE`, `+` in query
#'   values is treated as a space (HTML-form decoding) before percent-decoding.
#'   `FALSE` keeps `+` literal (RFC 3986 generic behavior).
#' @param port_handling A character string controlling whether the port
#' appears in `clean_url`. Defaults to "exclude", today's only historical
#' behavior. This knob is standalone and standard-independent (editorial, like
#' `www_handling`) -- `url_standard` never governs whether it may be set.
#'   \itemize{
#'     \item{"exclude": (Default) The port never appears in `clean_url`.}
#'     \item{"strip_all": Explicit alias of "exclude".}
#'     \item{"keep": Include the syntactic port in `clean_url` when present,
#'     including a default port under `url_standard = "whatwg"`, for callers
#'     that need the input's port spelling. It shapes `clean_url` only: under
#'     `"whatwg"` the `port` column stays `NA` for a default port (WHATWG URL
#'     Standard, port state), as [get_port()] reports.}
#'     \item{"strip_default": Keep only non-default ports (using the same
#'     scheme-default table), independent of `url_standard`. Default-ness is
#'     judged on the scheme the input was **parsed** with, never on the scheme
#'     `protocol_handling` renders: `http://example.com:443/a` under
#'     `protocol_handling = "https"` keeps `:443`, and `http://example.com:80/a`
#'     drops `:80` (RFC 3986 §6.2.3; WHATWG URL Standard port state; RUL-016).
#'     This is the value `profile = "seo"` pins.}
#'   }
#' @param scheme_policy Whether to supply a scheme before parsing.
#'   \itemize{
#'     \item{"require": (Default) Leave the input as written. Without a
#'     base, WHATWG rejects `example.com/path`. RFC 3986 with general
#'     admission accepts it as a relative reference with that path and
#'     no scheme or host (section 4.2). With the default path settings,
#'     dot segments stay unresolved and encoded dot segments stay encoded.
#'     Use [resolve_url()] with a base.}
#'     \item{"infer": Prepend `http://` to host-shaped input such as
#'     `example.com/path` before parsing. This also applies to
#'     `example.com:8080` except under RFC 3986 with general admission,
#'     where `example.com` is already a valid scheme (section 3.1).}
#'   }
#'   `scheme_relative_handling` separately governs `//host`. The
#'   `"browser"` profile selects inference. Explicit arguments override it.
#' @param scheme_acceptance Which scheme *tokens* may enter parsing (a
#' scheme-acceptance axis, distinct from `scheme_policy`, which governs
#' scheme-*less* input, and from `url_standard`, which governs interpretation).
#'   \itemize{
#'     \item{"web": Admit only `http`, `https`, `ftp`, `ftps` and `file`.
#'     Other schemes give `parse_status = "error"`. The `seo` profile
#'     selects this policy. Under RFC 3986 it also refuses an `http`,
#'     `https`, `ftp` or `ftps` URL without a host (`http:example.com/a`,
#'     `http:///p`), and a `file` URL that has neither `//` nor an absolute
#'     path (`file:p`); `file:/etc/hosts` is accepted.}
#'     \item{"general": (Default) Admit any syntactically valid scheme token.
#'     `url_standard` decides how to parse the URL. WHATWG opaque hosts
#'     receive no www-stripping, domain/TLD derivation or IDNA conversion.
#'     Under RFC 3986, eligible registered names such as the host in
#'     `ftps://example.com/` can receive domain and TLD fields.
#'     WHATWG reads `tel:1234` as a telephone URL by default. Explicit
#'     `scheme_policy = "infer"` reads it as a host and port.
#'     Once recognized, a non-special scheme with no slash has no authority, so
#'     `host`, `user`, `port` and the `domain`/`tld` columns are
#'     all `NA` and the entire remainder is the `path` (`query`/`fragment` are
#'     still split off). This includes `mailto:` — the recipient's `@` never
#'     re-triggers authority parsing, and the accessors (`get_host()`,
#'     `get_user()`, `get_domain()`) give `NA` too. To decompose a `mailto:`
#'     recipient, use `get_mailto_recipients()`.}
#'   }
#'   Note that `file:` is admitted under *both* values, including the default.
#'   A `file:` URL denotes local-filesystem access, and one with a non-empty
#'   host (`file://server/share/x`) is a UNC path on Windows, so dereferencing
#'   it reaches a remote SMB share. rurl parses `file:` URLs; it never opens
#'   them. Restricting schemes before anything dereferences them is the
#'   caller's job — see `SECURITY.md`.
#' @param url_standard The standard the URL is parsed under: `"whatwg"`
#'   (default; the WHATWG URL Standard, the URL behavior of the web) or
#'   `"rfc3986"`. `NULL` is accepted and means `"whatwg"` (ADR 0020). The
#'   standard selects a coherent set of standard-conformant behaviors for the
#'   axes it governs — path percent/dot handling, the host IPv4/reg-name
#'   model, and `case_handling` — so callers do not have to hand-assemble the
#'   low-level knobs. Passing a governed low-level knob (`path_normalization`
#'   or `case_handling`) with the value the standard would pick is accepted.
#'   Under `"whatwg"` a value that can shape `clean_url` alone
#'   (`case_handling = "lower"` or `"upper"`, `path_normalization = "both"`)
#'   is applied to `clean_url` only, and the parsed components keep the WHATWG
#'   values; any other value, and any other value under `"rfc3986"`, is an
#'   error that names `profile = "rfc-syntax"`, which offers it. Always pass
#'   it by name. Under `"whatwg"` the selector additionally recognizes a
#'   literal backslash as a path separator for WHATWG-special schemes
#'   (`http`/`https`/`ftp`) and nulls default ports in parse output; use
#'   `port_handling = "strip_default"` for spec-style clean URL port rendering.
#'   See \code{\link{resolve_url}} for `url_standard`-governed
#'   reference resolution. The selector does **not** govern whether
#'   `port_handling` may be set (it is a standalone editorial knob), nor does it
#'   govern `path_encoding` (an orthogonal path-presentation knob that layers
#'   on any profile), IDNA rendering, or query handling.
#' @param engine Optional \pkg{pslr} engine controlling which Public Suffix List
#'   backs domain / TLD / subdomain extraction: `NULL` (default) resolves
#'   against \pkg{pslr}'s session-global default list — exactly the historical
#'   behavior — while a `pslr::psl_engine()` snapshot resolves against that
#'   specific list, per request, without mutating any global state (never call
#'   `pslr::psl_use()` for this). Use it to pin a particular list version or to
#'   load an alternate list via `pslr::psl_engine(source = "path", path = ...)`.
#'   **Process-local:** an engine holds a C++ external pointer that does **not**
#'   serialize across R sessions or parallel workers — build it in the process
#'   that uses it; never cache it to disk or send it to a worker (rebuild one
#'   per process instead). Only the domain-derived outputs (`domain`, `tld`,
#'   and the host in `clean_url`) depend on it.
#' @param profile Optional named profile bundling several knobs at once: `NULL`
#'   (default; behaves exactly as the individual arguments select, fully
#'   backward compatible), `"browser"`, `"whatwg"`, `"rfc-syntax"`, `"seo"`, or
#'   the `"seo"` alias `"canonical"`. A profile is **separate** from
#'   `url_standard` (it bundles acceptance, interpretation, leniency, and
#'   canonicalization together) and expands only into arguments you did not
#'   supply explicitly — an explicit argument always overrides the profile.
#'   `"browser"` is a browser-*like* fix-up posture (http-prepending, and
#'   input starting with a single `/` read as a local `file:` path; not
#'   Chrome-faithful); `"whatwg"` is the absolute-URL no-base posture that
#'   rejects scheme-less input just like the default parser.
#'   `"rfc-syntax"` is RFC 3986 generic syntax as parsing, not normalization
#'   (case and dot-segments are preserved; an explicit `url_standard` other
#'   than its own `"rfc3986"` drops these case and path exceptions);
#'   `"seo"`/`"canonical"` is rurl's
#'   origin-cleaning intent — a **lossy policy projection of a WHATWG-parsed
#'   URL** (ADR 0017), which claims no resource equivalence:
#'   `url_standard = "whatwg"` underneath (which also resolves `.`/`..` folder
#'   segments), https, a Unicode host regardless of the input spelling,
#'   strip www / trailing slash / index page, drop the whole query, and drop
#'   a **default** port only (`port_handling = "strip_default"`: a
#'   non-default port names a different origin and survives). Inspect
#'   the resolved bundle with
#'   \code{\link{url_profile}}. Also accepted by the deprecated
#'   \code{\link{canonical_join}} (forwarded through its \code{...}).
#' @param credential_handling How `clean_url` treats a URL whose parsed
#'   authority carried a userinfo delimiter (`user@`, `user:password@`, a bare
#'   `@`, or a repeated `@`). Defaults to "strip". A policy dial on the clean
#'   surface (ADR 0017, mutation-table row 12; RUL-001), not a standards axis:
#'   it composes with every `url_standard`, and never
#'   touches the `user` / `password` columns, `parse_status`, the diagnostics,
#'   \code{\link{serialize_url}} or \code{\link{get_url_key}}.
#'   \itemize{
#'     \item{"strip": (Default) The userinfo is dropped and the rest of the
#'     URL is emitted, exactly as before this argument existed.}
#'     \item{"reject": `clean_url` is `NA` for such a row. RFC 3986 section
#'     3.2.1 deprecates the `user:password` form and lets an application
#'     reject it; sections 7.5 and 7.6 describe the credential leak and the
#'     `https://example.com@evil.example/` semantic attack a silently
#'     collapsed clean URL would hide. Use this when a cleaned URL that
#'     \emph{looks} like the credential-free original would be misleading.}
#'   }
#'   There is no "keep": \code{\link{serialize_url}} already preserves
#'   credentials under both standards, and \code{\link{format_url}} redacts
#'   them for display.
#' @return A named list with the following components:
#'   \itemize{
#'     \item `original_url`: The original URL string provided.
#'     \item `scheme`: The scheme (e.g., "http", "https").
#'     \item `host`: The parsed host (e.g., "www.example.com") before
#'     cleaning. NA if the host is empty.
#'     \item `port`: The port number, an R integer. RFC 3986 §3.2.3 allows
#'     any digit run, but a port above 2147483647 does not fit: under
#'     `url_standard = "rfc3986"` it makes the URL a parse error whatever
#'     its scheme, a representation limit that [get_url_diagnostics()]
#'     names `port-out-of-integer-range` (RUL-036).
#'     \item `path`: The path component. By default WHATWG percent-encodes
#'     list paths with the path percent-encode set (`/a<b` becomes
#'     `/a%3Cb`). Use `path_encoding = "decode"` for a readable rendering.
#'     \item `query`: The query string (e.g., "name=value"); never
#'     percent-decoded. Under `url_standard = "whatwg"` it carries the
#'     standard's percent-encoded spelling (the query percent-encode set is
#'     applied, so a literal space reports as "%20"); under
#'     `url_standard = "rfc3986"` it is the raw source spelling,
#'     preserved byte-for-byte exactly as written in the URL (a bare key such
#'     as "flag" stays "flag", not "flag="). An absent or empty query gives
#'     `NA`. Use [get_query()] to distinguish them.
#'     \item `fragment`: The fragment identifier (e.g., "section"); never
#'     percent-decoded, with the same two-branch contract as `query` (the
#'     fragment percent-encode set is applied under `url_standard = "whatwg"`,
#'     so a double-quote inside the fragment reports as "%22"). An absent or
#'     empty fragment gives `NA`. Use [get_fragment()] to distinguish them.
#'     \item `user`: The user name for authentication; never percent-decoded.
#'     Under `url_standard = "whatwg"` it carries the standard's percent-encoded
#'     spelling (the userinfo percent-encode set is applied, so
#'     `"http://a^b@host/"` reports `"a%5Eb"`, and an existing triplet keeps
#'     its hex case, so `"http://a%7fb@host/"` reports `"a%7fb"`); under
#'     `url_standard = "rfc3986"` it is the raw source spelling, exactly as
#'     written in the URL. Empty is reported as NA.
#'     \item `password`: The password for authentication, with the same
#'     encoding contract as `user` (so a ":" inside a WHATWG password is
#'     reported as "%3A"). Empty is reported as NA.
#'     \item `domain`: The registered domain name (e.g., "example.com"). NA if
#'     host is an IP, empty, or derivation fails.
#'     \item `tld`: The top-level domain (e.g., "com"). NA if host is an IP,
#'     empty, or derivation fails.
#'     \item `domain_ascii`, `domain_unicode`: The registered domain in both
#'     canonical spellings, independent of `host_encoding`. For an
#'     internationalized domain, `domain_ascii` is the Punycode/A-label form
#'     (e.g., "xn--mnchen-3ya.de") and `domain_unicode` the decoded Unicode form
#'     (e.g., "münchen.de"); for an ASCII-only domain the two are equal.
#'     Unlike `domain` (which follows `host_encoding`, a rendering choice),
#'     these are stable identity keys — a Unicode host and its A-label share
#'     one `domain_ascii` — so consumers can build an encoding-independent key
#'     from a single parse. NA under the same conditions as `domain`.
#'     \item `tld_ascii`, `tld_unicode`: The public suffix (TLD) in both
#'     canonical spellings, the `tld` analog of `domain_ascii`/
#'     `domain_unicode`. NA under the same conditions as `tld`.
#'     \item `is_ip_host`: Logical, TRUE if the host is an IP address.
#'     \item `clean_url`: A normalized canonical key reconstructed from
#'     scheme, host, and path, after processing and with case handling
#'     applied. HTTP(S) queries are dropped by default. Other schemes
#'     retain their queries under general admission. See `query_handling`.
#'     The port is included only when
#'     `port_handling != "exclude"` (the default is "exclude", so by default
#'     the port is excluded, as before); fragment and userinfo are always
#'     excluded (use the dedicated components above to retrieve them). With
#'     `path_encoding = "decode"` the path shows its unreserved and UTF-8
#'     triplets decoded (reserved ones such as `%2F` stay encoded), so
#'     `clean_url` is human-readable rather than guaranteed URL-safe. NA on
#'     a parse error, for ambiguous scheme-less userinfo, or under
#'     `credential_handling = "reject"` when the authority carried a
#'     userinfo delimiter. A hostless URL can have a clean spelling,
#'     for example `mailto:a@b.com`.
#'     \item `parse_status`: Character string indicating parsing outcome
#'       ("ok", "ok-ftp", "ok-scheme-relative", "error", "warning-no-tld",
#'       "warning-invalid-tld", "warning-public-suffix", "warning-userinfo").
#'       Under `"infer"`, "warning-userinfo" marks bare userinfo (e.g.
#'       "user@example.com"): host/domain/tld/user still resolve, but
#'       \code{clean_url} is NA (rurl will not fabricate a canonical URL from an
#'       ambiguous, email-shaped, scheme-less string).
#'   }
#'   Returns `NULL` for missing or unparseable input or a disallowed scheme.
#'   Empty input fails under WHATWG but is a valid empty reference under
#'   RFC 3986 with general admission and the default scheme policy.
#' @seealso \code{\link{safe_parse_urls}}
#' @importFrom utils tail
#' @keywords internal
#' @export
#' @examples
#' safe_parse_url(
#'   "http://www.Example.com/Path?q=1#Frag",
#'   protocol_handling = "keep",
#'   case_handling = "lower"
#' )
#' safe_parse_url(
#'   "Example.com/Another",
#'   protocol_handling = "none",
#'   www_handling = "keep",
#'   case_handling = "upper",
#'   trailing_slash_handling = "keep"
#' )
#' p <- safe_parse_url("http://www1.example.com/", www_handling = "strip")
#' p$host      # "www1.example.com"
#' p$clean_url # "http://example.com/"
#' safe_parse_url(
#'   "http://www.example.com/path/",
#'   trailing_slash_handling = "strip"
#' )
#' safe_parse_url("192.168.1.1/test")
#' safe_parse_url("ftp://user:pass@ftp.example.co.uk:21/file.txt")
#' safe_parse_url(
#'   "http://deep.sub.domain.example.com",
#'   subdomain_levels_to_keep = 0
#' )
#' safe_parse_url(
#'   "http://deep.sub.domain.example.com",
#'   subdomain_levels_to_keep = 1
#' )
#' safe_parse_url(
#'   "http://www.deep.sub.domain.example.com",
#'   www_handling = "keep",
#'   subdomain_levels_to_keep = 0
#' )
#' safe_parse_url(
#'   "http://www.deep.sub.domain.example.com",
#'   www_handling = "keep",
#'   subdomain_levels_to_keep = 1
#' )
#' # Query handling: keep contentful params, drop known trackers.
#' safe_parse_url(
#'   "http://example.com/watch?v=abc&utm_source=nl",
#'   query_handling = "filter"
#' )$clean_url
#' # -> "http://example.com/watch?v=abc"
#' # params_keep is a RESCUE in "filter" (wins over the denylist) ...
#' safe_parse_url(
#'   "http://example.com/?utm_source=nl&id=1",
#'   query_handling = "filter", params_keep = "utm_source"
#' )$clean_url
#' # -> "http://example.com/?utm_source=nl&id=1"
#' # ... but an ALLOWLIST in "allow" (only listed names survive).
#' safe_parse_url(
#'   "http://example.com/?a=1&id=2",
#'   query_handling = "allow", params_keep = "id"
#' )$clean_url
#' # -> "http://example.com/?id=2"
#' # "allow" empty-handling asymmetry: params_keep does NOT rescue empties, so
#' # an allowed empty param still drops under empty_param_handling = "drop".
#' safe_parse_url(
#'   "http://example.com/?id=&keep=1",
#'   query_handling = "allow", params_keep = c("id", "keep"),
#'   empty_param_handling = "drop"
#' )$clean_url
#' # -> "http://example.com/?keep=1"
safe_parse_url <- function(url,
                           protocol_handling = c(
                             "keep", "none", "strip", "http", "https"
                           ),
                           www_handling = c(
                             "none", "strip", "keep", "if_no_subdomain"
                           ),
                           tld_source = c("all", "private", "icann"),
                           case_handling = c(
                             "lower_host", "keep", "lower", "upper"
                           ),
                           trailing_slash_handling = c("none", "keep", "strip"),
                           index_page_handling = c("keep", "strip"),
                           path_normalization = c(
                             "none", "collapse_slashes", "dot_segments", "both"
                           ),
                           scheme_relative_handling = c(
                             "keep", "http", "https", "error"
                           ),
                           subdomain_levels_to_keep = NULL,
                           host_encoding = c("keep", "idna", "unicode"),
                           path_encoding = c("keep", "encode", "decode"),
                           query_handling = c(
                             "drop", "filter", "allow", "keep"
                           ),
                           params_keep = NULL,
                           params_drop = NULL,
                           sort_params = FALSE,
                           empty_param_handling = c("keep", "drop"),
                           params_case_sensitive = FALSE,
                           decode_plus = FALSE,
                           port_handling = c(
                             "exclude", "keep", "strip_default", "strip_all"
                           ),
                           scheme_policy = c("require", "infer"),
                           scheme_acceptance = c("general", "web"),
                           url_standard = "whatwg",
                           engine = NULL,
                           profile = NULL,
                           credential_handling = c("strip", "reject"),
                           path_normalisation = NULL) {
  # `path_normalisation` is the British-spelling alias (SEOR-oytkybis). The
  # assignment clears missing(path_normalization), so the alias counts as
  # explicitly supplied below, exactly like the US spelling.
  if (!is.null(path_normalisation)) {
    path_normalization <- .resolve_path_normalisation_alias(
      !missing(path_normalization), path_normalisation
    )
  }
  # Enforce scalar input to keep behavior explicit and predictable
  if (length(url) != 1) {
    stop(
      "safe_parse_url() expects a single URL. Use safe_parse_urls() for",
      " vectors.",
      call. = FALSE
    )
  }

  # url_standard (RURL-eqzkkohm): validate, then conflict-check the governed
  # low-level knobs the caller EXPLICITLY supplied (missing() must be evaluated
  # here, in the public frame). match.arg() resolves partial matches before the
  # comparison so an abbreviated-but-compatible value is accepted.
  url_standard_supplied <- !missing(url_standard)
  url_standard <- .validate_url_standard(url_standard)
  profile <- .validate_profile(profile)
  # `path_encoding` is orthogonal (ADR 0011): not passed here, never conflicts.
  # .resolve_profile() checks conflicts if the caller changes the bundle's
  # standard. Only the original standard permits the profile's exceptions.
  if (is.null(profile)) {
    # ADR 0020 D4a: under "whatwg" a governed value that can be confined
    # to clean_url comes back here and is applied below.
    confined <- .check_url_standard_conflicts(
      url_standard, .governed_supplied(
      path_normalization = if (missing(path_normalization)) {
        NULL
      } else {
        match.arg(path_normalization)
      },
      case_handling =
        if (missing(case_handling)) NULL else match.arg(case_handling)
    ))
  }

  # Validate and normalize options once (match.arg + subdomain check)
  po_args <- list(
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = tld_source,
    case_handling = case_handling,
    trailing_slash_handling = trailing_slash_handling,
    index_page_handling = index_page_handling,
    path_normalization = path_normalization,
    scheme_relative_handling = scheme_relative_handling,
    subdomain_levels_to_keep = subdomain_levels_to_keep,
    host_encoding = host_encoding,
    path_encoding = path_encoding,
    query_handling = query_handling,
    params_keep = params_keep,
    params_drop = params_drop,
    sort_params = sort_params,
    empty_param_handling = empty_param_handling,
    params_case_sensitive = params_case_sensitive,
    decode_plus = decode_plus,
    port_handling = port_handling,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard,
    engine = engine,
    credential_handling = credential_handling
  )
  if (!is.null(profile)) {
    po_args <- .merge_profile_args(po_args, .resolve_profile(profile, list(
      # The profile's own standard holds unless the caller passed one; an
      # explicit NULL is read as "whatwg" here too (ADR 0020 D4).
      url_standard = if (url_standard_supplied) url_standard,
      scheme_acceptance =
        if (missing(scheme_acceptance)) NULL else match.arg(scheme_acceptance),
      scheme_policy =
        if (missing(scheme_policy)) NULL else match.arg(scheme_policy),
      scheme_relative_handling = if (missing(scheme_relative_handling)) {
        NULL
      } else {
        match.arg(scheme_relative_handling)
      },
      path_normalization = if (missing(path_normalization)) {
        NULL
      } else {
        match.arg(path_normalization)
      },
      case_handling =
        if (missing(case_handling)) NULL else match.arg(case_handling),
      protocol_handling =
        if (missing(protocol_handling)) NULL else match.arg(protocol_handling),
      www_handling =
        if (missing(www_handling)) NULL else match.arg(www_handling),
      trailing_slash_handling = if (missing(trailing_slash_handling)) {
        NULL
      } else {
        match.arg(trailing_slash_handling)
      },
      index_page_handling = if (missing(index_page_handling)) {
        NULL
      } else {
        match.arg(index_page_handling)
      },
      host_encoding =
        if (missing(host_encoding)) NULL else match.arg(host_encoding),
      query_handling =
        if (missing(query_handling)) NULL else match.arg(query_handling),
      port_handling =
        if (missing(port_handling)) NULL else match.arg(port_handling),
      credential_handling = if (missing(credential_handling)) {
        NULL
      } else {
        match.arg(credential_handling)
      }
    )))
  }
  if (is.null(profile)) {
    po_args <- .apply_clean_only(po_args, confined)
  }
  opts <- do.call(.parse_options, po_args)

  ._safe_parse_url_scalar(url, opts)
}

# Vectorized wrapper for safe_parse_url
# Returns a data.frame for easy downstream use
#' Parse multiple URLs and return a data.frame of components
#'
#' Vectorized wrapper around \code{\link{safe_parse_url}} that returns a
#' data.frame with one row per input URL.
#'
#' @param url A character vector of URLs to be parsed.
#' @inheritParams safe_parse_url
#' @return A data.frame with one row per URL and the same fields returned by
#'   \code{\link{safe_parse_url}}. Invalid inputs return NA fields with
#'   \code{parse_status = "error"}. Names on \code{url} are not carried into the
#'   result: the frame always has ordinary sequential row names, matching the
#'   accessors (\code{\link{get_host}} and friends), which return unnamed
#'   vectors. On successfully parsed rows, `is.na(query)` and
#'   `is.na(fragment)` each mean the component is absent or empty.
#'   [get_query()] and [get_fragment()] return `NA` for an absent component
#'   and `""` for an empty one.
#' @export
#' @examples
#' safe_parse_urls(c("example.com", "https://www.example.com/path"))
safe_parse_urls <- function(url,
                            protocol_handling = c(
                              "keep", "none", "strip", "http", "https"
                            ),
                            www_handling = c(
                              "none", "strip", "keep", "if_no_subdomain"
                            ),
                            tld_source = c("all", "private", "icann"),
                            case_handling = c(
                              "lower_host", "keep", "lower", "upper"
                            ),
                            trailing_slash_handling = c(
                              "none", "keep", "strip"
                            ),
                            index_page_handling = c("keep", "strip"),
                            path_normalization = c(
                              "none", "collapse_slashes", "dot_segments", "both"
                            ),
                            scheme_relative_handling = c(
                              "keep", "http", "https", "error"
                            ),
                            subdomain_levels_to_keep = NULL,
                            host_encoding = c("keep", "idna", "unicode"),
                            path_encoding = c("keep", "encode", "decode"),
                            query_handling = c(
                              "drop", "filter", "allow", "keep"
                            ),
                            params_keep = NULL,
                            params_drop = NULL,
                            sort_params = FALSE,
                            empty_param_handling = c("keep", "drop"),
                            params_case_sensitive = FALSE,
                            decode_plus = FALSE,
                            port_handling = c(
                              "exclude", "keep", "strip_default", "strip_all"
                            ),
                            scheme_policy = c("require", "infer"),
                            scheme_acceptance = c("general", "web"),
                            url_standard = "whatwg",
                            engine = NULL,
                            profile = NULL,
                            credential_handling = c("strip", "reject"),
                            path_normalisation = NULL) {
  # `path_normalisation` is the British-spelling alias (SEOR-oytkybis). The
  # assignment clears missing(path_normalization), so the alias counts as
  # explicitly supplied below, exactly like the US spelling.
  if (!is.null(path_normalisation)) {
    path_normalization <- .resolve_path_normalisation_alias(
      !missing(path_normalization), path_normalisation
    )
  }
  # url_standard (RURL-eqzkkohm): validate + conflict-check the governed knobs
  # the caller explicitly supplied (see safe_parse_url() for the rationale).
  url_standard_supplied <- !missing(url_standard)
  url_standard <- .validate_url_standard(url_standard)
  profile <- .validate_profile(profile)
  # `path_encoding` is orthogonal (ADR 0011): not passed here, never conflicts.
  # .resolve_profile() handles conflicts on the profile path.
  if (is.null(profile)) {
    # ADR 0020 D4a: under "whatwg" a governed value that can be confined
    # to clean_url comes back here and is applied below.
    confined <- .check_url_standard_conflicts(
      url_standard, .governed_supplied(
      path_normalization = if (missing(path_normalization)) {
        NULL
      } else {
        match.arg(path_normalization)
      },
      case_handling =
        if (missing(case_handling)) NULL else match.arg(case_handling)
    ))
  }

  # Validate and normalize options once (match.arg + subdomain check)
  po_args <- list(
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = tld_source,
    case_handling = case_handling,
    trailing_slash_handling = trailing_slash_handling,
    index_page_handling = index_page_handling,
    path_normalization = path_normalization,
    scheme_relative_handling = scheme_relative_handling,
    subdomain_levels_to_keep = subdomain_levels_to_keep,
    host_encoding = host_encoding,
    path_encoding = path_encoding,
    query_handling = query_handling,
    params_keep = params_keep,
    params_drop = params_drop,
    sort_params = sort_params,
    empty_param_handling = empty_param_handling,
    params_case_sensitive = params_case_sensitive,
    decode_plus = decode_plus,
    port_handling = port_handling,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard,
    engine = engine,
    credential_handling = credential_handling
  )
  if (!is.null(profile)) {
    po_args <- .merge_profile_args(po_args, .resolve_profile(profile, list(
      # The profile's own standard holds unless the caller passed one; an
      # explicit NULL is read as "whatwg" here too (ADR 0020 D4).
      url_standard = if (url_standard_supplied) url_standard,
      scheme_acceptance =
        if (missing(scheme_acceptance)) NULL else match.arg(scheme_acceptance),
      scheme_policy =
        if (missing(scheme_policy)) NULL else match.arg(scheme_policy),
      scheme_relative_handling = if (missing(scheme_relative_handling)) {
        NULL
      } else {
        match.arg(scheme_relative_handling)
      },
      path_normalization = if (missing(path_normalization)) {
        NULL
      } else {
        match.arg(path_normalization)
      },
      case_handling =
        if (missing(case_handling)) NULL else match.arg(case_handling),
      protocol_handling =
        if (missing(protocol_handling)) NULL else match.arg(protocol_handling),
      www_handling =
        if (missing(www_handling)) NULL else match.arg(www_handling),
      trailing_slash_handling = if (missing(trailing_slash_handling)) {
        NULL
      } else {
        match.arg(trailing_slash_handling)
      },
      index_page_handling = if (missing(index_page_handling)) {
        NULL
      } else {
        match.arg(index_page_handling)
      },
      host_encoding =
        if (missing(host_encoding)) NULL else match.arg(host_encoding),
      query_handling =
        if (missing(query_handling)) NULL else match.arg(query_handling),
      port_handling =
        if (missing(port_handling)) NULL else match.arg(port_handling),
      credential_handling = if (missing(credential_handling)) {
        NULL
      } else {
        match.arg(credential_handling)
      }
    )))
  }
  if (is.null(profile)) {
    po_args <- .apply_clean_only(po_args, confined)
  }
  opts <- do.call(.parse_options, po_args)

  # Coerce factors to their labels up front so factor input parses as the
  # character strings it represents rather than falling through to the
  # non-character branch below and yielding an all-error row (canonical_join()
  # applies the same as.character() coercion to its key columns).
  if (is.factor(url)) {
    url <- as.character(url)
  }

  # Input names are not data (RURL-vhdsqaln). `data.frame()` promotes the names
  # of its first named component to row.names, so a named `url` reached the
  # result frame as its row names -- where they read as though they were a
  # column and silently survive into joins and downstream frames. The accessors
  # already strip names via unname() (R/accessors.R:99,107); stripping once
  # here, ahead of BOTH the character fast path and the list path, makes the
  # agree with them instead of the surface disagreeing with itself. Guarded so
  # the overwhelmingly common unnamed input keeps its zero-copy fast path.
  # Values, order, length and NA-ness are untouched; only the names attribute
  # goes, so an unnamed input is byte-identical to before.
  if (!is.null(names(url))) {
    url <- unname(url)
  }

  if (length(url) == 0) {
    return(.spu_empty_result())
  }

  # Coerce to a character vector to parse and, separately, the original_url
  # column. A non-character element (or a non-scalar list element) is not
  # parseable -- it becomes NA for the engine (an "error" row), exactly as the
  # scalar pipeline returned NULL for it -- but its original_url is still the
  # coerced input string. This preserves the historical column semantics without
  # a per-URL loop.
  if (is.character(url)) {
    # Fast path: a plain character vector needs no per-element coercion --
    # every element is already a length-1 character (NA included), so both the
    # original_url column and the parse input equal the input verbatim. This is
    # the overwhelmingly common shape and keeps the warm/duplicate path O(1) per
    # element instead of two vapply() closures over the whole vector.
    original_url_vec <- url
    parse_input <- url
  } else {
    urls_list <- as.list(url)
    original_url_vec <- vapply(urls_list, .spu_coerce_original, character(1))
    parse_input <- vapply(
      urls_list,
      function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
      character(1)
    )
  }

  # De-duplicate + memoize at the unique-URL level: unique parse inputs are
  # parsed once (with cross-call reuse via the full_parse cache), then expanded
  # back to every row. Duplicates cost only the match() inside
  # ._parse_urls_cached(). original_url is restored per row afterwards so it
  # reflects the input element even for duplicates / NA / non-character rows.
  field_names <- vapply(.spu_result_fields, function(f) f$name, character(1))
  # ._parse_urls_cached() prepares its own copy of the input (the one input
  # boundary, .prepare_url_input()); nothing here reads `parse_input` beside it.
  cols <- ._parse_urls_cached(parse_input, opts)
  cols <- cols[field_names]
  cols$original_url <- original_url_vec
  cols$stringsAsFactors <- FALSE
  do.call(data.frame, cols)
}

# Does the input carry an explicit `//` authority after its scheme colon? This
# is the "and no `//`" half of the WHATWG opaque-path test, so it mirrors the
# two input normalizations the parser performs before it chooses between an
# authority and an opaque path: tab/LF/CR are removed everywhere (whatwg only,
# a no-op otherwise) and leading C0-control-or-space is trimmed.
#
# The trim and the test run in bytes (R/strings-base.R, ADR 0019). Both
# patterns are ASCII and anchored at the start, so on valid UTF-8 they answer
# as before. On a row that is not valid UTF-8 they also answer as before:
# stringi's regex trim rewrote each bad octet to U+FFFD, which no ASCII class
# matches, just as no ASCII class matches the octet itself; byte mode keeps
# the octet and answers without the character-mode grepl() warning that a
# kept octet would raise. A latin1 element is spelled in UTF-8 first, as
# stringi read it.
.has_explicit_authority <- function(url, url_standard) {
  if (length(url) == 0L) {
    return(logical(0))
  }
  u <- ifelse(is.na(url), "", .latin1_input_to_utf8(as.character(url)))
  u <- .strip_whatwg_control_chars_vec(u, url_standard)$url
  u <- .bytes_replace(u, "^[\\x00-\\x20]+", "")
  .bytes_detect(u, "^[A-Za-z][A-Za-z0-9+.-]*://")
}

# Empty (zero-row) result data.frame with the canonical column set/types.
.spu_empty_result <- function() {
  cols <- lapply(.spu_result_fields, function(f) f$template[0])
  names(cols) <- vapply(.spu_result_fields, function(f) f$name, character(1))
  cols$stringsAsFactors <- FALSE
  do.call(data.frame, cols)
}

# Declare (not convert) the parsed host as UTF-8. The web-route parser hands
# back the host as raw bytes marked "unknown" (native), so under a non-UTF-8
# LC_CTYPE (e.g. LC_ALL=C, which win-builder uses) downstream consumers --
# `pslr` and `punycoder::host_normalize()` -- re-decode those bytes in the
# session locale and disagree with a UTF-8 session: `pslr` returns NA (domain /
# tld / *_ascii / *_unicode all NA) and `host_normalize()` flips the WHATWG
# UTS-46 fatal gate. Marking the bytes UTF-8 makes the whole pipeline
# locale-invariant. It must be `Encoding<-` and NOT `enc2utf8()`: `enc2utf8()`
# *transcodes* from the session locale, which is the locale-sensitive step this
# is fixing. Bytes are untouched; NA elements keep their NA-ness.
.mark_host_utf8 <- function(x) {
  if (length(x) == 0L) {
    return(x)
  }
  ok <- !is.na(x)
  if (any(ok)) {
    Encoding(x[ok]) <- "UTF-8"
  }
  x
}

# Output-side counterpart of .mark_host_utf8(): declare (not convert) every
# CHARACTER component of an assembled result as UTF-8, so what rurl RETURNS
# carries the same encoding contract as what it parses. Without it, components
# handed back from `pslr` / `punycoder` (domain / tld / *_ascii / *_unicode) and
# the host-derived strings arrive marked "unknown" (native bytes), so in a
# non-UTF-8 session they print wrong and `identical()` / joins on `domain` stay
# locale-dependent. Applied UNIFORMLY to every character component rather than
# only the ones that can carry non-ASCII: R ignores an encoding mark on a pure
# ASCII string (`Encoding()` stays "unknown"), so marking the ASCII-by-
# construction components (parse_status, *_ascii, scheme) is a literal no-op,
# and uniformity avoids the bug this fixes -- a component marked in one accessor
# and native in another. Non-character components (port, is_ip_host) are left
# alone. Values, NA-ness, length, order, names and types are untouched.
.mark_result_utf8 <- function(res) {
  for (nm in names(res)) {
    if (is.character(res[[nm]])) {
      res[[nm]] <- .mark_host_utf8(res[[nm]])
    }
  }
  res
}

# Coerce one input element to the scalar `original_url` value: NA for missing
# or non-scalar inputs, the string itself for a length-1 character, else
# as.character().
#
# The `length(u) == 1L` guard on the character branch is load-bearing
# (RURL-ksozrswe): without it a list element that is a character vector of
# length > 1 was returned verbatim, so the caller's
# `vapply(..., character(1))` aborted the WHOLE call with base R's untyped
# "values must be length 1" message. A list element of the wrong length is bad
# DATA, not a contract violation, so it must recover row-locally as an error row
# (P1.1 §3.4). NA_character_ is what this function already returns for every
# other non-scalar shape -- NULL, length 0, and a non-character vector of length
# > 1 -- so the guard makes the character case follow the rule the rest of the
# function already states, rather than inventing a deparsed/collapsed string.
.spu_coerce_original <- function(u) {
  is_missing_url <- is.null(u) ||
    length(u) == 0 ||
    (is.atomic(u) && length(u) == 1 && is.na(u))
  if (is_missing_url) {
    return(NA_character_)
  }
  if (is.character(u) && length(u) == 1L) {
    return(u)
  }
  if (is.atomic(u) && length(u) == 1) {
    return(as.character(u))
  }
  NA_character_
}

# Validate and normalize the parsing options shared by safe_parse_url() and
# safe_parse_urls(). Runs every match.arg() once and validates
# subdomain_levels_to_keep, returning a list keyed by option name. The formal
# defaults below are the single source of the allowed choices, so match.arg()
# resolves them here rather than in each public function.
# Allowed choices for the parsing options. Hoisted to constants so the
# .parse_options() signature does not need multi-line default vectors;
# match.arg() resolves each formal's default to the matching constant.
.opt_protocol_handling <- c("keep", "none", "strip", "http", "https")
.opt_www_handling <- c("none", "strip", "keep", "if_no_subdomain")
.opt_tld_source <- c("all", "private", "icann")
.opt_case_handling <- c("lower_host", "keep", "lower", "upper")
.opt_trailing_slash_handling <- c("none", "keep", "strip")
.opt_index_page_handling <- c("keep", "strip")
.opt_path_normalization <- c("none", "collapse_slashes", "dot_segments", "both")
.opt_scheme_relative_handling <- c("keep", "http", "https", "error")
# Inference is an explicit input repair. With no repair the selected
# standard decides whether the input can be a reference (ADR 0010).
.opt_scheme_policy <- c("require", "infer")
# Scheme admission (ADR 0012, 4.0 amendment) is independent of presentation
# and interpretation. Only explicit "web" or the SEO profile limits schemes.
.opt_scheme_acceptance <- c("general", "web")
# --- fixup_posture (RURL-jynceqrj, ADR 0012 Layer 6a) -----------------------
# The input-repair axis: "none" (default) never touches the string; "browser"
# runs the bounded, deterministic single-pass string fixer BEFORE the WHATWG
# parser (outer C0/space trim, `;`->`:` for recognized special schemes, `://`
# insertion for those but `file`, and `file://` before a leading single `/`).
# The browser profile sets this internal option. The step-4 fallback
# HTTP prepend uses the same seam as explicit inference (ADR 0012 D4).
.opt_fixup_posture <- c("none", "browser")
.opt_host_encoding <- c("keep", "idna", "unicode")
.opt_path_encoding <- c("keep", "encode", "decode")
.opt_query_handling <- c("drop", "filter", "allow", "keep")
.opt_empty_param_handling <- c("keep", "drop")
# Standalone, standard-independent editorial knob (PRD v2 D1, RURL-qdlvldts):
# "exclude" (default) is today's only behavior -- port never appears in
# clean_url. "keep" includes the port, subject to url_standard's own
# syntactic default ports. "strip_default" keeps only non-default ports,
# independent of url_standard, and is the spec-style port renderer for clean
# URLs. "strip_all" is an explicit alias of "exclude". Lives alongside
# www_handling/trailing_slash_handling in the cleanup-knob tier -- NOT part of
# .URL_STANDARD_PROFILES.
.opt_port_handling <- c("exclude", "keep", "strip_default", "strip_all")
# credential_handling (RUL-001, ADR 0017 row 12): a policy dial on the clean
# surface, not a standards axis, so it composes with every `url_standard`.
# "strip" (default) is today's behavior byte-for-byte -- the
# userinfo is dropped and the rest of the URL is emitted. "reject" sets
# `clean_url` to NA whenever the parsed authority carried any userinfo
# delimiter (RFC 3986 sec 3.2.1: "user:password" is deprecated and an
# application may reject it; sec 7.5 / sec 7.6 for the leak and the semantic
# attack it invites). Nothing else moves. There is deliberately no "keep":
# serialize_url() already preserves credentials under both standards.
.opt_credential_handling <- c("strip", "reject")

# --- url_standard selector (RURL-eqzkkohm) -----------------------------------
#
# `url_standard` is the top-level coherent-profile selector: one of the two
# governed standards, "whatwg" by default; NULL is accepted and reads as
# "whatwg" (ADR 0020 D4). It is threaded through every public parse/accessor
# function and stored on `opts` for Stage A/B.
.url_standard_choices <- c("rfc3986", "whatwg")

# Final conflict matrix (PRD §5, D3; amended by ADR 0011 / RURL-sjnqhwtl). For
# each GOVERNED knob it records the value the selected profile "would choose".
# `path_identity` is the profile's path IDENTITY-normalization mode (a
# profile-internal sentinel with NO public enum equivalent) -- it is NOT a
# public argument, so it is never conflict-checked. The public presentation
# knob `path_encoding` (keep/encode/decode) is now ORTHOGONAL and un-governed:
# it layers on any profile like `host_encoding` (ADR 0011). `path_normalization`
# resolves dot segments under both profiles, so its value is "dot_segments"
# (v1 profiles do not collapse slashes, so "both" conflicts).
# `case_handling` (PRD v2 §5 D5, RURL-mevmyhxz): both profiles require
# "lower_host" -- it already matches RFC 3986 sec 6.2.2.1 and WHATWG
# scheme/host casing, and lowercases scheme+host only. "lower" also
# lowercases the path (R/parse-phases.R .apply_case_policy_vec), which
# neither spec sanctions, so it conflicts like "keep"/"upper" rather than
# being treated as a superset of "lower_host". No new casing logic -- this
# is a conflict-matrix entry only.
# Host IPv4 behavior is governed too, but it is not exposed as a public knob, so
# it contributes no conflict-checkable argument here.
.URL_STANDARD_PROFILES <- list(
  rfc3986 = list(
    path_identity = ".rfc3986_unreserved",
    path_normalization = "dot_segments",
    case_handling = "lower_host"
  ),
  whatwg = list(
    path_identity = ".whatwg_preserve",
    path_normalization = "dot_segments",
    case_handling = "lower_host"
  )
)

# --- public named profiles (ADR 0012 Layer 6 / D6, RURL-djmgzjmr) -------------
#
# A `profile` is the public sugar that bundles the parser knobs the earlier
# layers built (acceptance + interpretation + leniency + canonicalization) under
# one inspectable name. It is SEPARATE from `url_standard` (merging them is a
# category error): a profile RESOLVES to a bundle of knob->value pairs, expands
# only into slots the caller did not explicitly supply (explicit args override
# the profile -- iron rule), and is inspectable via `url_profile()`.
#
# `.URL_PROFILES` mirrors `.URL_STANDARD_PROFILES` in shape/placement: each
# entry is the resolved knob->value set for that profile. Only knobs the profile
# actually governs appear; everything else flows from the caller's arguments (or
# their defaults). The four bundles keep the "<= 4 profiles" claim true; `seo`
# is primary with `canonical` an ALIAS (one bundle, not a fifth).
#
# `fixup_posture` and `path_identity` are NOT public wrapper formals (ADR 0012
# standing rule 2 / ADR 0011); a profile is the ONLY seam that may set them.
.URL_PROFILES <- list(
  # honest home for the historical http-prepending: browser-*like*, not
  # Chrome-faithful. NO https_upgrade knob (navigation-layer, out of scope).
  browser = list(
    url_standard = "whatwg",
    scheme_acceptance = "general",
    scheme_policy = "infer",
    scheme_relative_handling = "http",
    fixup_posture = "browser",
    credential_handling = "strip"
  ),
  # Absolute URL without a base, matching the default parse.
  whatwg = list(
    url_standard = "whatwg",
    scheme_acceptance = "general",
    scheme_policy = "require",
    scheme_relative_handling = "error",
    credential_handling = "strip"
  ),
  # Unicode-tolerant RFC-shaped generic syntax: PARSING, not normalization. The
  # path_normalization/case_handling/path_identity entries are AUTHORIZED
  # normalization exceptions (ADR 0012 lines 518-519), not conflicts with
  # ADR 0007 -- they bypass the direct-user conflict matrix on the profile path
  # only and win over the url_standard profile expansion in .parse_options().
  # They hold under rfc3986 only: .resolve_profile() drops them when the
  # caller overrides `url_standard` (RURL-wvqchweq).
  `rfc-syntax` = list(
    url_standard = "rfc3986",
    scheme_acceptance = "general",
    scheme_policy = "require",
    scheme_relative_handling = "keep",
    path_normalization = "none",
    case_handling = "keep",
    path_identity = "none",
    credential_handling = "strip"
  ),
  # SEO explicitly keeps the five-scheme web policy (ADR 0012 D6).
  #
  # `url_standard` and `host_encoding` implement the clean-URL definition
  # (RURL-hcntbqku, ADR 0017 D1): a clean URL is a lossy policy projection of
  # a WHATWG-parsed URL, not a separate weaker construction and not "visual
  # tweaks" -- the editorial knobs below can change the addressed resource,
  # and RUL-017 keeps them here on purpose (an SEO bundle is a site policy).
  # `url_standard = "whatwg"` puts a real
  # standard parse underneath -- which is also what RESOLVES dot segments, via
  # the .URL_STANDARD_PROFILES expansion in .parse_options() (path_identity +
  # path_normalization = "dot_segments"). `host_encoding = "unicode"` makes the
  # host canonical in the Unicode direction: under `whatwg` the default "keep"
  # is the ASCII host the host parser records (RUL-034), and under `rfc3986`
  # it echoes whichever spelling the input used (`xn--` from one row, Unicode
  # from the next). Both live in the BUNDLE: `host_encoding =
  # "unicode"` is the bundle's editorial choice, and the global default is
  # already `url_standard = "whatwg"` (ADR 0020).
  seo = list(
    url_standard = "whatwg",
    scheme_acceptance = "web",
    protocol_handling = "https",
    www_handling = "strip",
    trailing_slash_handling = "strip",
    index_page_handling = "strip",
    host_encoding = "unicode",
    # ADR 0017 D3: the WHOLE query goes. `filter` reads as a category and
    # behaves as a name list (`utm=x` survives, `utm_source=x` does not), and
    # leaving it here made `profile = "seo"` LESS clean on parameters than
    # passing no profile at all -- the surface's own default is "drop".
    query_handling = "drop",
    # RUL-016 (ADR 0017 D2 row 9, amended): drop the DEFAULT port, keep a
    # non-default one. RFC 3986 sec 6.2.3 and the WHATWG port state make the
    # default port equivalent to no port; nothing sanctions dropping a
    # non-default port, which names a different origin (RFC 6454 sec 4).
    # Inheriting the surface default "exclude" folded `http://host:8080/a`
    # into `https://host/a`. Pinned here, not changed globally: the surface
    # default stays "exclude", byte-identical.
    port_handling = "strip_default",
    # ADR 0017 row 12 / RUL-001: every bundle keeps the surface default. The
    # dial is caller-pickable (iron rule) and never a bundle's opinion.
    credential_handling = "strip"
  )
)

# Profile aliases: `canonical` resolves identically to `seo` (one bundle, keeps
# the count at 4). This naming is a maintainer decision (RURL-djmgzjmr).
.URL_PROFILE_ALIASES <- list(canonical = "seo")

# Public choice set for the `profile` argument (bundle names + aliases).
.url_profile_choices <- c(names(.URL_PROFILES), names(.URL_PROFILE_ALIASES))

# Choice sets for the knobs a profile bundle may carry, keyed by knob name. Used
# by url_profile() to validate/resolve caller-supplied overrides (the parse
# wrappers validate via .parse_options()). `path_identity` and `fixup_posture`
# are profile-internal / profile-only and are not caller-supplyable here.
.profile_knob_choices <- list(
  url_standard = .url_standard_choices,
  scheme_acceptance = .opt_scheme_acceptance,
  scheme_policy = .opt_scheme_policy,
  scheme_relative_handling = .opt_scheme_relative_handling,
  path_normalization = .opt_path_normalization,
  case_handling = .opt_case_handling,
  protocol_handling = .opt_protocol_handling,
  www_handling = .opt_www_handling,
  trailing_slash_handling = .opt_trailing_slash_handling,
  index_page_handling = .opt_index_page_handling,
  host_encoding = .opt_host_encoding,
  query_handling = .opt_query_handling,
  port_handling = .opt_port_handling,
  credential_handling = .opt_credential_handling
)

# Validate `profile`: NULL (default) or one of the allowed profile/alias names.
# Returns the value unchanged (NULL passes through) or errors.
.validate_profile <- function(profile) {
  if (is.null(profile)) {
    return(NULL)
  }
  valid <- is.character(profile) &&
    length(profile) == 1L &&
    !is.na(profile) &&
    profile %in% .url_profile_choices
  if (!valid) {
    stop(
      "profile must be NULL or one of: ",
      toString(.url_profile_choices),
      ".",
      call. = FALSE
    )
  }
  profile
}

# Without a base, keeping the scheme absent fails in WHATWG's no scheme
# state. RFC 3986 section 4.2 admits the reference. Explicit repairs supply
# a scheme before parsing under either standard (ADR 0010).
.resolve_scheme_relative <- function(handling, standard) {
  if (handling == "keep" && standard == "whatwg") "error" else handling
}

# Resolve a profile to its final knob->value bundle. `supplied` is a named list
# of knobs the caller EXPLICITLY supplied (already resolved to canonical
# spellings); for each such knob that the bundle also sets, the caller's value
# OVERRIDES the profile (iron rule) and the resolution is marked `customized`.
# Alias names (canonical) are resolved first. Single source of truth shared by
# the parse wrappers and the url_profile() inspector so they cannot diverge.
.resolve_profile <- function(profile, supplied = list()) {
  name <- profile
  if (!is.null(.URL_PROFILE_ALIASES[[name]])) {
    name <- .URL_PROFILE_ALIASES[[name]]
  }
  bundle <- .URL_PROFILES[[name]]
  supplied <- supplied[!vapply(supplied, is.null, logical(1))]
  # A name on a character scalar does not select a different standard.
  if (!is.null(supplied$url_standard)) {
    supplied$url_standard <- unname(supplied$url_standard)
  }
  # The bundle's governed knobs are exceptions authorized for the bundle's
  # OWN standard (ADR 0012 D6). Under a caller's different `url_standard`
  # they would rewrite that standard's record (`rfc-syntax` + "whatwg" kept
  # `/a/../b`, RURL-wvqchweq), so drop the ones the caller did not supply.
  # An explicit knob still overrides the bundle (ADR 0017), but must pass
  # the new standard's direct-call check (ADR 0020 D4a, RUL-033).
  confined <- NULL
  if (!is.null(bundle$url_standard) && !is.null(supplied$url_standard) &&
        !identical(supplied$url_standard, bundle$url_standard)) {
    knobs <- intersect(names(supplied), names(.url_standard_governed_choices))
    confined <- .check_url_standard_conflicts(
      supplied$url_standard, supplied[knobs]
    )
    governed <- setdiff(
      names(.URL_STANDARD_PROFILES[[bundle$url_standard]]),
      names(supplied)
    )
    bundle <- bundle[setdiff(names(bundle), governed)]
    # The standards profiles' error/keep defaults follow the new selector.
    # The browser profile's HTTP repair is independent of that choice.
    if (name %in% c("whatwg", "rfc-syntax")) {
      bundle$scheme_relative_handling <- "keep"
    }
  }
  overrides <- supplied[intersect(names(supplied), names(bundle))]
  for (knob in names(overrides)) {
    bundle[[knob]] <- overrides[[knob]]
  }
  if (!is.null(bundle$scheme_relative_handling)) {
    bundle$scheme_relative_handling <- .resolve_scheme_relative(
      bundle$scheme_relative_handling, bundle$url_standard
    )
  }
  list(
    profile = name,
    opts = bundle,
    confined = confined,
    # The knobs the caller EXPLICITLY supplied, whether or not the bundle also
    # carries them, already match.arg()-resolved by the calling wrapper.
    # `overrides` above can only see bundle knobs; .merge_profile_args() needs
    # the wider set to keep the iron rule true for a knob the url_standard
    # expansion in .parse_options() would otherwise clobber.
    supplied = supplied,
    customized = length(overrides) > 0L
  )
}

# Merge a resolved profile bundle into a parse-argument list (the arg list a
# public wrapper passes to .parse_options() or .extract_from_urls()). Bundle
# knobs that are formals of the target overwrite their entry; `fixup_posture`
# (browser) is threaded even though it is not a public wrapper formal; and the
# authorized path exceptions (path_normalization / path_identity) are handed
# over as `profile_authorized` so they SURVIVE the url_standard profile
# expansion inside .parse_options() (localized to the profile path).
.merge_profile_args <- function(args, res) {
  for (knob in intersect(names(res$opts), names(args))) {
    args[[knob]] <- res$opts[[knob]]
  }
  if (!is.null(res$opts$fixup_posture)) {
    args$fixup_posture <- res$opts$fixup_posture
  }
  # A different standard has already checked the caller's knobs. Even an
  # empty list means no path exception can bypass that standard's expansion.
  if (!is.null(res$confined)) {
    return(.apply_clean_only(args, res$confined))
  }
  # On the bundle's own WHATWG standard, a caller's case fold still
  # belongs only to clean_url (ADR 0020 D4a). Keep path overrides below.
  fold <- res$supplied$case_handling
  if (identical(res$opts$url_standard, "whatwg") && !is.null(fold) &&
      fold %in% .WHATWG_CLEAN_ONLY_VALUES$case_handling) {
    args <- .apply_clean_only(args, list(case_handling = fold))
  }
  auth <- res$opts[intersect(
    names(res$opts), c("path_normalization", "path_identity")
  )]
  # Iron rule under a bundle that carries `url_standard` (RURL-hcntbqku): when
  # the bundle selects a standard, .parse_options() expands
  # .URL_STANDARD_PROFILES over `path_normalization`, which would silently
  # overwrite a value the CALLER supplied explicitly. `res$supplied` names the
  # caller's explicit knobs, so route that one through `profile_authorized`,
  # which is applied AFTER the expansion. Without this, an explicit
  # `path_normalization` is ignored on any profile that sets `url_standard`.
  if (!is.null(res$opts$url_standard) &&
        !is.null(res$supplied$path_normalization)) {
    auth$path_normalization <- res$supplied$path_normalization
  }
  if (length(auth) > 0L) {
    args$profile_authorized <- auth
  }
  args
}

# Public choice sets for the CONFLICT-CHECKABLE governed knobs, used to resolve
# partial matches (e.g. path_normalization = "dot" -> "dot_segments") before the
# conflict check so a legitimate abbreviated value is not mistaken for a
# conflicting one. `path_identity` is absent: it is profile-internal, not a
# public argument, so it is never supplied and never resolved here.
.url_standard_governed_choices <- list(
  path_normalization = .opt_path_normalization,
  case_handling = .opt_case_handling
)

# Validate `url_standard` and return the standard it names. `NULL` stays
# accepted and means "whatwg" (ADR 0020 D4): the frozen pre-selector profile
# is retired, so this is the one place a `NULL` selector is read, and nothing
# downstream of a public entry point ever sees one. Any other value must be
# one of the allowed profile names, or it errors.
.validate_url_standard <- function(url_standard) {
  if (is.null(url_standard)) {
    return("whatwg")
  }
  valid <- is.character(url_standard) &&
    length(url_standard) == 1L &&
    !is.na(url_standard) &&
    url_standard %in% .url_standard_choices
  if (!valid) {
    stop(
      "url_standard must be \"whatwg\", \"rfc3986\", or NULL ",
      "(read as \"whatwg\").",
      call. = FALSE
    )
  }
  .url_standard_choices[[match(url_standard, .url_standard_choices)]]
}

# Validate the optional per-request pslr engine (RURL-mhibnqbd). NULL means the
# session-global default (unchanged behavior); otherwise it must be a
# `psl_engine` object from `pslr::psl_engine()`. Returned unchanged so callers
# store it verbatim. NOTE (process-local hazard): a psl_engine holds a C++
# external pointer that does NOT serialize across R sessions or parallel
# workers; it must be built in the process that uses it, never cached to disk
# or sent to a worker.
.validate_engine <- function(engine) {
  if (is.null(engine)) {
    return(NULL)
  }
  if (!inherits(engine, "psl_engine")) {
    stop(
      "engine must be NULL or a `psl_engine` object from ",
      "`pslr::psl_engine()`.",
      call. = FALSE
    )
  }
  engine
}

# Resolve the British-spelling alias `path_normalisation` (SEOR-oytkybis).
# Every public function that takes `path_normalization` also takes
# `path_normalisation = NULL` as its LAST formal, so no positional call shifts,
# and calls this only when the alias is non-NULL, assigning the result to its
# own `path_normalization`. `path_normalization_supplied` is the caller's
# !missing(path_normalization) (or, across a `...` seam, whether the US name is
# among the dots): the US formal defaults to a non-NULL choice vector, so only
# the caller can tell whether it was passed. Supplying both spellings errors.
.resolve_path_normalisation_alias <- function(path_normalization_supplied,
                                              path_normalisation) {
  if (isTRUE(path_normalization_supplied)) {
    stop(
      "Supply `path_normalization` or its alias `path_normalisation`, ",
      "not both.",
      call. = FALSE
    )
  }
  path_normalisation
}

# Collect the governed knobs a caller EXPLICITLY supplied: each argument is
# either the resolved value or NULL (not supplied). Drops the NULLs, leaving a
# named list keyed by knob name.
.governed_supplied <- function(...) {
  args <- list(...)
  args[!vapply(args, is.null, logical(1))]
}

# Resolve each supplied governed value against its public choice set so partial
# matches compare as their canonical spelling. A value outside the set (or an
# internal profile sentinel) is left untouched so it still registers as a
# conflict.
.resolve_governed_values <- function(supplied) {
  for (knob in names(supplied)) {
    choices <- .url_standard_governed_choices[[knob]]
    if (!is.null(choices)) {
      supplied[[knob]] <- tryCatch(
        match.arg(supplied[[knob]], choices),
        error = function(e) supplied[[knob]]
      )
    }
  }
  supplied
}

# Governed knob values that the `whatwg` arm confines to `clean_url`
# (ADR 0020 D4a, RURL-mbhuhwzk). Under "whatwg" the parse record, the
# components and every serialization keep the WHATWG values (`lower_host`,
# dot segments resolved by the path state); an explicit value listed here
# shapes only `clean_url`, which is cleaning policy (ADR 0017):
#   * case_handling "lower" / "upper": a case fold applied to the projection
#     of the parsed URL (the path's case is the record's otherwise).
#   * path_normalization "both": slash collapsing applied to the projection,
#     after the WHATWG path state has already removed the dot segments.
# Every other non-governed value cannot be confined and keeps the conflict
# error: `case_handling = "keep"` asks for the input's scheme and host case,
# which the parsed URL no longer holds, and `path_normalization = "none"` or
# `"collapse_slashes"` asks for the dot segments the parse removed.
.WHATWG_CLEAN_ONLY_VALUES <- list(
  case_handling = c("lower", "upper"),
  path_normalization = "both"
)

# The conflict error for a governed knob the selected standard cannot honor.
# Every value is on offer under `profile = "rfc-syntax"`, which keeps the
# conflict matrix off and lets an explicit knob override the bundle, so that
# is the escape the message names (ADR 0020 D4a); dropping `url_standard` is
# no escape any more, because the default is "whatwg". The message also says
# what else that profile changes, since following it can drop rows.
# `component` names the column an accessor without a `profile` argument
# returns (get_host(), get_path()), so the message can point at
# `safe_parse_urls(profile = "rfc-syntax")$<component>` instead.
.url_standard_conflict_error <- function(url_standard, knob, value,
                                         component = NULL) {
  why <- if (identical(url_standard, "whatwg") &&
               value %in% .WHATWG_CLEAN_ONLY_VALUES[[knob]]) {
    sprintf(
      paste0(
        "`%s = \"%s\"` shapes only clean_url under \"whatwg\", and this ",
        "function returns a parsed component, not clean_url"
      ),
      knob, value
    )
  } else if (identical(url_standard, "whatwg")) {
    sprintf(
      paste0(
        "`%s = \"%s\"` would change the parsed components, not only ",
        "clean_url"
      ),
      knob, value
    )
  } else {
    sprintf("the profile sets `%s`", knob)
  }
  escape <- if (is.null(component)) {
    "parse with profile = \"rfc-syntax\""
  } else {
    sprintf(
      "use safe_parse_urls(x, profile = \"rfc-syntax\", %s = \"%s\")$%s",
      knob, value, component
    )
  }
  stop(
    sprintf(
      paste0(
        "url_standard = \"%s\" governs `%s`: %s. Remove the explicit `%s` ",
        "argument, or %s (RFC 3986 syntax with no normalization), which ",
        "offers it. That profile also parses under url_standard = ",
        "\"rfc3986\" with scheme_policy = \"require\" and scheme_acceptance ",
        "= \"general\" and accepts relative references. See url_profile()."
      ),
      url_standard, knob, why, knob, escape
    ),
    call. = FALSE
  )
}

# Conflict check (PRD §5, D3; ADR 0020 D4a): every governed knob the caller
# EXPLICITLY supplied must equal the value the selected profile would choose,
# except that under "whatwg" a value in .WHATWG_CLEAN_ONLY_VALUES is accepted
# and confined to `clean_url` when `clean_only` is TRUE (the wrapper returns
# clean_url; get_host() and get_path() pass FALSE, since they return a
# component). Any other value errors. `supplied` is a named list of resolved
# governed values (from .governed_supplied()). Returns the named list of the
# accepted clean_url-only values (empty when there are none), for the wrapper
# to hand .parse_options() as `clean_only`. `component` is passed through to
# the error (see .url_standard_conflict_error()).
.check_url_standard_conflicts <- function(url_standard, supplied,
                                          clean_only = TRUE,
                                          component = NULL) {
  confined <- list()
  profile <- .URL_STANDARD_PROFILES[[url_standard]]
  for (knob in names(supplied)) {
    required <- profile[[knob]]
    value <- supplied[[knob]]
    if (is.null(required) || identical(value, required)) {
      next
    }
    confinable <- identical(url_standard, "whatwg") &&
      value %in% .WHATWG_CLEAN_ONLY_VALUES[[knob]]
    if (isTRUE(clean_only) && confinable) {
      confined[[knob]] <- value
      next
    }
    .url_standard_conflict_error(url_standard, knob, value, component)
  }
  confined
}

# Apply the clean_url-only values .check_url_standard_conflicts() accepted to
# a parse-argument list: the record keeps the governed value and the caller's
# value travels as `clean_only` (ADR 0020 D4a). A no-op for an empty list.
.apply_clean_only <- function(args, confined) {
  if (length(confined) == 0L) {
    return(args)
  }
  for (knob in names(confined)) {
    args[[knob]] <- .URL_STANDARD_PROFILES$whatwg[[knob]]
  }
  args$clean_only <- confined
  args
}

# Check forwarded options before resolve_url() can return an empty result
# or canonical_join() can warn. Return the standard for resolution as well.
.check_url_standard_conflicts_dots <- function(dots, profile = NULL) {
  if (!is.null(profile) && !"url_standard" %in% names(dots)) {
    return(.resolve_profile(profile)$opts$url_standard)
  }
  # The British alias reaches the governed check under its US name.
  if (!is.null(dots$path_normalisation)) {
    dots$path_normalization <- .resolve_path_normalisation_alias(
      "path_normalization" %in% names(dots), dots$path_normalisation
    )
  }
  url_standard <- .validate_url_standard(dots$url_standard)
  governed <- names(.URL_STANDARD_PROFILES[[url_standard]])
  supplied <- .resolve_governed_values(dots[intersect(names(dots), governed)])
  if (!is.null(profile)) {
    supplied$url_standard <- url_standard
    return(.resolve_profile(profile, supplied)$opts$url_standard)
  }
  .check_url_standard_conflicts(url_standard, supplied)
  url_standard
}

# Validate a params_keep / params_drop argument: NULL or a character vector of
# glob patterns. Returns it unchanged (NULL passes through) or errors.
.validate_param_patterns <- function(x, arg_name) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x)) {
    stop(arg_name, " must be NULL or a character vector.", call. = FALSE)
  }
  x
}

# Validate a scalar logical flag (sort_params / params_case_sensitive /
# decode_plus). Returns it unchanged or errors.
.validate_flag <- function(x, arg_name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop(arg_name, " must be a single logical (TRUE or FALSE).", call. = FALSE)
  }
  x
}

.parse_options <- function(protocol_handling = .opt_protocol_handling,
                           www_handling = .opt_www_handling,
                           tld_source = .opt_tld_source,
                           case_handling = .opt_case_handling,
                           trailing_slash_handling =
                             .opt_trailing_slash_handling,
                           index_page_handling = .opt_index_page_handling,
                           path_normalization = .opt_path_normalization,
                           scheme_relative_handling =
                             .opt_scheme_relative_handling,
                           subdomain_levels_to_keep = NULL,
                           host_encoding = .opt_host_encoding,
                           path_encoding = .opt_path_encoding,
                           query_handling = .opt_query_handling,
                           params_keep = NULL,
                           params_drop = NULL,
                           sort_params = FALSE,
                           empty_param_handling = .opt_empty_param_handling,
                           params_case_sensitive = FALSE,
                           decode_plus = FALSE,
                           port_handling = .opt_port_handling,
                           scheme_policy = .opt_scheme_policy,
                           scheme_acceptance = .opt_scheme_acceptance,
                           fixup_posture = .opt_fixup_posture,
                           url_standard = "whatwg",
                           engine = NULL,
                           profile_authorized = NULL,
                           credential_handling = .opt_credential_handling,
                           clean_only = NULL) {
  # match.arg first (matches the original error precedence), then validate
  # subdomain_levels_to_keep and the query options.
  opts <- list(
    protocol_handling = match.arg(protocol_handling),
    www_handling = match.arg(www_handling),
    tld_source = match.arg(tld_source),
    case_handling = match.arg(case_handling),
    trailing_slash_handling = match.arg(trailing_slash_handling),
    index_page_handling = match.arg(index_page_handling),
    path_normalization = match.arg(path_normalization),
    scheme_relative_handling = match.arg(scheme_relative_handling),
    host_encoding = match.arg(host_encoding),
    path_encoding = match.arg(path_encoding),
    # Internal path IDENTITY mode (ADR 0011). "none" unless a url_standard
    # profile sets it below; never a public argument. Kept distinct from the
    # public presentation knob `path_encoding`.
    path_identity = "none",
    query_handling = match.arg(query_handling),
    empty_param_handling = match.arg(empty_param_handling),
    port_handling = match.arg(port_handling),
    scheme_policy = match.arg(scheme_policy),
    scheme_acceptance = match.arg(scheme_acceptance),
    fixup_posture = match.arg(fixup_posture),
    # Stage-B policy dial (RUL-001): excluded from the Stage-A cache key like
    # every other presentation option.
    credential_handling = match.arg(credential_handling),
    params_keep = .validate_param_patterns(params_keep, "params_keep"),
    params_drop = .validate_param_patterns(params_drop, "params_drop"),
    sort_params = .validate_flag(sort_params, "sort_params"),
    params_case_sensitive = .validate_flag(
      params_case_sensitive, "params_case_sensitive"
    ),
    decode_plus = .validate_flag(decode_plus, "decode_plus")
  )

  valid_subdomain_value <- is.numeric(subdomain_levels_to_keep) &&
    length(subdomain_levels_to_keep) == 1L &&
    !is.na(subdomain_levels_to_keep) &&
    subdomain_levels_to_keep >= 0 &&
    subdomain_levels_to_keep %% 1 == 0
  invalid_subdomain_levels <-
    !is.null(subdomain_levels_to_keep) && !valid_subdomain_value
  if (invalid_subdomain_levels) {
    stop(
      "subdomain_levels_to_keep must be NULL or a non-negative integer.",
      call. = FALSE
    )
  }
  # Single-bracket list() assignment keeps the element when the value is NULL
  # ($<- NULL would drop it).
  opts["subdomain_levels_to_keep"] <- list(subdomain_levels_to_keep)
  # url_standard (RURL-eqzkkohm): validated + stored on opts for Stage A/B.
  # Re-validated defensively; the public wrappers already validate (and run
  # the missing()-based conflict check they alone can see). A NULL reads as
  # "whatwg" (ADR 0020 D4), so opts$url_standard always names a standard.
  opts$url_standard <- .validate_url_standard(url_standard)
  opts$scheme_relative_handling <- .resolve_scheme_relative(
    opts$scheme_relative_handling, opts$url_standard
  )
  # engine (RURL-mhibnqbd): the optional per-request pslr snapshot threaded into
  # the domain/PSL derivation. NULL (the default) means "use pslr's session-
  # global default engine" and keeps every call path byte-identical. Validated
  # + stored with single-bracket assignment so a NULL element is retained. Its
  # identity also enters the Stage-A cache key (.parse_cache_keys) so two calls
  # under different engines never share a memoized domain/TLD.
  opts["engine"] <- list(.validate_engine(engine))
  # Apply the selected profile's governed values (PRD S5, D3). The conflict
  # checkers above (run by the public wrappers, before this function is
  # called) already guarantee any EXPLICIT governed knob equals what the
  # profile requires, so this cannot silently override a caller's conflicting
  # choice -- it only fills in the profile value when the caller left the
  # knob at its default. The profile sets the internal path IDENTITY mode
  # (`path_identity`) -- ".rfc3986_unreserved" (RURL-gjltzwmp) or
  # ".whatwg_preserve" (RURL-bbmuehsx) -- which .normalize_path_vec() applies
  # BEFORE the orthogonal public `path_encoding` presentation step. Presentation
  # is un-governed (ADR 0011 / RURL-sjnqhwtl), so the profile never touches
  # `opts$path_encoding`.
  profile <- .URL_STANDARD_PROFILES[[opts$url_standard]]
  opts$path_identity <- profile$path_identity
  opts$path_normalization <- profile$path_normalization
  # Profile-authorized normalization exceptions (ADR 0012 D6, lines 518-519):
  # a named profile (e.g. `rfc-syntax`) may authorize keeping the path verbatim
  # even under a url_standard that would normally govern it. These win over the
  # expansion above, under the bundle's own standard only (.resolve_profile()
  # drops them under a different one). Only the profile path passes this
  # argument, so the direct-user conflict matrix (ADR 0007) is untouched for
  # scheme-selector calls -- the localization is that `profile_authorized` is
  # NULL unless a named profile set it.
  if (!is.null(profile_authorized)) {
    for (knob in names(profile_authorized)) {
      opts[[knob]] <- profile_authorized[[knob]]
    }
  }
  # clean_url-only values of the governed knobs (ADR 0020 D4a): accepted by
  # .check_url_standard_conflicts() under "whatwg" and applied in Stage B to
  # clean_url alone, after the record took the governed value. NULL (the
  # default) means clean_url is built from the record's own values. Single-
  # bracket assignment keeps a NULL element.
  opts["clean_only"] <- list(clean_only)
  opts
}

# Build Stage A memoization cache keys for a vector of URLs from validated
# options. Stage A is the option-INDEPENDENT parse core (RURL-dkwrebdt), so the
# key covers ONLY the options that actually change that core: the two scheme
# policies that decide what the web parser is handed (protocol_handling,
# scheme_relative_handling), and the PSL section (tld_source). Every
# other option (case, trailing slash, index page, path normalization, path/host
# encoding, www, subdomain levels, and all query options) is a pure Stage-B
# presentation transform and is deliberately EXCLUDED, so profiles differing
# only in presentation share one cache entry. In particular the query engine
# (query_handling / params_keep / params_drop / sort_params /
# empty_param_handling / params_case_sensitive / decode_plus) reads only the
# cached raw query and shapes clean_url in Stage B, which is recomputed on every
# call -- so there is no memoized clean_url to go stale and the query options
# need not enter the key. (The PRD's self-delimiting cache-key serializer for
# the vector query options predates the parse/present split (RURL-dkwrebdt) that
# made clean_url a never-cached Stage-B output; it is obsolete here.) Single
# source of the field set, order, separator, and Unicode escaping so the key
# format cannot drift across call sites.
# Stable cache-key token for the per-request pslr engine (RURL-mhibnqbd). The
# Stage-A parse core caches the PSL decomposition (domain/TLD in both
# spellings), so an engine that resolves those against a DIFFERENT Public Suffix
# List MUST key a distinct cache entry -- otherwise a second call under another
# engine would reuse the first engine's memoized domain/TLD (a silent
# correctness bug). NULL (the session-global default) returns "" so the
# no-engine key stays byte-identical to the pre-engine format. A non-NULL
# engine is
# keyed by its snapshot identity (the sha256 of the PSL list content), which is
# stable across engine objects built from the same list -- so two engines over
# the same list share a cache entry (correct: identical PSL output) while
# different lists never collide. If a future pslr ever drops that field, fall
# back to the matcher's external-pointer address: per-object-unique and stable
# for the object's lifetime, so it can never produce a cross-engine stale hit
# (only less cross-object sharing).
.engine_cache_token <- function(engine) {
  if (is.null(engine)) {
    return("")
  }
  id <- tryCatch(engine[["snapshot"]][["identity"]], error = function(e) NULL)
  if (is.character(id) && length(id) == 1L && !is.na(id) && nzchar(id)) {
    return(id)
  }
  paste0(
    "engine-ptr:",
    paste(utils::capture.output(print(engine[["matcher"]])), collapse = "")
  )
}

.parse_cache_keys <- function(urls, opts) {
  # url_standard is Stage-A-affecting (RURL-luwvkwhd, PRD §5.1): it changes IP
  # detection / host rejection / final host in Stage A, so it MUST enter the key
  # or a second call under a different standard would return a stale cached host
  # (AC #9). Option (a) from the PRD: one extra cache entry per URL per standard
  # actually used. opts$url_standard always names a standard (NULL reads as
  # "whatwg" before it reaches opts, ADR 0020 D4).
  # Inference changes the parser input, so it must enter the cache key.
  # scheme_acceptance is Stage-A-affecting (ADR 0012 D3): under "web" a
  # scheme-bearing input outside the curated allowlist is folded into the
  # reject set in Phase 1, whereas "general" admits it. So it changes which
  # rows survive Stage A and MUST enter the key, or a second call under a
  # different acceptance would reuse a stale cached row.
  # fixup_posture is Stage-A-affecting (RURL-jynceqrj, ADR 0012 Layer 6a):
  # under "browser" the bounded string fixer rewrites the input (outer trim,
  # `;`->`:`, `://` insertion, the leading-`/` file guess) BEFORE the parser
  # sees it, so a fixed parse
  # produces a different parser input than the unfixed one. It MUST enter the
  # key, or a
  # fixed parse would collide with an unfixed cached row (PRD Part 1).
  # engine is Stage-A-affecting (RURL-mhibnqbd): it resolves the memoized PSL
  # decomposition against a specific list, so it MUST enter the key or a second
  # call under a different engine would reuse a stale cached domain/TLD. NULL ->
  # "" keeps the no-engine key byte-identical (see .engine_cache_token()).
  cache_key <- paste(urls, opts$protocol_handling,
    opts$tld_source, opts$scheme_relative_handling,
    opts$url_standard, opts$scheme_policy, opts$scheme_acceptance,
    opts$fixup_posture, .engine_cache_token(opts$engine),
    sep = "\x1F"
  )
  # No enc2utf8()/escape here: enc2utf8() transcodes *from the session locale*,
  # so the same URL could yield a different key under LC_ALL=C than under a
  # UTF-8 session. The ASCII-safe, locale-invariant, injective rendering of a
  # cache key is derived once in the cache layer itself (.cache_key_ascii(),
  # zzz.R), which is the single seam every cache accessor goes through — so this
  # key is returned as-is and never used as an environment name directly.
  cache_key
}

# Internal scalar helper that handles caching and calls the shared cached
# vector path (n = 1). Receives the validated `opts` list (from
# .parse_options()) and reuses it directly. Returns NULL for a NULL-equivalent
# row (invalid / rejected / parse failure) or the row as a named list
# (byte-identical to the historical .assemble_parse_result() output).
._safe_parse_url_scalar <- function(url, opts) {
  # Early return for invalid input (never cached, matching the historical
  # scalar pipeline that returned NULL for these before touching the cache).
  if (is.na(url) || !is.character(url)) {
    return(NULL)
  }
  # The funnel prepares its own copy; this early return reads `url` too, so it
  # reads the prepared one (RURL-cwzickqy). A bytes-marked element prepares to
  # NA, the null row it always was.
  url <- .prepare_url_input(url)$url
  if (is.na(url)) {
    return(NULL)
  }

  # Scalar parse is the n = 1 case of the shared cached vector path, so the
  # per-URL cache behavior comes from the same code as safe_parse_urls().
  cols <- ._parse_urls_cached(url, opts)
  if (attr(cols, "null_row")[1L]) {
    return(NULL)
  }
  field_names <- vapply(.spu_result_fields, function(f) f$name, character(1))
  lapply(cols[field_names], function(column) column[[1L]])
}

# Shared cached vector parse path for safe_parse_url() (n = 1) and
# safe_parse_urls(). `parse_input` is a character vector (NA marks elements the
# caller could not coerce to a parseable string). Returns the list of 14 columns
# named by .spu_result_fields (canonical order) plus a `null_row` logical
# attribute -- the rows the scalar pipeline would have returned NULL for.
#
# Parse/present split (RURL-dkwrebdt): the full_parse cache stores STAGE A --
# the option-independent parse core (raw components, IP detection, parsed
# host, and the PSL decomposition in both spellings). STAGE B
# (._parse_stage_b_vec) then derives the 14 presented columns from the cached
# Stage A plus the presentation options and is NEVER cached. So two accessor
# profiles that differ only in presentation (case, path handling, host_encoding
# spelling, subdomain levels, ...) share one cache entry and re-run only the
# cheap Stage B: the expensive parse + PSL work is done once per URL regardless
# of how many option profiles ask for it.
#
# Cache mechanics mirror the previous full-result cache: keyed/stored at the
# UNIQUE-URL level (one batch lookup, misses computed once, all rows expanded
# via match()); each value is either an unnamed Stage A field list
# (.spu_stage_a_fields order) or NULL for a null row, so NULL-caching semantics
# hold and hit reconstruction is a builtin `[[` gather. NA and the empty
# reference never enter the cache. `._stage_a_rows_cached()` owns that half, and
# the serializer record (`.fsss_record_vec()`) reads the same rows through it.
._parse_urls_cached <- function(parse_input, opts) {
  rows <- ._stage_a_rows_cached(parse_input, opts)
  uniq <- rows$uniq
  null_uniq <- rows$columns$null_row

  # Stage B: derive the 14 presented columns from the unique Stage A rows plus
  # the presentation options. Runs on every call (never cached); web_ok is the
  # complement of the null rows.
  cols_uniq <- ._parse_stage_b_vec(rows$columns, uniq, !null_uniq, opts)
  # The layered verdicts ride out of Stage B on an attribute (never a column --
  # ADR 0006). They are deliberately NOT reset for null rows below: a null row's
  # verdicts are already the correct ones (L1 `fail`, or L2 `rejected-scheme`
  # for a row the web admission gate demoted), and that pair is exactly what
  # `get_parse_verdicts()` exists to tell apart.
  verdicts_uniq <- attr(cols_uniq, "verdicts")

  # Null rows collapse to the all-default "error" row (original_url is left as
  # the unique input and restored per row by the caller). This matches the tail
  # of the previous single-stage engine.
  if (any(null_uniq)) {
    for (f in .spu_result_fields) {
      if (f$name == "original_url") {
        next
      }
      cols_uniq[[f$name]][null_uniq] <- f$default
    }
  }

  # Expand the unique rows back to every input position.
  pos <- rows$pos
  field_names <- vapply(.spu_result_fields, function(f) f$name, character(1))
  cols <- lapply(cols_uniq, function(col) col[pos])
  names(cols) <- field_names
  attr(cols, "null_row") <- null_uniq[pos]
  attr(cols, "verdicts") <- lapply(verdicts_uniq, function(col) col[pos])
  cols
}

# The Stage A rows of the distinct prepared inputs, from the cache where it has
# them and computed (then stored) where it does not. Returns `uniq` (those
# inputs), `columns` (the `.spu_stage_a_fields` columns, one element per element
# of `uniq`) and `pos` (each input row's place in `uniq`). `parse_input` must
# carry no attributes: `unique()` reads a matrix by row.
._stage_a_rows_cached <- function(parse_input, opts) {
  a_fields <- vapply(.spu_stage_a_fields, function(f) f$name, character(1))
  n_a_fields <- length(.spu_stage_a_fields)
  # BEFORE unique(): neutralizing here rather than on `uniq` is what keeps the
  # `match(parse_input, uniq)` expansion below in step. Neutralizing the unique
  # vector would leave the input vector holding bytes the unique vector no
  # longer contains, and every row would gather from the wrong position.
  parse_input <- .prepare_url_input(parse_input)$url
  uniq <- unique(parse_input)
  m <- length(uniq)

  # Only a real URL string (non-NA, non-empty) participates in the cache.
  cacheable <- !is.na(uniq) & nzchar(uniq)
  keys <- rep(NA_character_, m)
  if (any(cacheable)) {
    keys[cacheable] <- .parse_cache_keys(uniq[cacheable], opts)
  }

  # Batch cache lookup over the cacheable keys.
  cached <- rep(list(.rurl_cache_sentinel), m)
  if (any(cacheable)) {
    cached[cacheable] <- .cache_get_many("full_parse", keys[cacheable])
  }
  hit <- !vapply(cached, identical, logical(1), .rurl_cache_sentinel)

  # Unique-level Stage A columns, initialized to the null-row defaults.
  a_uniq <- lapply(.spu_stage_a_fields, function(f) rep(f$default, m))
  names(a_uniq) <- a_fields

  # Fill cache hits. A hit value is an unnamed Stage A field list; null-ness is
  # carried by the `null_row` FIELD rather than by a NULL value, so a null row's
  # classifier flags survive the round trip (see .spu_stage_a_fields). A legacy
  # NULL value is still tolerated -- it simply keeps the defaults, which is what
  # it always meant. Fields are gathered one at a time with the builtin `[[`, so
  # reconstruction avoids a closure per hit.
  if (any(hit)) {
    hit_idx <- which(hit)
    is_null_hit <- vapply(cached[hit_idx], is.null, logical(1))
    nn_idx <- hit_idx[!is_null_hit]
    if (length(nn_idx) > 0L) {
      nn_vals <- cached[nn_idx]
      for (j in seq_len(n_a_fields)) {
        a_uniq[[j]][nn_idx] <- vapply(
          nn_vals, `[[`, .spu_stage_a_fields[[j]]$template, j
        )
      }
    }
  }

  # Compute Stage A for the misses, including NA and the empty reference.
  need_idx <- which(!hit)
  if (length(need_idx) > 0L) {
    a_cols <- ._parse_stage_a_vec(uniq[need_idx], opts)
    for (nm in a_fields) {
      a_uniq[[nm]][need_idx] <- a_cols[[nm]]
    }

    # Store the freshly computed, cacheable Stage A rows as the unnamed field
    # list -- INCLUDING null rows, whose `null_row` field marks them and whose
    # classifier flags the layered verdicts need. NA / "" are never cached.
    store_idx <- need_idx[cacheable[need_idx]]
    if (length(store_idx) > 0L) {
      cells <- lapply(a_fields, function(nm) {
        .shared_cells(a_uniq[[nm]][store_idx], ascii = nm == "parse_state")
      })
      store_vals <- lapply(seq_along(store_idx), function(i) {
        lapply(cells, `[[`, i)
      })
      .cache_set_many("full_parse", keys[store_idx], store_vals)
    }
  }

  list(uniq = uniq, columns = a_uniq, pos = match(parse_input, uniq))
}

# A column as a list of length-1 cells, for the cache to store. A `[[` per value
# would allocate a vector for each (56 bytes), and most cells of a batch are NA,
# TRUE or FALSE; those are one shared vector each here. So is each distinct
# value of a column declared `ascii`. Any other value keeps a cell of its own:
# `match()` reads two strings that differ only in their encoding mark as
# equal, so sharing them by value could swap marks between rows.
.shared_cells <- function(col, ascii = FALSE) {
  if (ascii || is.logical(col)) {
    values <- unique(col)
    return(as.list(values)[match(col, values)])
  }
  cells <- as.list(col)
  na <- which(is.na(col))
  cells[na] <- cells[na[1L]]
  cells
}

# Neutralize bytes-marked input to NA before it can reach any string operation.
#
# `Encoding(x) <- "bytes"` is R's declaration that a value is NOT text, and
# stringi honors it by refusing such a string WHOLESALE: `stri_escape_unicode()`
# inside `.cache_key_ascii()` throws "bytes encoding is not supported by this
# function" before the parse has even begun. That throw took the entire
# vectorized call with it -- `get_host()` over 1000 URLs lost all 1000 because
# one row carried a bytes mark (RURL-jttoigtc). Same broken promise as
# RURL-kmpnbvdl, at a different seam and with a different trigger: kmpnbvdl's
# guards scope on `validUTF8()` and on `Encoding()` being "UTF-8"/"latin1", and
# a "bytes" mark is neither, so they never see this row.
#
# NA, not a repair. There is no locale-free reading of a value whose author has
# declared it is not text, so `error` is the correct VERDICT here -- it is only
# the THROW that is wrong. Mapping to NA puts the row on the existing null-row
# path, where it reports `parse_status` "error" exactly like NA and "" input,
# and it costs no new column or field (ADR 0006).
#
# Deliberately NOT applied to `original_url`: safe_parse_urls() restores that
# column from the untouched input vector, so the caller still gets their own
# bytes back in the echo and can see WHICH row was refused.
#
# Reached through .prepare_url_input(), the one input boundary, below.
# Idempotent and O(n) in C, so calling it at more than one seam is cheap. Every
# function that reads the string itself calls it: a sibling reader of the same
# vector that skipped it threw on a bytes row even with the funnel guarded. The
# measured case was a `mailto:` row AND a bytes row under
# `scheme_acceptance = "general"` in one safe_parse_urls() call, through a
# parse-table mask that RURL-ezzhzoyf has since removed;
# test-locale-invariance.R keeps that batch.
.neutralize_bytes_input <- function(url) {
  bytes <- Encoding(url) == "bytes"
  if (any(bytes)) {
    url[bytes] <- NA_character_
  }
  url
}

# Re-spell latin1-marked input as UTF-8 before anything reads it
# (RURL-buemdwcq).
#
# A latin1 mark declares that octet 0xNN is the character U+00NN, so
# "http://h/?\xfc" marked latin1 IS "http://h/?\u00fc": R compares the two
# equal, `unique()` folds them, and the parse cache keys them alike. The parse
# did not read them alike. Only the whatwg web route's encoders honored the
# mark; elsewhere the octet went through as a byte, so under `NULL` the query
# became `%FC` where the twin's is `%C3%BC`, under `rfc3986` a UTF-8-marked
# string holding the lone, invalid octet 0xFC, and a non-ASCII host or any
# general-routed row failed. The shared cache key then served whichever twin
# was parsed first to the other, so a row's value depended on call order.
#
# The conversion is the exact ISO 8859-1 map, in base R (RURL-yyeohqah, ADR
# 0019): octet 0xNN becomes code point U+00NN, so 0x80-0x9F are the C1
# controls U+0080-U+009F, as the whatwg route reads them. It never consults
# the session locale. `enc2utf8()` and `iconv(from = "latin1")` are not used:
# R's own translation reads 0x80-0x9F as CP1252 on Windows (see
# test-locale-invariance.R, section 5).
#
# Called by .prepare_url_input(), below, which every entry point goes
# through, by the cache key (.cache_key_ascii()), and by the parameter-name
# globs (.compile_param_matcher() for the patterns, .param_matches() for the
# names).
.latin1_input_to_utf8 <- function(url) {
  latin1 <- !is.na(url) & Encoding(url) == "latin1"
  if (any(latin1)) {
    url[latin1] <- vapply(
      url[latin1], function(s) intToUtf8(as.integer(charToRaw(s))),
      character(1L), USE.NAMES = FALSE
    )
  }
  url
}

# The one input boundary (RURL-cwzickqy). R hands rurl a string in one of four
# representations -- UTF-8, latin1, bytes, or unmarked native bytes that may
# not be valid UTF-8 -- and every entry point that reshapes a URL string used
# to prepare them itself. The copies drifted: the parse seams ran both helpers
# above, serialize_url(), the host helpers, get_mailto_recipients() and
# resolve_url() copied only the latin1 half, and check_schemes() handed the
# raw string back to .has_explicit_authority(). A bytes row then threw out of
# the whole call at every entry point but the parse, and resolve_url() read an
# invalid-UTF-8 row by the session locale.
#
# Returns `list(url, decodable)`:
#
#   * `url`: the input with a bytes-marked element as NA
#     (.neutralize_bytes_input()), a latin1 element re-spelled as UTF-8
#     (.latin1_input_to_utf8()), and an unmarked element declared UTF-8 with
#     `Encoding<-`, never `enc2utf8()`, which would transcode from the session
#     locale. The bytes do not move, only the reading of them stops depending
#     on LC_CTYPE (the rule .rfc3986_declare_native_utf8() and
#     .mark_host_utf8() already apply further in). An element already marked
#     UTF-8 is untouched.
#   * `decodable`: per element, whether `url` is valid UTF-8 (TRUE for NA, which
#     has nothing to decode). The boundary reports the verdict and does not act
#     on it: whether an undecodable string is an error, or is read with
#     U+FFFD replacement, is the parser's question under each standard, and
#     the parsers answer it today (the whatwg arm replaces, the rfc3986 arm
#     rejects). An entry point that cannot hand the row to a parser acts on
#     the verdict itself, as that parser would: resolve_url() reshapes both
#     operands as strings first, so it reads an undecodable one as U+FFFD
#     under whatwg and as NA under rfc3986.
#
# Ownership. The function that READS a URL string calls this, not its caller:
# the parse funnel (._stage_a_rows_cached()) and the scalar and vector parse
# entries, the serializer record (.fsss_record_vec(), behind serialize_url(),
# format_url() and the key), the metadata engine (._url_metadata_vec(), behind
# the companion helpers and the host policy), the key state, and every export
# that reads the string itself before or beside those (resolve_url(),
# check_schemes(), get_mailto_recipients()). A wrapper that only forwards the
# string to one of them is prepared by it and cannot skip it. It is idempotent,
# so a string prepared twice is the string prepared once. What an output
# ECHOES (safe_parse_urls()'s `original_url`, check_schemes()'s `url`, the
# recipient table's `url`) is the caller's own element, never this one.
# test-input-boundary.R holds every export to it.
#
# ASCII fast path: a vector with no non-ASCII element (nearly every call)
# returns as it came, with an unnamed verdict. Base `Encoding()` reads the
# marks (RURL-yyeohqah, ADR 0019). It reports an ASCII element and an unmarked
# non-ASCII one alike as "unknown", so the unmarked elements are told apart by
# a byte-mode scan for an octet at or above 0x80. A non-character `url` (a
# number, a logical NA) has no marks and returns as it came.
.prepare_url_input <- function(url) {
  if (!is.character(url)) {
    return(list(url = url, decodable = rep(TRUE, length(url))))
  }
  enc <- Encoding(url)
  native <- enc == "unknown"
  if (any(native)) {
    high <- .bytes_detect(url[native], "[\\x80-\\xff]")
    native[native] <- !is.na(high) & high
  }
  if (!any(native) && all(enc == "unknown")) {
    return(list(url = url, decodable = rep(TRUE, length(url))))
  }
  url <- .latin1_input_to_utf8(.neutralize_bytes_input(url))
  if (any(native)) {
    Encoding(url[native]) <- "UTF-8"
  }
  list(url = url, decodable = is.na(url) | validUTF8(url))
}

# The scheme as the prepared input SPELLS it, for the rows where that token is
# the scheme the parse settled on (RURL-gkmwqpos, RUL-007). `raw_scheme` is
# the ASCII-lowercased classification token; this is its source spelling,
# which RFC 3986 sec 6.2.2.1 treats as un-normalized and which only
# `serialize_url(form = "source")` renders. Falls back to `raw_scheme` where
# the prepared input carries no scheme token, where the token differs from the
# settled scheme other than by case (a fabricated `http://` prefix over a
# host-port input, a scheme-relative rewrite), or where `raw_scheme` is NA --
# so the spelling can never name a scheme the parse did not find. It is
# handed the PARSED scheme, never the one `protocol_handling` presents
# (RURL-uxkksgtu).
.source_scheme_spelling_vec <- function(prepared, raw_scheme) {
  out <- raw_scheme
  ok <- !is.na(raw_scheme) & !is.na(prepared)
  if (!any(ok)) {
    return(out)
  }
  # Byte mode (ADR 0019): the pattern is ASCII, so it reads valid UTF-8 as
  # ICU did, and a leading U+FEFF, which stringi read past, is data that no
  # scheme starts with.
  token <- .bytes_capture(prepared[ok], "^([A-Za-z][A-Za-z0-9+.\\-]*):")[, 2L]
  same <- !is.na(token) & .ascii_tolower(token) == raw_scheme[ok]
  idx <- which(ok)[same]
  out[idx] <- token[same]
  out
}

# Stage A (vector): the option-INDEPENDENT parse core (RURL-dkwrebdt). Runs the
# expensive, presentation-independent phases -- scheme detection + parser input
# prep (1), the parse and raw-component extraction (2), final-scheme policy
# (4), IP detection (5), the standard host model (5b), and the
# registered-domain / TLD derivation (7) computed in BOTH the ascii and unicode
# spellings so host_encoding stays a Stage-B choice. Returns the Stage A columns
# named by .spu_stage_a_fields plus a `null_row` attribute (invalid input,
# phase-1 rejection, or parse failure). Its output for a given URL depends only
# on the options in .parse_cache_keys(), so it is memoized once
# and reused across every presentation profile.
._parse_stage_a_vec <- function(urls, opts) {
  n <- length(urls)

  # Callers map non-character input to NA before the engine.
  valid <- !is.na(urls) # RFC 3986 section 4.2 includes the empty reference.

  # Phase 1: scheme detection and parser-input preparation. url_standard is
  # passed
  # so the host-shape gate parses numeric IPv4 attempts faithfully instead of
  # rejecting them under a selector (RURL-luwvkwhd).
  prep <- .prepare_urls_for_parse_vec(
    urls, opts$protocol_handling, opts$scheme_relative_handling,
    opts$url_standard, opts$scheme_policy, opts$scheme_acceptance,
    opts$fixup_posture
  )

  # ADR 0012 Layer 4b-2 (RURL-qbnelzku): general-acceptance routing. Under
  # scheme_acceptance == "general", `.general_parse_vec` decomposes the
  # opaque / non-special-authority / RFC-generic / RFC-8089-file rows the
  # posture routes OFF the web route. Under "web" only some `rfc3986` rows take
  # it, such as `file:` URLs and http(s) URLs with an empty authority (#35);
  # every web-route vector below stays bit-identical. These rows are cut
  # from web_parseable and their components installed directly (mirroring the
  # whatwg_file / rfc3986_path_rootless blocks). Rows the gate/parser rejects
  # (gen$ok = FALSE) simply never join parse_ok, so they present as errors.
  #
  # The general route gets the SAME WHATWG step-1 treatment the web route
  # already had: remove every ASCII tab/LF/CR before anything is parsed. That
  # step is scheme-independent in WHATWG, but it lived only inside
  # `._prepare_urls_vec` (parse-phases.R), so the rows routed off the web route
  # were still handed the raw string -- `foo://ho<TAB>st/` kept the tab and
  # percent-encoded it into the host, and `foo://ho<LF>st/` was rejected
  # outright (RURL-lsgdeisl). The special-scheme backslash rewrite is NOT
  # applied: it must not start firing on non-special schemes. The browser fixer
  # IS (RURL-vmsmlflr), so a row it rewrote is routed and parsed on its fixed
  # spelling, as the web route already parses it; see
  # .general_route_input_vec(). A byte-for-byte no-op unless url_standard ==
  # "whatwg", fixup_posture == "browser", or a `//` row under `rfc3986` with
  # scheme_relative_handling = "keep", "http" or "https" (its `http:` or
  # `https:` prefix, RURL-ozpxupgq, RURL-vubwgoxo).
  gen_input <- .general_route_input_vec(urls, opts)
  gen <- .general_parse_vec(gen_input, opts$url_standard,
                            opts$scheme_acceptance, opts$scheme_policy)
  general_route <- valid & gen$general_parsed

  # Phase 2: the web parse (the only per-URL loop) over the surviving rows.
  parseable <- valid & !prep$rejected
  rfc3986_path_rootless <- parseable & prep$rfc3986_path_rootless
  whatwg_file <- parseable & prep$whatwg_file
  web_parseable <- parseable & !rfc3986_path_rootless & !whatwg_file &
    !general_route
  # Splitting the authority at the LAST "@" is the WHATWG authority state, so it
  # is on for exactly that standard. NOT for `rfc3986`, which rejects a repeated
  # raw "@" (P2.1 C-03; test-url-standard-authority.R).
  #
  # The deleted pre-parse repair was gated `!is.null(url_standard)` instead, and
  # reproducing that here WIDENS `rfc3986` by 165 rows of the at-sweep corpus.
  # The reason is worth recording: the repair's regex needed a literal "//", so
  # it never fired on a THREE-slash URL, and `http:///u@@h.com/p` was rejected
  # by the parser. The uniform RFC gate does not catch that shape -- it judges
  # the raw input, where "@" is a perfectly legal pchar in the path
  # `/u@@h.com/p` -- so the parser was the only thing rejecting it. Moving the
  # split into the parser under the wider gate would have handed `rfc3986` the
  # recovery RURL-qrfrvmkg took away.
  last_at <- .is_whatwg(opts$url_standard)
  # The host's percent-decode order, per selected standard (RURL-rgjpcbuk).
  # This used to be compensated for in front of the parser, by masking every
  # host triplet as filler and substituting the profile's spelling back
  # afterwards; the parser owns it now. See `host_pct` in R/parse-web.R.
  host_pct <- .web_host_pct_policy(opts$url_standard)
  # Which LITERAL host bytes the selected standard admits (RURL-ezhzpkhg
  # deletion 1, ADR 0013 superseding ADR 0009). Compensated for in front of the
  # parser until now as well, by substituting filler for the gap bytes and
  # restoring the true host once the structure had been read. See
  # `host_charset` in R/parse-web.R.
  host_charset <- .web_host_charset_policy(opts$url_standard)
  # Whether an unwritable byte outside the authority is refused or escaped
  # (RURL-ezhzpkhg deletion 5). This used to be a SECOND parse: Phase 1 kept a
  # copy of the input respelled with the WHATWG encode sets, and a row that
  # failed the first attempt was re-parsed from that copy. See `pqf_bytes` in
  # R/parse-web.R for why a retry-on-failure cannot express the rule.
  pqf_bytes <- .web_pqf_policy(opts$url_standard)
  # Whether the accepted query/fragment are stored as the source spelled them
  # (RURL-gkmwqpos, RUL-007). See `pqf_source` in R/parse-web.R: under
  # `rfc3986` sec 6.2.2.1's hex-case fold is the `normalized` serializer's job.
  pqf_source <- .web_pqf_source_policy(opts$url_standard)
  # Which host tokens read as an IPv4 address (RURL-ezhzpkhg deletion 4). The
  # last of the compensations: a Phase-1 rewrite canonicalized WHATWG-valid IPv4
  # hosts in the URL STRING so the old engine could read the rest of it. See
  # `host_ipv4` in R/parse-web.R for what its regex gate cost.
  host_ipv4 <- .web_host_ipv4_policy(opts$url_standard)
  # What an ABSENT path after the authority parses to (RURL-epoinamh). See
  # `empty_path` in R/parse-web.R for why the sec 6.2.3 "/" is a normalization
  # and not a parse step.
  empty_path <- .web_empty_path_policy(opts$url_standard)
  # Whether a well-formed triplet's DECODED octet must also be an admissible
  # literal host byte (RURL-crrgaiel). See `host_pct_octets` in R/parse-web.R:
  # RFC 3986 sec 3.2.2 places no condition on what `pct-encoded` denotes, so
  # `rfc3986` judges the raw token and leaves the octet encoded.
  host_pct_octets <- .web_host_pct_octets_policy(opts$url_standard)
  port_range <- .web_port_range_policy(opts$url_standard)
  # Whether a bracketed host may be an RFC 3986 IPvFuture literal
  # (RURL-zniwbsdh). See `ip_future` in R/parse-web.R.
  ip_future <- .web_ipvfuture_policy(opts$url_standard)
  parsed_list <- vector("list", n)
  parse_idx <- which(web_parseable)
  if (length(parse_idx) > 0L) {
    parsed_list[parse_idx] <- lapply(
      prep$url_to_parse[parse_idx], .parse_web_url_one,
      last_at_userinfo = last_at, host_pct = host_pct, pqf_bytes = pqf_bytes,
      host_charset = host_charset, host_ipv4 = host_ipv4,
      empty_path = empty_path, host_pct_octets = host_pct_octets,
      port_range = port_range, pqf_source = pqf_source,
      ip_future = ip_future, observe_presence = TRUE
    )
  }
  web_ok <- web_parseable & !vapply(parsed_list, is.null, logical(1))
  file_parse <- .parse_whatwg_file_urls_vec(prep$whatwg_file_input[whatwg_file])
  file_ok <- rep(FALSE, n)
  file_ok[whatwg_file] <- file_parse$ok
  # General-acceptance rows that parsed successfully (incl. the RFC gate).
  general_ok <- general_route & gen$ok
  parse_ok <- web_ok | rfc3986_path_rootless | file_ok | general_ok
  # UNIFORM RFC 3986 generic-URI gate (RURL-qrfrvmkg, adopting RURL-pfewxbhb
  # Option (a)). Applied at the ONE point every route has already converged on,
  # so the profile is a property of the SELECTED STANDARD rather than of which
  # parser happened to own the row: the web route (http/https/ftp/ftps), the
  # path-rootless slice, the RFC 8089 `file:` overlay and the general-routed
  # opaque/RFC rows all meet the same grammar. Before this, only the last two
  # did -- `file://C|/x` errored while `http://a|b/` parsed, though '|' is in no
  # RFC 3986 production. Path-rootless is INCLUDED deliberately: `path-rootless`
  # is itself an RFC 3986 production, so a row admitted under it has no claim to
  # skip the grammar that defines it.
  #
  # The mask is all-TRUE under `whatwg`, so its output is bit-identical.
  # `.parse_cache_keys()` already carries `url_standard`, so no cross-standard
  # cache entry can go stale.
  parse_ok <- parse_ok &
    .rfc3986_uniform_gate_ok(prep$rfc_gate_input, opts$url_standard)
  null_row <- !parse_ok

  # Pull raw components into columns (mirrors .extract_raw_components() and the
  # port/fragment/user/password fields of .assemble_parse_result(), using `$`
  # exactly as the scalar code does).
  raw_scheme <- vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$scheme, NA_character_)
  }, character(1), USE.NAMES = FALSE)
  raw_host <- vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$host, NA_character_)
  }, character(1), USE.NAMES = FALSE)
  # Cache the web parser's own token alongside the normalized host. The
  # general parser already keeps the spelling of an RFC reg-name.
  escaped_host <- rep(NA_character_, n)
  if (identical(opts$url_standard, "rfc3986") && any(web_ok)) {
    tokens <- vapply(parsed_list[web_ok], `[[`, character(1), "host_token")
    escaped_host[web_ok] <- ifelse(
      .bytes_detect(tokens, "%", fixed = TRUE), tokens, NA_character_
    )
  }
  # The host shim's restore step used to run here (RURL-dxwxeamq /
  # RURL-rgjpcbuk): for rows Phase 1 had masked, the parser's `$host` was
  # filler and the profile-correct host was substituted back before IP
  # detection and the host model. Both halves of that shim are gone
  # (RURL-ezhzpkhg deletions 1 and 2, ADR 0013), so `$host` is already the
  # profile-correct host and there is nothing to restore.
  #
  # `host-charset-shimmed` (ADR 0006/0009) survives the shim it was named
  # after, because it always described the RESULTING HOST rather than the layer
  # that admitted it: TRUE where a WHATWG parse produced a host carrying one of
  # the 15 `.WEB_HOST_GAP_BYTES` code points (R/parse-web.R, which records what
  # each was frozen from). Derived from the parsed host, so
  # it covers both spellings -- `%60` decodes to "`" under `host_pct =
  # "decode"` and reads identically to a literal one.
  host_charset_shimmed <- rep(FALSE, n)
  if (.is_whatwg(opts$url_standard) && any(web_ok)) {
    host_charset_shimmed[web_ok] <- vapply(
      raw_host[web_ok],
      function(h) {
        !is.na(h) && any(.web_bytes(h) %in% .WEB_HOST_GAP_BYTES)
      },
      logical(1), USE.NAMES = FALSE
    )
  }
  # Path is re-derived from the prepared input (not the parser's normalized
  # $path) so
  # dot segments survive to path_normalization; see .extract_raw_path_vec().
  engine_path <- vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$path, NA_character_)
  }, character(1), USE.NAMES = FALSE)
  raw_path <- engine_path
  if (any(web_ok)) {
    raw_path[web_ok] <- .extract_raw_path_vec(
      prep$url_to_parse[web_ok], engine_path[web_ok], pqf_bytes
    )
  }
  # query/fragment/userinfo are taken from the parser as-is. Whether the
  # parser's query/fragment ARE the source bytes is `pqf_source`'s question
  # (R/parse-web.R, RUL-007, RUL-015): under `rfc3986` they are stored as
  # written, so an existing "%xx" keeps its hex case and a raw byte >= 0x80
  # stays raw, exactly as the re-derived path does; under `whatwg` an existing
  # "%xx" keeps its hex case too but a byte >= 0x80 is encoded (RURL-djvqopjk).
  # Both standards keep userinfo hex case as written (RURL-jzwshyqb,
  # RURL-bxrbpzet).
  # .blank_to_na() maps a present-but-empty "" component to NA, which is where
  # the long-shipped "empty component == absent" behavior is enforced (see
  # .blank_to_na in utils.R).
  raw_query <- .blank_to_na(vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$query, NA_character_)
  }, character(1), USE.NAMES = FALSE))
  raw_fragment <- .blank_to_na(vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$fragment, NA_character_)
  }, character(1), USE.NAMES = FALSE))
  raw_user <- .blank_to_na(vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$user, NA_character_)
  }, character(1), USE.NAMES = FALSE))
  raw_password <- .blank_to_na(vapply(parsed_list, function(p) {
    if (is.null(p)) NA_character_ else .if_null(p$password, NA_character_)
  }, character(1), USE.NAMES = FALSE))
  # Whether the parsed authority carried a userinfo DELIMITER (RUL-001). Read
  # off the parser, not off `raw_user`: .parse_web_url_one() returns a non-NULL
  # (possibly empty) `user` exactly when an "@" split the authority, and the
  # .blank_to_na() above is what turns the empty `http://@host/` and
  # `http://:@host/` credentials into NA. The general route is filled in below
  # from `gen$userinfo` before ITS .blank_to_na() for the same reason.
  authority_userinfo <- vapply(parsed_list, function(p) {
    !is.null(p) && !is.null(p$user)
  }, logical(1), USE.NAMES = FALSE)
  # Which rows carry a userinfo that was actually SPLIT into a username and a
  # password. The web route always splits, so it is TRUE wherever that
  # route produced credentials; the general route sets it per row below. The
  # WHATWG userinfo percent-encode set keys off this and nothing else, because
  # encoding an UNDIVIDED userinfo would render its structural ":" as "%3A"
  # (RURL-micalqvh half b, RURL-ovpguvva).
  general_userinfo_split <- rep(FALSE, length(raw_user))
  raw_port <- vapply(parsed_list, function(p) {
    if (is.null(p)) {
      NA_integer_
    } else {
      suppressWarnings(as.integer(.if_null(p$port, NA_integer_)))
    }
  }, integer(1), USE.NAMES = FALSE)

  if (any(whatwg_file)) {
    raw_scheme[whatwg_file] <- "file"
    raw_host[whatwg_file] <- file_parse$host
    raw_path[whatwg_file] <- file_parse$path
    raw_query[whatwg_file] <- file_parse$query
    raw_fragment[whatwg_file] <- file_parse$fragment
    raw_user[whatwg_file] <- NA_character_
    raw_password[whatwg_file] <- NA_character_
    authority_userinfo[whatwg_file] <- FALSE
    raw_port[whatwg_file] <- NA_integer_
  }

  if (any(rfc3986_path_rootless)) {
    raw_scheme[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_scheme[rfc3986_path_rootless]
    raw_host[rfc3986_path_rootless] <- NA_character_
    raw_path[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_path[rfc3986_path_rootless]
    raw_query[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_query[rfc3986_path_rootless]
    raw_fragment[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_fragment[rfc3986_path_rootless]
  }

  # ADR 0012 Layer 4b-2: install the general-routed components. host is the
  # posture host verbatim (opaque UTF-8 %-encoded / RFC source-preserving,
  # never punycode -- ADR 0002); query/fragment go through .blank_to_na so the
  # public columns keep the empty->NA contract (`parse_state`, below, keeps the
  # empty-vs-absent distinction for Stage B's serializers).
  if (any(general_ok)) {
    raw_scheme[general_ok] <- gen$scheme[general_ok]
    raw_host[general_ok] <- gen$host[general_ok]
    raw_path[general_ok] <- gen$path[general_ok]
    raw_query[general_ok] <- .blank_to_na(gen$query[general_ok])
    raw_fragment[general_ok] <- .blank_to_na(gen$fragment[general_ok])
    # Credentials (RURL-ovpguvva). `gen$userinfo_kind` says which parser the
    # row's userinfo came from, so the rule is read off the parse rather than
    # re-derived from the scheme here:
    #   * "authority" -- a WHATWG authority userinfo. SPLIT at the FIRST ":"
    #     into username / password, exactly as the authority state does. Before
    #     this the opaque parser dropped userinfo entirely, so `sc://u:p@h/x`
    #     reported NA credentials while the web route reported them exactly.
    #   * "rfc8089"   -- the `file:` overlay's `[ userinfo "@" ]`, UNDIVIDED by
    #     production. App. E.1 warns a password there is "a serious security
    #     exposure", so rurl does not manufacture a split the RFC never draws.
    # These are the RAW source slices in both cases; the WHATWG userinfo
    # percent-encode set is applied later, and only to the split rows, so a
    # structural ":" is never rendered as "%3A".
    # Delimiter presence is read BEFORE .blank_to_na(): `sc://@h/` carries an
    # empty userinfo, which is still a userinfo delimiter (RUL-001).
    authority_userinfo[general_ok] <- !is.na(gen$userinfo[general_ok])
    gen_ui <- .blank_to_na(gen$userinfo[general_ok])
    gen_split <- !is.na(gen_ui) &
      !is.na(gen$userinfo_kind[general_ok]) &
      gen$userinfo_kind[general_ok] == "authority"
    gen_pw <- rep(NA_character_, length(gen_ui))
    if (any(gen_split)) {
      colon <- regexpr(":", gen_ui[gen_split], fixed = TRUE)
      has_colon <- colon > 0L
      ui <- gen_ui[gen_split]
      pw <- rep(NA_character_, length(ui))
      pw[has_colon] <- substring(ui[has_colon], colon[has_colon] + 1L,
                                 .Machine$integer.max)
      ui[has_colon] <- substring(ui[has_colon], 1L, colon[has_colon] - 1L)
      gen_ui[gen_split] <- .blank_to_na(ui)
      gen_pw[gen_split] <- .blank_to_na(pw)
    }
    raw_user[general_ok] <- gen_ui
    raw_password[general_ok] <- gen_pw
    general_userinfo_split[general_ok] <- gen_split
    raw_port[general_ok] <- suppressWarnings(as.integer(gen$port[general_ok]))
  }

  # A `mailto:` URL with no `//` is an opaque path, so it has no host and no
  # user: WHATWG URL Standard ("A URL's host is null or a host"; a non-special
  # scheme not followed by `/` goes to the opaque path state) and RFC 3986
  # section 3 (an authority exists only after `//`). The general parser above
  # already leaves both NA, as for any other opaque path (`foo:a@b.com`). ADR
  # 0012 D7 used to install the first recipient's domain and local-part here
  # as `host` / `user`; RURL-ezzhzoyf withdrew that, and the recipients are
  # read with get_mailto_recipients().

  # A path whose octets are not valid UTF-8 is a parse failure
  # (RURL-otrpfhmq). It used to THROW out of the whole batch instead, from
  # `.extract_raw_path_vec()` (and, under `rfc3986`, from
  # `.rfc3986_path_rootless_vec()`). Failing the row is the RURL-kmpnbvdl
  # contract: under `rfc3986` the uniform grammar gate already rejects these
  # rows -- a "keep" path would hand Stage B bytes its path steps cannot
  # read. `whatwg` never gets here: it parses a scalar-value string, the octet
  # already read as U+FFFD. `validUTF8()` is a byte test, so the verdict is
  # the same in every locale. The path is blanked so Stage B, which runs over
  # null rows too, never reads it. Every route has installed its path by here.
  # "latin1" is exempt, as in `.grepl_decodable()`: every octet decodes there.
  path_undecodable <- !is.na(raw_path) & !validUTF8(raw_path) &
    Encoding(raw_path) != "latin1"
  if (any(path_undecodable)) {
    null_row <- null_row | path_undecodable
    raw_path[path_undecodable] <- NA_character_
  }

  # Every host source (web route, shim restore, `file:`, the general/opaque
  # parser) has merged into `raw_host` by here, so this is the single vector-
  # path chokepoint at which the host's encoding can be declared once for all
  # downstream consumers (`pslr`, `punycoder::host_normalize()`).
  raw_host <- .mark_host_utf8(raw_host)

  # Phase 4: the scheme clean_url presents, per protocol policy. It is
  # presentation only (ADR 0010, RURL-uxkksgtu): the record, the verdicts and
  # every parse-path classifier read `raw_scheme`, the scheme the parse settled
  # on (diagnostics and serialize run with protocol_handling = "keep").
  # Only the web route reads the "http://"-prefixed `url_to_parse`, so only a
  # web-route row carries an inferred scheme; the general, path-rootless and
  # WHATWG file routes parse it without the inferred "http://" prefix
  # (RURL-ndwnalfe).
  final_scheme <- .derive_final_scheme_vec(
    opts$protocol_handling, prep$looks_like_protocol,
    prep$add_http & web_parseable, raw_scheme
  )
  # The scheme AS SPELLED (RURL-gkmwqpos, RUL-007). Every route ASCII-lowercases
  # `raw_scheme` -- the web parser at its scheme production, the general parser
  # in `.general_parse_vec()` -- and every classifier downstream keys off that
  # folded token, so `raw_scheme` keeps it. But RFC 3986 sec 6.2.2.1 makes
  # scheme case folding a NORMALIZATION, which `serialize_url(form = "source")`
  # must not apply; it reads the spelling back from here, the same way the
  # host's source spelling is carried since RURL-xkhbhaje. Read off the
  # prepared input, and only where the token there IS the scheme the parse
  # settled on (a fabricated `http://` prefix or a demoted token falls back to
  # `raw_scheme`), so a disagreeing pair never emits a scheme the parse did
  # not find.
  source_scheme <- .source_scheme_spelling_vec(prep$url_to_parse, raw_scheme)

  # Phase 5: IP host detection (on the parsed host, which may be a coerced
  # IPv4).
  is_ip_host <- .detect_ip_host_vec(raw_host)
  # WHATWG §3.5: an opaque host never goes through the IPv4 parser,
  # even when its spelling is dotted decimal. Bracketed IPv6 is separate.
  opaque <- !is.na(gen$host_form) & gen$host_form == "opaque"
  is_ip_host[general_route & opaque] <- FALSE
  is_ip_pre_model <- is_ip_host

  # Phase 5b: url_standard host IPv4/reg-name model (RURL-luwvkwhd). It
  # restores the RFC reg-name spelling (or keeps the parser's WHATWG coercion)
  # and marks WHATWG-fatal numeric hosts, which are folded into the null-row
  # set so they present as parse errors.
  model <- .apply_host_standard_model_vec(
    prep$input_host, raw_host, is_ip_host, opts$url_standard,
    prep$is_ipv4_attempt
  )
  model_host <- model$host
  is_ip_host <- model$is_ip
  # The web host model must never touch a general-routed host. It reads Phase
  # 1's host token, and where the general parser found no host that token is
  # part of the path: `http:////127.1/a` and `ftp:u@127.1/a` have none (RFC
  # 3986 sections 3.2 and 3.3). Web acceptance routes such rows here too, so
  # restore their host + IP verdict and exempt them from the model's
  # WHATWG-fatal reject whatever `scheme_acceptance` is (#35).
  model_host[general_route] <- raw_host[general_route]
  is_ip_host[general_route] <- is_ip_pre_model[general_route]
  null_row <- null_row | (model$fatal & !general_route)

  # PSL facts describe the parsed host. Even a leading www may be part
  # of the registered domain (www.com), so Phase 6 runs in Stage B only.
  # Phase 7: registered-domain and TLD derivation (batched pslr calls), computed
  # in BOTH spellings. "idna" forces ascii A-labels and "unicode" forces
  # decoded Unicode for every eligible host, so Stage B can reproduce every
  # host_encoding spelling (keep / idna / unicode) by SELECTING between the two
  # columns per row -- no further pslr call. host_is_ace drives the per-host
  # choice for the `rfc3986` "keep" spelling, mirroring
  # .derive_domain_tld_vec()'s own logic exactly; `whatwg` "keep" is ascii
  # (RUL-034).
  # ADR 0012 D2: a general non-special / opaque / reg-name / empty host is NOT
  # asserted to be a DNS name -- force its PSL input to NA so domain/tld resolve
  # to NA and the host never enters the pslr / punycode helpers (ADR 0002).
  # `psl_host` masks ONLY the general-routed rows; `final_host` (the public host
  # column) keeps the opaque host verbatim. Not applied under "web", where a
  # general-routed host such as `file://example.com/` keeps its domain.
  psl_host <- model_host
  if (identical(opts$scheme_acceptance, "general")) {
    psl_host[general_route] <- NA_character_
  }
  dt_ascii <- .derive_domain_tld_vec(
    psl_host, is_ip_host, opts$tld_source, "idna", opts$engine
  )
  dt_unicode <- .derive_domain_tld_vec(
    psl_host, is_ip_host, opts$tld_source, "unicode", opts$engine
  )
  host_is_ace <- .host_is_ace_vec(psl_host)

  # The state the owning parser knew (`.pack_parse_state()`), each route
  # writing its own rows in the order the components above were installed. The
  # web and `file:` routes know no opaque path: a special scheme's path is a
  # list (WHATWG), and an authority admits only path-abempty (RFC 3986
  # section 3.3).
  query_kind <- rep("absent", n)
  fragment_kind <- rep("absent", n)
  query_kind[web_ok] <- vapply(
    parsed_list[web_ok], `[[`, character(1), "query_kind"
  )
  fragment_kind[web_ok] <- vapply(
    parsed_list[web_ok], `[[`, character(1), "fragment_kind"
  )
  path_state <- rep(
    if (.is_whatwg(opts$url_standard)) "list" else "abempty", n
  )
  host_kind <- .host_kind(model_host)
  authority_delimiter_present <- prep$authority_delimiter_present
  if (any(whatwg_file)) {
    query_kind[whatwg_file] <- file_parse$query_kind
    fragment_kind[whatwg_file] <- file_parse$fragment_kind
    authority_delimiter_present[whatwg_file] <-
      file_parse$authority_delimiter_present
  }
  if (any(rfc3986_path_rootless)) {
    query_kind[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_query_kind[rfc3986_path_rootless]
    fragment_kind[rfc3986_path_rootless] <-
      prep$rfc3986_path_rootless_fragment_kind[rfc3986_path_rootless]
    path_state[rfc3986_path_rootless] <- "rootless"
  }
  if (any(general_route)) {
    query_kind[general_route] <- gen$query_kind[general_route]
    fragment_kind[general_route] <- gen$fragment_kind[general_route]
    path_state[general_route] <- if (.is_whatwg(opts$url_standard)) {
      gen$path_kind[general_route]
    } else {
      gen$rfc_path_form[general_route]
    }
    host_kind[general_route] <- gen$host_kind[general_route]
    authority_delimiter_present[general_route] <-
      gen$authority_delimiter_present[general_route]
  }
  parse_state <- .pack_parse_state(
    !null_row, general_route, query_kind, fragment_kind, path_state,
    host_kind, authority_delimiter_present,
    port = ifelse(general_route, gen$port, NA_character_), raw_port = raw_port
  )

  cols <- list(
    final_scheme = final_scheme,
    source_scheme = source_scheme,
    raw_scheme = raw_scheme,
    final_host = model_host,
    escaped_host = escaped_host,
    is_ip_host = is_ip_host,
    raw_path = raw_path,
    raw_query = raw_query,
    raw_fragment = raw_fragment,
    raw_user = raw_user,
    raw_password = raw_password,
    general_userinfo_split = general_userinfo_split,
    authority_userinfo = authority_userinfo,
    parse_state = parse_state,
    raw_port = raw_port,
    domain_ascii = dt_ascii$domain,
    domain_unicode = dt_unicode$domain,
    tld_ascii = dt_ascii$tld,
    tld_unicode = dt_unicode$tld,
    host_is_ace = host_is_ace,
    looks_like_protocol = prep$looks_like_protocol,
    original_has_allowed_scheme = prep$original_has_allowed_scheme,
    is_scheme_relative = prep$is_scheme_relative,
    looks_like_host_port = prep$looks_like_host_port,
    scheme_less_userinfo = prep$scheme_less_userinfo,
    rfc3986_path_rootless = rfc3986_path_rootless,
    # Original (pre-parse) host token: NOT a cached Stage-A field (absent from
    # .spu_stage_a_fields) and never surfaced in the 14-column result, so it
    # widens no public output. The url_standard metadata seam
    # (.derive_url_metadata_vec) reads it off the direct ._parse_stage_a_vec()
    # call to compute shape-keyed host diagnostics (RURL-luwvkwhd / T2 seam).
    input_host = prep$input_host,
    # WHATWG backslash recognition (RURL-ledntyab): NOT a cached Stage-A field
    # either, read the same way by the metadata seam to emit
    # `invalid-reverse-solidus` only where a rewrite actually happened.
    backslash_rewritten = prep$backslash_rewritten,
    # WHATWG control-char strip (RURL-tyetpjym): same seam, emits
    # `control-char-stripped` only where a tab/LF/CR was actually removed.
    control_char_stripped = prep$control_char_stripped,
    # WHATWG leading/trailing strip (RURL-yvxpanix, step 1's first half): same
    # seam and likewise NOT a cached Stage-A field, emits
    # `leading-trailing-stripped` only where a leading/trailing
    # C0-control-or-space run was actually removed.
    leading_trailing_stripped = prep$leading_trailing_stripped,
    # WHATWG host-charset acceptance (RURL-dxwxeamq, ADR 0009 -> ADR 0013):
    # emits `host-charset-shimmed` where a WHATWG parse kept a host code point
    # in `.WEB_HOST_GAP_BYTES`. Derived above from the PARSED host, not from a
    # Phase-1 rewrite flag.
    host_charset_shimmed = host_charset_shimmed,
    # Also a cached Stage-A FIELD (not only the attribute below), so a cache
    # hit can report null-ness without the cache having to encode it as a NULL
    # value -- see the `null_row` entry in .spu_stage_a_fields.
    null_row = null_row
  )
  attr(cols, "null_row") <- null_row
  cols
}

# Stage B (vector): the presentation transform (RURL-dkwrebdt). A pure,
# never-cached function of the cached Stage A columns (`a`), the per-row
# original URL, `web_ok` (the complement of Stage A's null rows), and the
# validated presentation options. Runs the option-dependent phases -- path
# normalization (3), www (6), subdomain trimming (8), host encoding (9), case
# policy (10), clean-URL assembly (11), parse-status (12), and result assembly
# (13) -- selecting the domain/TLD spelling from Stage A's two spellings.
# Returns the 14 columns named by .spu_result_fields (null-row error defaults
# are applied by the caller). Every option EXCLUDED from the cache key is
# consumed here, so switching presentation profiles re-runs only this cheap
# stage.
._parse_stage_b_vec <- function(a, original_url, web_ok, opts) {
  is_ip_host <- a$is_ip_host

  # Select the domain/TLD spelling exactly as .derive_domain_tld_vec() would for
  # this host_encoding: idna -> ascii, unicode -> unicode, keep -> ascii for
  # ACE (xn--) hosts else unicode. Under `whatwg`, keep is the ASCII host the
  # host parser records (RUL-034), so domain/tld are ascii too and agree with
  # the host. domain/tld emptiness (used by parse-status) is
  # spelling-independent, so status is unaffected by the choice.
  use_ascii <- if (opts$host_encoding == "idna" ||
                     (opts$host_encoding == "keep" &&
                        .is_whatwg(opts$url_standard))) {
    rep(TRUE, length(a$host_is_ace))
  } else if (opts$host_encoding == "unicode") {
    rep(FALSE, length(a$host_is_ace))
  } else {
    a$host_is_ace
  }
  domain <- ifelse(use_ascii, a$domain_ascii, a$domain_unicode)
  tld <- ifelse(use_ascii, a$tld_ascii, a$tld_unicode)

  # ADR 0012 D2 / Layer 3c (RURL-jqlnnaiw): per-row Stage-B eligibility masks.
  # Under "web" all masks are TRUE. Only "general" needs the classifier.
  general_acceptance <- identical(opts$scheme_acceptance, "general")
  if (general_acceptance) {
    # Eligibility is a fact about the PARSED scheme (RURL-uxkksgtu): the
    # scheme `protocol_handling` presents only reaches clean_url.
    scheme_lc <- .ascii_tolower(a$raw_scheme)
    is_special_row <- !is.na(scheme_lc) & scheme_lc %in% .WHATWG_SPECIAL_SCHEMES
    # ADR 0012 Layer 4b-2 (RURL-qbnelzku): the state the owning parser knew,
    # as Stage A recorded it (#32). `gp` = the rows Stage A routed to the
    # posture parser AND that parsed ok (web_ok is the complement of Stage A's
    # null rows). Nothing is parsed again here.
    state <- .unpack_parse_state(a$parse_state, a$raw_port)
    gp <- state$general_routed & web_ok
    # path_kind / host_kind for eligibility: the L3a classifier proxy for the
    # web (special) rows, the TRUE parser kinds for the general-routed rows.
    pk <- .whatwg_path_kind(is_special_row, a$raw_path)
    hk <- .host_kind(a$final_host)
    if (any(gp)) {
      pk[gp] <- state$path_kind[gp]
      pk[gp & is.na(pk)] <- "list" # rfc posture: NA path_kind -> non-opaque
      hk[gp] <- state$host_kind[gp]
    }
    elig <- .stage_b_eligibility(
      "general", a$raw_scheme, opts$url_standard,
      path_kind = pk, host_kind = hk, is_ip_host = is_ip_host
    )
    # Special schemes like ws use the web parser but are outside the
    # HTTP(S) index and trailing-slash policy (ADR 0012 D2).
    index_slash_eligible <- elig$semantic_transform_eligible
  } else {
    index_slash_eligible <- rep(TRUE, length(a$raw_path))
  }

  # RFC 3986 section 5.2 resolves references before removing dots. Keep
  # unresolved paths out of every dot pass, including the record pass.
  normal_path <- a$raw_path
  if (general_acceptance) {
    unresolved <- gp & is.na(a$raw_scheme)
    if (any(unresolved)) {
      normal_path[unresolved] <- NA_character_
    }
  }
  # Phase 3: path normalization.
  path_final <- .normalize_path_vec(
    normal_path, opts$path_encoding, opts$path_normalization,
    opts$index_page_handling, opts$trailing_slash_handling,
    path_identity = opts$path_identity,
    index_slash_eligible = index_slash_eligible
  )
  # D2 "Hierarchical path transforms": revert ineligible (opaque-path) rows to
  # the pre-normalization baseline (a$raw_path). Presentation via path_encoding
  # for opaque paths is ADR 0011's separate escape hatch (deferred to L3b/L4b);
  # L3c only skips the hierarchical transforms here.
  if (general_acceptance) {
    # A general-routed row's path gets the identity and dot steps
    # `path_normalization` asks for and nothing else (RURL-kbjzwrkt): no slash
    # collapsing, index stripping or trailing-slash handling here, and no case
    # fold in Phase 10 below. ADR 0012 D2 makes those hierarchical transforms
    # depend on an HTTP(S) URL, and RUL-027 leaves the general-route clean_url
    # only the identity and dot steps, so the `path` column collapsed `//`,
    # stripped `index.html` and folded case that its own clean_url kept.
    # The governed dials reach here only through a named profile plus an
    # explicit override (ADR 0012 D6); index and trailing-slash handling also
    # under a direct call, the default "whatwg" included.
    general_norm <- switch(opts$path_normalization,
      both = "dot_segments",
      collapse_slashes = "none",
      opts$path_normalization
    )
    if (any(gp) && (!identical(general_norm, opts$path_normalization) ||
                      opts$index_page_handling != "keep" ||
                      opts$trailing_slash_handling != "none")) {
      path_final[gp] <- .normalize_path_vec(
        normal_path[gp], opts$path_encoding, general_norm,
        "keep", "none",
        path_identity = opts$path_identity
      )
    }
    revert <- !elig$path_eligible
    path_final[revert] <- a$raw_path[revert]
    if (any(unresolved)) {
      ref_path <- a$raw_path[unresolved]
      if (opts$path_identity == ".rfc3986_unreserved") {
        ref_path <- .rfc_reference_path_normalize(ref_path)
      }
      path_final[unresolved] <- .normalize_path_vec(
        ref_path, opts$path_encoding, "none", "keep", "none"
      )
    }
  }
  # Index-page and trailing-slash handling shape clean_url only (ADR 0017 D2
  # rows 5-6). The `path` column is the input's path under the selected
  # standard: the WHATWG path state keeps its segments, and RFC 3986 section
  # 6.2.3 makes `/dir` and `/dir/` different paths (RURL-sudxboym). So the
  # record takes a Phase-3 run without the two dials; `path_final` stays the
  # clean_url path. General-routed rows already ran without them.
  path_dialled <- opts$index_page_handling != "keep" ||
    opts$trailing_slash_handling != "none"
  path_record <- path_final
  if (path_dialled) {
    path_record <- .normalize_path_vec(
      normal_path, opts$path_encoding, opts$path_normalization,
      "keep", "none",
      path_identity = opts$path_identity
    )
    if (general_acceptance) {
      path_record[gp] <- path_final[gp]
      revert <- !elig$path_eligible
      path_record[revert] <- a$raw_path[revert]
    }
  }

  # Phases 6 and 8 change clean_url only (ADR 0003, ADR 0017 D2).
  final_host <- a$final_host
  host_dialled <- opts$www_handling != "none" ||
    !is.null(opts$subdomain_levels_to_keep)
  if (host_dialled) {
    eligible <- web_ok
    if (general_acceptance) {
      # ADR 0012 D2 separates host rendering from HTTP(S) cleaning.
      eligible <- eligible & !gp & elig$host_transform_eligible &
        elig$semantic_transform_eligible
    }
    final_host[eligible] <- .clean_host_vec(
      a$final_host[eligible], domain[eligible], is_ip_host[eligible],
      opts$www_handling, opts$subdomain_levels_to_keep, opts$tld_source,
      opts$engine, opts$url_standard
    )
  }

  # Phase 9: host encoding (idna / unicode).
  host_for_clean <- .apply_host_encoding_vec(
    final_host, opts$host_encoding, is_ip_host, opts$url_standard
  )
  # D2 "Host presentation (host_encoding)": revert ineligible hosts to the
  # pre-encoding host (post-subdomain `final_host`).
  if (general_acceptance) {
    revert <- !elig$host_transform_eligible
    host_for_clean[revert] <- final_host[revert]
  }

  # Phase 10: case policy applied to host, path, and scheme. The record's
  # scheme is the PARSED one; the scheme `protocol_handling` presents is cased
  # the same way and enters clean_url only (ADR 0010, RURL-uxkksgtu).
  cased <- .apply_case_policy_vec(
    host_for_clean, path_final, a$raw_scheme, opts$case_handling
  )
  presented_scheme <- .apply_case_policy_vec(
    NA_character_, NA_character_, a$final_scheme, opts$case_handling
  )$scheme
  # D2 case split: SCHEME lowercasing is standards-required and ALWAYS applied
  # (cased$scheme kept). The host case fold is gated on host_transform_eligible
  # (a non-special opaque host is not lowercased); the path case fold is gated
  # on path_eligible (an opaque path is not folded). Revert the ineligible rows
  # to their pre-case baselines.
  if (general_acceptance) {
    cased$host[!elig$host_transform_eligible] <-
      host_for_clean[!elig$host_transform_eligible]
    cased$path[!elig$path_eligible] <- path_final[!elig$path_eligible]
    # No case fold on a general-routed path either (RURL-kbjzwrkt; see Phase 3).
    cased$path[gp] <- path_final[gp]
  }

  # ADR 0020 D4a: a governed knob value the caller set under "whatwg" that
  # .check_url_standard_conflicts() confined to clean_url. The record above
  # took the governed values; clean_url is built from these instead. Slash
  # collapsing runs on the dot-resolved path (the WHATWG path state removes
  # dot segments first), and index-page and trailing-slash handling then run
  # on the collapsed path, so Phase 3 is re-run for the rows holding a `//`
  # (no other row can change). The case fold runs on the projection exactly
  # as Phase 10 would, with the same eligibility reverts.
  clean_cased <- cased
  clean_cased$scheme <- presented_scheme
  if (length(opts$clean_only) > 0L) {
    clean_path <- path_final
    collapse <- rep(FALSE, length(clean_path))
    if (identical(opts$clean_only$path_normalization, "both")) {
      collapse <- !is.na(a$raw_path) &
        .bytes_detect(a$raw_path, "//", fixed = TRUE)
      if (general_acceptance) {
        collapse <- collapse & elig$path_eligible & !gp
      }
      if (any(collapse)) {
        clean_path[collapse] <- .normalize_path_vec(
          a$raw_path[collapse], opts$path_encoding, opts$path_normalization,
          opts$index_page_handling, opts$trailing_slash_handling,
          path_identity = opts$path_identity, collapse_after_dots = TRUE,
          index_slash_eligible = index_slash_eligible[collapse]
        )
      }
    }
    if (is.null(opts$clean_only$case_handling)) {
      # Only the collapsed rows' paths differ from the record: fold just those.
      if (any(collapse)) {
        clean_cased$path[collapse] <- .apply_case_policy_vec(
          NA_character_, clean_path[collapse], NA_character_,
          opts$case_handling
        )$path
      }
    } else {
      clean_cased <- .apply_case_policy_vec(
        host_for_clean, clean_path, a$final_scheme,
        opts$clean_only$case_handling
      )
      if (general_acceptance) {
        keep_host <- !elig$host_transform_eligible
        clean_cased$host[keep_host] <- host_for_clean[keep_host]
        keep_path <- !elig$path_eligible | gp
        clean_cased$path[keep_path] <- path_final[keep_path]
      }
    }
  }
  # Restore the record from the parsed host on just the rows that moved.
  # Compare the accessor's own output after both policies and presentation.
  if (host_dialled) {
    moved <- which(!is.na(a$final_host) & a$final_host != final_host)
    if (length(moved)) {
      encoded <- .apply_host_encoding_vec(
        a$final_host[moved], opts$host_encoding, is_ip_host[moved],
        opts$url_standard
      )
      cased$host[moved] <- .apply_case_policy_vec(
        encoded, NA_character_, NA_character_, opts$case_handling
      )$host
      if (!is.null(opts$host_component)) {
        .check_host_component(
          cased$host[moved], domain[moved], clean_cased$host[moved],
          final_host[moved], is_ip_host[moved], opts
        )
      }
    }
  }
  # The record's path: the dial-free Phase-3 path, case-folded as Phase 10
  # folds it, with the same eligibility reverts. clean_cased keeps the dialled
  # path above.
  if (path_dialled) {
    cased$path <- .apply_case_policy_vec(
      NA_character_, path_record, NA_character_, opts$case_handling
    )$path
    if (general_acceptance) {
      keep_path <- !elig$path_eligible | gp
      cased$path[keep_path] <- path_record[keep_path]
    }
  }

  # Query filtering: derive the canonical query to append to clean_url per
  # query_handling (default "drop" => "" for every row, i.e. the historical
  # query-free clean_url). Fed from the raw query (Stage A) and the query
  # options only; deliberately EXEMPT from case_handling (query values are
  # case-sensitive -- see .apply_case_policy_vec, which folds scheme/host/path
  # only), so it is computed here and appended AFTER the cased components.
  clean_query <- .filter_query_vec(a$raw_query, opts)
  # D2 "Automatic semantic transforms" (query filter/sort): HTTP(S) only under
  # `general`. Skip the transform for ineligible rows -- pass the raw query
  # through unchanged (NA -> "" to match .filter_query_vec's absent-query shape)
  # rather than applying the filter/sort/drop policy. This is the
  # `transform-skipped-ineligible-scheme` case L5 will surface.
  if (general_acceptance) {
    skip <- !elig$semantic_transform_eligible
    if (any(skip)) {
      rq <- a$raw_query[skip]
      rq[is.na(rq)] <- ""
      clean_query[skip] <- rq
    }
  }

  query_output <- a$raw_query
  fragment_output <- a$raw_fragment
  # RUL-016: default-ness is judged on the PARSED scheme. `a$final_scheme` is
  # already `https` under `protocol_handling = "https"`, which nulled a real
  # `http://host:443` port and resurrected an `http://host:80` one the WHATWG
  # record holds as null. The query encode set is the parsed scheme's too: a
  # `foo:` query gained the special-query `'` escape under "https"
  # (RURL-uxkksgtu).
  port_output <- .apply_port_output_policy_vec(
    a$raw_scheme, a$raw_port, opts$url_standard
  )
  if (.is_whatwg(opts$url_standard)) {
    # WHATWG path state (#4). Only the record needs this pass: clean_cased
    # keeps the readable spelling, "encode" already ran in Phase 3 and
    # "decode" explicitly requests display. Opaque paths already took the
    # distinct C0-control set in the general parser.
    if (opts$path_encoding == "keep") {
      list_path <- if (general_acceptance) pk == "list" else TRUE
      cased$path[list_path] <- .whatwg_path_percent_encode(
        cased$path[list_path]
      )
    }
    query_output <- .whatwg_query_percent_encode(
      query_output, a$raw_scheme
    )
    fragment_output <- .whatwg_fragment_percent_encode(fragment_output)
  }

  # Userinfo identity (RURL-micalqvh, half b): WHATWG's authority state stores
  # the username/password buffers percent-encoded with the userinfo
  # percent-encode set, so under `url_standard = "whatwg"` the PARSED `user` /
  # `password` columns carry that spelling. `a$raw_user` / `a$raw_password` are
  # the source slices and keep the raw spelling untouched (the escape hatch).
  # Under `rfc3986` the columns stay source-preserving.
  #
  # Applied ONLY where the userinfo was actually SPLIT into a username and a
  # password, which is what `a$general_userinfo_split` records. Encoding an
  # UNDIVIDED userinfo would render its structural ":" as "%3A" and misreport
  # it. The rows that stay undivided, and why:
  #   * the RFC 8089 `file:` overlay -- App. E.1's production is
  #     `[ userinfo "@" ]`, undivided, and the appendix warns a password there
  #     is "a serious security exposure".
  #   * an opaque path such as `mailto:a@b.com` has no userinfo at all: it
  #     carries no authority, so the general parser leaves its user NA and the
  #     mask is FALSE (RURL-ezzhzoyf).
  # The general/opaque route USED to be a third exclusion, because it dropped
  # userinfo instead of splitting it. It now splits, so it is encoded here on
  # the same terms as the web route (RURL-ovpguvva).
  user_output <- a$raw_user
  password_output <- a$raw_password
  if (.is_whatwg(opts$url_standard)) {
    split_userinfo <- if (general_acceptance) {
      !gp | a$general_userinfo_split
    } else {
      rep(TRUE, length(a$raw_user))
    }
    split_userinfo <- !is.na(split_userinfo) & split_userinfo
    user_output[split_userinfo] <- .whatwg_userinfo_percent_encode(
      user_output[split_userinfo]
    )
    password_output[split_userinfo] <- .whatwg_userinfo_percent_encode(
      password_output[split_userinfo]
    )
  }

  # Under web acceptance the builder below also renders the `rfc3986` `file:`
  # rows that have no authority (`file:/p`); the general serializer renders
  # them otherwise. The host is NA only without `//`: `file:///p` has the
  # empty one (RFC 3986 section 3.2.2). RFC 8089 section 2 admits the shape
  # with an absolute path only (#37).
  rfc_file_bare <- !general_acceptance & web_ok &
    identical(opts$url_standard, "rfc3986") & !is.na(a$raw_scheme) &
    .ascii_tolower(a$raw_scheme) == "file" & is.na(a$final_host)
  has_local_path <- rfc_file_bare & !is.na(a$raw_path) &
    startsWith(a$raw_path, "/")
  # RFC 3986 section 3.3: without an authority the path cannot start with
  # "//". Dot removal can leave one (`file:/..//p`), so the source path stays,
  # as in the general serializer's branch below.
  names_a_host <- has_local_path & !is.na(clean_cased$path) &
    startsWith(clean_cased$path, "//")
  clean_cased$path[names_a_host] <- a$raw_path[names_a_host]

  # Phase 11: clean URL reconstruction (with the filtered query appended).
  clean_url <- .build_clean_url_vec(
    clean_cased$scheme, clean_cased$host, clean_cased$path,
    opts$trailing_slash_handling,
    query = clean_query, port = a$raw_port, port_handling = opts$port_handling,
    url_standard = opts$url_standard,
    # RUL-016: `strip_default` keys the default-port table off the parsed
    # scheme, not the cased/upgraded one the string is rendered with.
    port_scheme = a$raw_scheme,
    strip_root = index_slash_eligible,
    no_authority = has_local_path
  )
  # Stage A maps empty and absent queries to NA. A skipped query transform on
  # the web route keeps the empty delimiter the parser recorded.
  # The general serializers below read the same query presence state.
  if (general_acceptance) {
    empty <- which(!gp & skip & !is.na(clean_url) &
                     state$query_kind == "empty")
    clean_url[empty] <- paste0(clean_url[empty], "?")
  }
  # ADR 0012 Layer 4b-2 (RURL-qbnelzku): serializer dispatch. Under general the
  # posture-serialized clean_url REPLACES the special/host-present builder for
  # the general-routed rows -- WHATWG (opaque/list, null-vs-empty host, `/.`
  # guard) or RFC generic (source-preserving serializer, handed the path
  # `path_normalization` leaves). web/special rows keep
  # `.build_clean_url_vec` verbatim; under "web" `gp` is empty (passthrough).
  if (general_acceptance && any(gp)) {
    # An http(s) row the general route serializes (an RFC hostless `http:`)
    # may have its scheme stripped. The serializers cannot take an NA scheme
    # (they rendered it as the text "NA:"), so they get the parsed scheme and
    # its `scheme:` prefix comes off afterwards (RURL-uxkksgtu). "strip" never
    # drops a non-web scheme, so only http(s) rows reach this.
    gp_scheme <- clean_cased$scheme[gp]
    scheme_dropped <- is.na(gp_scheme) & !is.na(cased$scheme[gp])
    gp_scheme[scheme_dropped] <- cased$scheme[gp][scheme_dropped]
    # The general parser's own components. `raw_query` is NA for an empty query
    # too, and the serializers take the port as spelled.
    gp_host <- a$final_host[gp]
    gp_path <- a$raw_path[gp]
    gp_query <- a$raw_query[gp]
    gp_query_kind <- state$query_kind[gp]
    gp_query[gp_query_kind == "empty"] <- ""
    gp_port <- state$port[gp]
    if (.is_whatwg(opts$url_standard)) {
      # The WHATWG path state removes `.` and `..` segments (and their `%2e`
      # spellings) from every list path while parsing; an opaque path is
      # exempt. `gp_path` is the source path, so the serializer was handed
      # the dots the `path` column had already dropped: `foo:/a/../b` cleaned
      # to itself beside path `/b` (RURL-lzsjlxgu). Run the WHATWG dot step,
      # and only that step, whatever `path_normalization` a caller passed over
      # a profile, as serialize_url() does: slash collapsing and the other
      # Stage-B path dials are hierarchical transforms ADR 0012 D2 keeps off a
      # non-special path.
      whatwg_path <- gp_path
      list_path <- !is.na(state$path_kind[gp]) &
        state$path_kind[gp] != "opaque"
      if (any(list_path)) {
        whatwg_path[list_path] <- .normalize_path_vec(
          whatwg_path[list_path], "keep", "dot_segments", "keep", "none",
          path_identity = ".whatwg_preserve"
        )
      }
      clean_url[gp] <- .serialize_whatwg_vec(
        scheme = gp_scheme, host = gp_host,
        host_kind = state$host_kind[gp],
        authority_delimiter_present =
          state$authority_delimiter_present[gp],
        path = whatwg_path,
        path_kind = state$path_kind[gp], query = gp_query,
        query_kind = gp_query_kind, port = gp_port,
        port_handling = opts$port_handling,
        port_scheme = a$raw_scheme[gp],
        # WHATWG routes only non-special schemes here (ADR 0012 D2).
        trailing_slash_handling = "none"
      )
    } else {
      # `path_normalization` governs this path too (RURL-rwlrcvnh, owner
      # ruling 2026-10-11). The direct `rfc3986` bundle normalizes, so its
      # clean_url carries the path its `path` column carries: the bundle's
      # section 6.2.2.2 identity step, then section 5.2.4 dot removal, which
      # has no rootless exemption (`foo:a/../b` -> `foo:/b`). `rfc-syntax`
      # sets "none" and keeps the source. Only the dot step runs, as on the
      # whatwg arm: slash collapsing and the other Stage-B path dials stay off
      # a non-special path (ADR 0012 D2). Where the result would start with
      # "//" on a row with no authority, the source path stays: section 3.3
      # forbids that path, RFC 3986 has no `/.` escape, and `foo://p` would
      # name a host.
      rfc_path <- gp_path
      if (any(unresolved)) {
        rfc_path[unresolved[gp]] <- ref_path
      }
      if (opts$path_normalization %in% c("dot_segments", "both")) {
        has_path <- !unresolved[gp] & !is.na(rfc_path) & nzchar(rfc_path)
        dotless <- rfc_path
        # With no identity step (`rfc-syntax` plus an explicit dial, path
        # identity "none"), the dot step runs alone.
        dotless[has_path] <- .normalize_path_vec(
          rfc_path[has_path], "keep", "dot_segments", "keep", "none",
          path_identity = opts$path_identity
        )
        adp <- state$authority_delimiter_present[gp]
        hostless <- is.na(adp) | !adp
        names_a_host <- hostless & has_path & startsWith(dotless, "//")
        dotless[names_a_host] <- rfc_path[names_a_host]
        rfc_path <- dotless
      }
      # Hostless HTTP(S) still follows query_handling. A bare "?" survives
      # non-drop modes, but filtering out the last parameter removes it.
      rfc_query <- gp_query
      rfc_kind <- gp_query_kind
      apply_query <- elig$semantic_transform_eligible[gp]
      rfc_query[apply_query] <- clean_query[gp][apply_query]
      removed <- !nzchar(rfc_query) &
        (rfc_kind == "present" | opts$query_handling == "drop")
      rfc_kind[apply_query & removed] <- "absent"
      clean_url[gp] <- .serialize_rfc_generic_vec(
        scheme = gp_scheme, host = gp_host,
        host_kind = state$host_kind[gp],
        authority_delimiter_present =
          state$authority_delimiter_present[gp],
        path = rfc_path,
        rfc_path_form = state$rfc_path_form[gp], query = rfc_query,
        query_kind = rfc_kind, port = gp_port,
        port_handling = opts$port_handling,
        port_scheme = a$raw_scheme[gp]
      )
    }
    if (any(scheme_dropped)) {
      gp_url <- clean_url[gp]
      drop <- scheme_dropped & !is.na(gp_url)
      gp_url[drop] <- substring(
        gp_url[drop], nchar(gp_scheme[drop], type = "bytes") + 2L,
        .Machine$integer.max
      )
      # RFC 3986 sec 4.2: a relative reference whose first path segment holds
      # a ":" reads as a scheme (`http:javascript:alert(1)` would present as
      # `javascript:alert(1)`), so it takes the section's "./" prefix.
      colon_seg <- drop
      colon_seg[drop] <- .bytes_detect(gp_url[drop], "^[^/?#]*:")
      gp_url[colon_seg] <- sprintf("./%s", gp_url[colon_seg])
      clean_url[gp] <- gp_url
    }
  }

  # Phase 12: the three independent verdict layers (R/verdicts.R), then the
  # legacy parse_status as their projection pi. Use the parsed host even
  # when cleaning strips it to an empty string. The layers are
  # carried out of Stage B on an attribute so `get_parse_verdicts()` reads the
  # SAME derivation the status came from; the public parse frame is untouched
  # (ADR 0006 -- companion helpers never widen it).
  verdicts <- .derive_verdict_layers_vec(
    web_ok = web_ok,
    final_host = a$final_host,
    is_ip_host = is_ip_host,
    tld = tld,
    domain = domain,
    protocol_handling = opts$protocol_handling,
    # The PARSED scheme (RURL-uxkksgtu): `file:`'s optional host and the
    # ftp: admission are facts about the input, not about its presentation.
    final_scheme = a$raw_scheme,
    looks_like_protocol = a$looks_like_protocol,
    original_has_allowed_scheme = a$original_has_allowed_scheme,
    looks_like_host_port = a$looks_like_host_port,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling,
    rfc3986_path_rootless = a$rfc3986_path_rootless,
    scheme_acceptance = opts$scheme_acceptance,
    is_general = if (general_acceptance) gp else NULL,
    # D5 scheme-less userinfo used to overwrite the FINISHED status below,
    # which made `.derive_parse_status_vec()` not actually the locus that
    # decided the status. It is an L2 policy note, so it is an input to the
    # layers and reaches the status only through pi (RURL-pnprjiis).
    scheme_less_userinfo = a$scheme_less_userinfo,
    file_without_path = rfc_file_bare & !has_local_path
  )
  parse_status <- .project_parse_status_vec(verdicts)

  # A failed parse has no canonical spelling to emit. Most error rows already
  # arrive here with clean_url = NA because their components are unbuildable,
  # but an RFC-normalized hostless `file:.` has an empty path and otherwise
  # assembles as `file://`. Apply the invariant after the verdict projection so
  # every serializer route is covered at one seam (RURL-pjqchuqs).
  clean_url[parse_status == "error"] <- NA_character_

  # RFC 3986 sections 6.2.2.1-2 reserve hex folding and unreserved decoding
  # for normalization. Only rfc-syntax permits keeping host case.
  # Leave the cleaning projection and explicit renderings alone.
  if (identical(opts$url_standard, "rfc3986") &&
        opts$case_handling == "keep" && opts$host_encoding == "keep") {
    escaped <- web_ok & !is.na(a$escaped_host)
    cased$host[escaped] <- a$escaped_host[escaped]
    # Only reg-name admits triplets, even if decoding gives a dotted quad
    # (RFC 3986 section 3.2.2).
    is_ip_host[escaped] <- FALSE
  }

  # Phase 13: assemble the 14 typed columns.
  result <- .assemble_parse_result_vec(
    original_url = original_url,
    scheme_output = cased$scheme,
    host_output = cased$host,
    port = port_output,
    path_output = cased$path,
    raw_query = query_output,
    fragment = fragment_output,
    user = user_output,
    password = password_output,
    domain = domain,
    tld = tld,
    # Encoding-independent identity spellings (RURL-owrdsivt): surfaced straight
    # from Stage A's cached both-spelling decomposition, unaffected by
    # host_encoding (which only selects `domain`/`tld` above).
    domain_ascii = a$domain_ascii,
    domain_unicode = a$domain_unicode,
    tld_ascii = a$tld_ascii,
    tld_unicode = a$tld_unicode,
    is_ip_host = is_ip_host,
    clean_url = clean_url,
    parse_status = parse_status,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling
  )

  # D5: scheme-less userinfo (user@example.com). host/domain/tld/user still
  # resolve, but rurl refuses to fabricate a canonical clean_url from an
  # ambiguous, email-shaped, scheme-less string: NA clean_url. The accompanying
  # `warning-userinfo` status is no longer stamped here -- it is the L2
  # `warn-userinfo` verdict, projected by pi in Phase 12 above.
  slu <- a$scheme_less_userinfo & web_ok
  if (any(slu)) {
    result$clean_url[slu] <- NA_character_
  }

  # credential_handling (RUL-001, ADR 0017 row 12): the clean surface always
  # drops userinfo; under "reject" a row whose parsed authority carried ANY
  # userinfo delimiter -- `user@`, `user:pw@`, a bare `@`, `:@`, a repeated
  # `@` -- gets NA instead of a silently collapsed URL (RFC 3986 sec 3.2.1,
  # sec 7.5, sec 7.6). Only `clean_url` moves: the components, the verdicts
  # and the diagnostics read the same Stage-A facts as before, and the identity
  # surfaces (serialize_url / get_url_key) never pass through here.
  if (identical(opts$credential_handling, "reject")) {
    rej <- a$authority_userinfo & web_ok
    if (any(rej)) {
      result$clean_url[rej] <- NA_character_
    }
  }

  # Output-side encoding contract: declare the returned character columns UTF-8.
  out <- .mark_result_utf8(result)
  attr(out, "verdicts") <- verdicts
  out
}

# Internal implementation of safe_parse_url (not memoized)
# Arguments are already validated by the memoizing wrapper
._safe_parse_url_impl <- function(url,
                                  protocol_handling,
                                  www_handling,
                                  tld_source,
                                  case_handling,
                                  trailing_slash_handling,
                                  index_page_handling,
                                  path_normalization,
                                  scheme_relative_handling,
                                  subdomain_levels_to_keep,
                                  host_encoding = "keep",
                                  path_encoding = "keep",
                                  url_standard = "whatwg",
                                  engine = NULL) {
  original_input_url <- url

  # host_encoding/path_encoding are already validated upstream by
  # .parse_options(); no re-validation here.

  # Phase 1: scheme detection and input preparation for the web parse
  prep <- .prepare_url_for_parse(
    url, protocol_handling, scheme_relative_handling
  )
  if (is.null(prep)) {
    return(NULL)
  }

  # Phase 2: run the web parse, then pull out raw components
  parsed_web <- .parse_web_url_one(
    prep$url_to_parse,
    last_at_userinfo = .is_whatwg(url_standard),
    host_pct = .web_host_pct_policy(url_standard),
    pqf_bytes = .web_pqf_policy(url_standard),
    host_charset = .web_host_charset_policy(url_standard),
    host_ipv4 = .web_host_ipv4_policy(url_standard),
    empty_path = .web_empty_path_policy(url_standard),
    host_pct_octets = .web_host_pct_octets_policy(url_standard),
    port_range = .web_port_range_policy(url_standard),
    pqf_source = .web_pqf_source_policy(url_standard),
    ip_future = .web_ipvfuture_policy(url_standard)
  )
  if (is.null(parsed_web)) {
    return(NULL)
  }
  raw <- .extract_raw_components(
    parsed_web, prep$url_to_parse, .web_pqf_policy(url_standard)
  )
  raw_host <- .mark_host_utf8(raw$host)
  raw_query <- raw$query

  # Phase 3: path normalization (decode, slashes/dots, index, trailing, encode)
  path_final <- .normalize_path(
    raw$path,
    path_encoding = path_encoding,
    path_normalization = path_normalization,
    index_page_handling = index_page_handling,
    trailing_slash_handling = trailing_slash_handling
  )

  # Phase 4: the scheme clean_url presents, per protocol policy (ADR 0010;
  # presentation only, RURL-uxkksgtu)
  final_scheme <- .derive_final_scheme(
    # This engine is web-route only, so the prefix flag is the inferred one.
    protocol_handling, prep$looks_like_protocol, prep$add_http, raw$scheme
  )

  # Phase 5: IP host detection
  is_ip_host <- .detect_ip_host(raw_host)

  # Phase 7: registered-domain and TLD derivation. `domain`/`tld` follow
  # host_encoding (a rendering choice); the two fixed spellings (idna/unicode)
  # are also derived so the encoding-independent identity columns
  # (domain_ascii/domain_unicode/tld_ascii/tld_unicode, RURL-owrdsivt) can be
  # emitted -- mirroring Stage A's both-spelling derivation. Under `whatwg`,
  # "keep" is the ASCII host the host parser records (RUL-034), so its
  # domain/tld take the "idna" spelling, as Stage B selects.
  domain_encoding <- if (host_encoding == "keep" && .is_whatwg(url_standard)) {
    "idna"
  } else {
    host_encoding
  }
  domain_tld <- .derive_domain_tld(
    raw_host, is_ip_host, tld_source, domain_encoding, engine
  )
  domain <- domain_tld$domain
  tld <- domain_tld$tld
  dt_ascii <- .derive_domain_tld(
    raw_host, is_ip_host, tld_source, "idna", engine
  )
  dt_unicode <- .derive_domain_tld(
    raw_host, is_ip_host, tld_source, "unicode", engine
  )

  # Phases 6 and 8 affect only the host used for clean_url.
  final_host <- .clean_host_vec(
    raw_host, domain, is_ip_host, www_handling, subdomain_levels_to_keep,
    tld_source, engine, url_standard
  )

  # Phase 9: host encoding (idna / unicode)
  host_for_clean <- .apply_host_encoding(
    final_host, host_encoding, is_ip_host, url_standard
  )

  # Phase 10: case policy applied to host, path, and scheme. The record keeps
  # the PARSED scheme; the presented one enters clean_url only.
  cased <- .apply_case_policy(
    host_for_clean, path_final, raw$scheme, case_handling
  )
  host_output <- .apply_case_policy(
    .apply_host_encoding(raw_host, host_encoding, is_ip_host, url_standard),
    NA_character_, NA_character_, case_handling
  )$host
  scheme_output <- cased$scheme
  presented_scheme <- .apply_case_policy(
    NA_character_, NA_character_, final_scheme, case_handling
  )$scheme
  # The record's path takes neither index-page nor trailing-slash handling;
  # they shape clean_url only (ADR 0017 D2 rows 5-6, RURL-sudxboym).
  path_output <- .apply_case_policy(
    NA_character_,
    .normalize_path(
      raw$path,
      path_encoding = path_encoding,
      path_normalization = path_normalization,
      index_page_handling = "keep",
      trailing_slash_handling = "none"
    ),
    NA_character_, case_handling
  )$path

  # Phase 11: clean URL reconstruction
  clean_url <- .build_clean_url(
    presented_scheme, cased$host, cased$path, trailing_slash_handling
  )

  # Phase 12: parse-status assignment
  parse_status <- .derive_parse_status(
    parsed_web = parsed_web,
    final_host = raw_host,
    is_ip_host = is_ip_host,
    tld = tld,
    domain = domain,
    protocol_handling = protocol_handling,
    final_scheme = raw$scheme,
    looks_like_protocol = prep$looks_like_protocol,
    original_has_allowed_scheme = prep$original_has_allowed_scheme,
    looks_like_host_port = prep$looks_like_host_port,
    is_scheme_relative = prep$is_scheme_relative,
    scheme_relative_handling = scheme_relative_handling,
    # D5 scheme-less userinfo is an L2 policy NOTE, so it is an input to the
    # layers and reaches the status only through pi -- never stamped over the
    # finished status here. Mirrors the vector engine (RURL-pnprjiis).
    scheme_less_userinfo = prep$scheme_less_userinfo
  )

  # D5: scheme-less userinfo (user@example.com) -- suppress the fabricated
  # clean_url (host/domain/tld/user still resolve). The accompanying
  # `warning-userinfo` status is NOT set here; it is the L2 `warn-userinfo`
  # verdict, projected by pi in Phase 12 above. Gated on a successful web parse
  # exactly as the vector engine gates it.
  if (isTRUE(prep$scheme_less_userinfo) && !is.null(parsed_web)) {
    clean_url <- NA_character_
  }

  # Phase 13: assemble the typed result list, then declare the returned
  # character fields UTF-8 (the output-side encoding contract).
  .mark_result_utf8(.assemble_parse_result(
    original_input_url = original_input_url,
    scheme_output = scheme_output,
    host_output = host_output,
    parsed_web = parsed_web,
    path_output = path_output,
    raw_query = raw_query,
    domain = domain,
    tld = tld,
    domain_ascii = dt_ascii$domain,
    domain_unicode = dt_unicode$domain,
    tld_ascii = dt_ascii$tld,
    tld_unicode = dt_unicode$tld,
    is_ip_host = is_ip_host,
    clean_url = clean_url,
    parse_status = parse_status,
    is_scheme_relative = prep$is_scheme_relative,
    scheme_relative_handling = scheme_relative_handling
  ))
}
