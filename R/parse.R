# URL parsing: public parse functions and the two-stage engine.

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
#'   no longer holds the input's scheme and host case. The profiles
#'   `"whatwg"`, `"browser"` and `"seo"` select that standard and follow the
#'   same rule. Under `"rfc3986"` only `"lower_host"` is accepted.
#'   `profile = "rfc-syntax"` takes any value.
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
#'   the parse removed. The profiles `"whatwg"`, `"browser"` and `"seo"` select
#'   that standard and follow the same rule. Under `"rfc3986"` only
#'   `"dot_segments"` is accepted.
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
#'   A profile is shorthand for its settings, so an explicit `case_handling` or
#'   `path_normalization` is checked against its standard as in a call without
#'   a profile; only `"rfc-syntax"` takes any value of the two.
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
  opts <- do.call(
    .parse_options, .caller_args(environment(), ready = .check_one_url(url))
  )
  ._safe_parse_url_scalar(url, opts)
}

# Enforce scalar input to keep behavior explicit and predictable.
.check_one_url <- function(url) {
  if (length(url) != 1) {
    stop(
      "safe_parse_url() expects a single URL. Use safe_parse_urls() for",
      " vectors.",
      call. = FALSE
    )
  }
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
  opts <- do.call(.parse_options, .caller_args(environment()))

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
# (byte-identical to the historical scalar output).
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
# named by .spu_result_fields (canonical order) plus three attributes:
# `null_row`, the rows the scalar pipeline would have returned NULL for, the
# row fact `semantic_transform_eligible`, and the recorded `parse_state`, which
# tells an empty query or fragment from an absent one.
#
# `with_clean_url = FALSE` leaves the `clean_url` column out, for the callers
# that return something else (ADR 0003, amendment for #39). Their results have
# no such column to read by mistake.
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
# the serializer record (`.fsss_record_vec()`) and the diagnostics
# (`._url_metadata_vec()`) read the same rows through it.
._parse_urls_cached <- function(parse_input, opts, with_clean_url = TRUE) {
  rows <- ._stage_a_rows_cached(parse_input, opts)
  uniq <- rows$uniq
  null_uniq <- rows$columns$null_row

  # Stage B: derive the 14 presented columns from the unique Stage A rows plus
  # the presentation options. Runs on every call (never cached); web_ok is the
  # complement of the null rows.
  cols_uniq <- ._parse_stage_b_vec(
    rows$columns, uniq, !null_uniq, opts, with_clean_url
  )
  # The layered verdicts ride out of Stage B on an attribute (never a column --
  # ADR 0006). They are deliberately NOT reset for null rows below: a null row's
  # verdicts are already the correct ones (L1 `fail`, or L2 `rejected-scheme`
  # for a row the web admission gate demoted), and that pair is exactly what
  # `get_parse_verdicts()` exists to tell apart.
  verdicts_uniq <- attr(cols_uniq, "verdicts")
  eligible_uniq <- attr(cols_uniq, "semantic_transform_eligible")

  # Null rows collapse to the all-default "error" row (original_url is left as
  # the unique input and restored per row by the caller). This matches the tail
  # of the previous single-stage engine.
  if (any(null_uniq)) {
    for (f in .spu_result_fields) {
      if (f$name == "original_url" || is.null(cols_uniq[[f$name]])) {
        next
      }
      cols_uniq[[f$name]][null_uniq] <- f$default
    }
  }

  # Expand the unique rows back to every input position.
  pos <- rows$pos
  cols <- lapply(cols_uniq, function(col) col[pos])
  attr(cols, "null_row") <- null_uniq[pos]
  attr(cols, "verdicts") <- lapply(verdicts_uniq, function(col) col[pos])
  attr(cols, "semantic_transform_eligible") <- eligible_uniq[pos]
  attr(cols, "parse_state") <- rows$columns$parse_state[pos]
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
        .shared_cells(
          a_uniq[[nm]][store_idx],
          ascii = nm %in% c("parse_state", "route", "refusal")
        )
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
# resolve_url() copied only the latin1 half, and check_schemes() scanned the raw
# string. A bytes row then threw out of the whole call at every entry point but
# the parse, and resolve_url() read an invalid-UTF-8 row by the session locale.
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
# format_url() and the key), the key state, and every export that reads the
# string itself before or beside those (resolve_url(),
# get_mailto_recipients()). A wrapper that only forwards the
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

# What the cache records of a part's spelling (#44): `written`, only where it is
# not `parsed` already, which is a column of its own, and only on the rows in
# `ok`. Most URLs spell most parts as they parse, and an NA costs the cache
# nothing (`.shared_cells()`). `.as_spelled()` puts the two back together.
.spelling_to_record <- function(written, parsed, ok) {
  same <- is.na(written) | (!is.na(parsed) & written == parsed)
  written[same | !ok] <- NA_character_
  written
}

.as_spelled <- function(recorded, parsed) {
  own <- which(!is.na(recorded))
  parsed[own] <- recorded[own]
  parsed
}

# The undivided userinfo the user and password columns give, NA where the
# authority had no "@". The columns hold NA for an empty part, so `u:@` reads
# as `u` here and `:@` as "".
.joined_userinfo <- function(has_userinfo, user, password) {
  out <- user
  out[is.na(user)] <- ""
  split <- which(!is.na(password))
  out[split] <- paste0(out[split], ":", password[split])
  out[!has_userinfo] <- NA_character_
  out
}

# Stage A (vector): the option-INDEPENDENT parse core (RURL-dkwrebdt). Runs the
# expensive, presentation-independent phases -- the routing and the parse (1 and
# 2, behind `.read_components()` in R/route.R), final-scheme policy
# (4), IP detection (5), the standard host model (5b), and the
# registered-domain / TLD derivation (7) computed in BOTH the ascii and unicode
# spellings so host_encoding stays a Stage-B choice. Returns the Stage A columns
# named by .spu_stage_a_fields plus a `null_row` attribute (a refusal or a parse
# failure). Its output for a given URL depends only
# on the options in .parse_cache_keys(), so it is memoized once
# and reused across every presentation profile.
._parse_stage_a_vec <- function(urls, opts) {
  # Phases 1 and 2: each row's route or refusal, and the components its parser
  # read (R/route.R). Callers map non-character input to NA before the engine;
  # the empty string is a reference (RFC 3986 section 4.2).
  row <- .without_failed_general(.read_components(urls, opts))
  null_row <- !row$parsed
  general_route <- .is(row$route, "general")
  web_ok <- row$parsed & .is(row$route, "web")
  raw_scheme <- row$scheme

  # The one point at which the host's encoding is declared for all downstream
  # consumers (`pslr`, `punycoder::host_normalize()`), whichever parser read it.
  raw_host <- .mark_host_utf8(row$host)
  # `host-charset-shimmed` (ADR 0006, ADR 0013): TRUE where a WHATWG parse gave
  # a host carrying one of the 15 `.WEB_HOST_GAP_BYTES` code points
  # (R/parse-web.R). It describes the resulting host, so it covers both
  # spellings: `%60` decodes to "`" and reads like a literal one.
  host_charset_shimmed <- rep(FALSE, length(urls))
  if (.is_whatwg(opts$url_standard)) {
    host_charset_shimmed[web_ok] <- vapply(raw_host[web_ok], function(h) {
      !is.na(h) && any(.web_bytes(h) %in% .WEB_HOST_GAP_BYTES)
    }, NA, USE.NAMES = FALSE)
  }

  # Phase 4: the scheme clean_url presents, per protocol policy. It is
  # presentation only (ADR 0010, RURL-uxkksgtu): the record, the verdicts and
  # every parse-path classifier read `raw_scheme`, the scheme the parse settled
  # on (the serializer runs with protocol_handling = "keep").
  # Only a web row can carry an inferred scheme; the other parsers read the
  # source without the `http://` (RURL-ndwnalfe).
  final_scheme <- .derive_final_scheme_vec(
    opts$protocol_handling, row$looks_like_protocol, row$scheme_inferred,
    raw_scheme
  )
  # Phase 5: IP host detection (on the parsed host, which may be a coerced
  # IPv4).
  is_ip_host <- .detect_ip_host_vec(raw_host)
  # WHATWG §3.5: an opaque host never goes through the IPv4 parser,
  # even when its spelling is dotted decimal. Bracketed IPv6 is separate.
  is_ip_host[.is(row$host_form, "opaque")] <- FALSE
  is_ip_pre_model <- is_ip_host

  # Phase 5b: url_standard host IPv4/reg-name model (RURL-luwvkwhd). It
  # restores the RFC reg-name spelling (or keeps the parser's WHATWG coercion)
  # and marks WHATWG-fatal numeric hosts, which are folded into the null-row
  # set so they present as parse errors.
  model <- .apply_host_standard_model_vec(
    row$input_host, raw_host, is_ip_host, opts$url_standard,
    row$is_ipv4_attempt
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

  # The state the owning parser knew (`.pack_parse_state()`). The web parser and
  # the WHATWG `file:` one leave the host's kind to the host as the model
  # settled it.
  host_kind <- .host_kind(model_host)
  host_kind[general_route] <- row$host_kind[general_route]
  parse_state <- .pack_parse_state(
    !null_row, general_route, row$query_kind, row$fragment_kind,
    if (.is_whatwg(opts$url_standard)) row$path_kind else row$rfc_path_form,
    host_kind, row$authority_delimiter_present,
    port = row$port_token, raw_port = row$port
  )

  # The parts as the source SPELLED them, read off the parser that owned the row
  # (#44). RFC 3986 section 6.2.2 makes case folding and the decoding of
  # unreserved triplets normalizations, which `serialize_url(form = "source")`
  # must not apply (RUL-007, RURL-xkhbhaje). Where inference supplied the
  # `http://`, the written "scheme" is a host (`H.com:80`). The WHATWG record
  # has no other host than the parsed one, and the general parser keeps the
  # spelling of an RFC host itself.
  parsed <- !null_row
  source_scheme <- .spelling_to_record(
    row$written_scheme, raw_scheme, parsed & !row$scheme_inferred
  )
  source_host <- .spelling_to_record(
    row$host_token, model_host, parsed & !.is_whatwg(opts$url_standard)
  )
  source_userinfo <- .spelling_to_record(
    row$userinfo,
    .joined_userinfo(row$has_userinfo, row$user, row$password), parsed
  )

  cols <- list(
    final_scheme = final_scheme,
    source_scheme = source_scheme,
    raw_scheme = raw_scheme,
    final_host = model_host,
    source_host = source_host,
    is_ip_host = is_ip_host,
    raw_path = row$path,
    raw_query = row$query,
    raw_fragment = row$fragment,
    raw_user = row$user,
    raw_password = row$password,
    source_userinfo = source_userinfo,
    general_userinfo_split = row$userinfo_split,
    authority_userinfo = row$has_userinfo,
    parse_state = parse_state,
    raw_port = row$port,
    domain_ascii = dt_ascii$domain,
    domain_unicode = dt_unicode$domain,
    tld_ascii = dt_ascii$tld,
    tld_unicode = dt_unicode$tld,
    host_is_ace = host_is_ace,
    route = row$route,
    refusal = row$refusal,
    looks_like_protocol = row$looks_like_protocol,
    is_scheme_relative = row$is_scheme_relative,
    looks_like_host_port = row$looks_like_host_port,
    scheme_inferred = row$scheme_inferred,
    scheme_less_userinfo = row$scheme_less_userinfo,
    # With `route`, the facts only the diagnostics read (#40).
    input_host = row$input_host,
    backslash_rewritten = row$backslash_rewritten,
    control_char_stripped = row$control_char_stripped,
    leading_trailing_stripped = row$leading_trailing_stripped,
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
# validated presentation options. It builds two siblings from Stage A's columns
# and the row facts: the parsed columns (below) and the clean URL
# (R/clean-url.R). Neither sees a value the other rendered, so an option meant
# for one cannot leak into the other. Both start from the same rendered host and
# path, which hold no cleaning option either (`.rendered_parts_vec()`). The
# clean URL cannot be built from the
# finished columns either: `http://a.com/café` has path `/caf%C3%A9`, and
# its clean URL keeps the readable spelling (#4, ADR 0011).
# Returns the columns named by .spu_result_fields, without `clean_url` where
# the caller did not ask for it (null-row error defaults are applied by the
# caller). Every option EXCLUDED from the cache key is
# consumed here, so switching presentation profiles re-runs only this cheap
# stage.
._parse_stage_b_vec <- function(a, original_url, web_ok, opts,
                                with_clean_url = TRUE) {
  facts <- .row_facts_vec(a, web_ok, opts)
  spelled <- .spelled_domain_tld_vec(a, opts)
  a <- c(a, .rendered_parts_vec(a, facts, opts))
  columns <- .parsed_columns_vec(a, facts, opts)
  .check_host_cleaning(columns$host, a, facts, spelled$domain, web_ok, opts)
  columns <- .with_host_as_spelled(columns, a, web_ok, opts)

  # Phase 12: the three independent verdict layers (R/verdicts.R), then the
  # legacy parse_status as their projection pi. Use the parsed host even
  # when cleaning strips it to an empty string. The layers are
  # carried out of Stage B on an attribute so `get_parse_verdicts()` reads the
  # SAME derivation the status came from; the public parse frame is untouched
  # (ADR 0006 -- companion helpers never widen it).
  general_acceptance <- identical(opts$scheme_acceptance, "general")
  verdicts <- .derive_verdict_layers_vec(
    web_ok = web_ok,
    final_host = a$final_host,
    is_ip_host = a$is_ip_host,
    tld = spelled$tld,
    domain = spelled$domain,
    protocol_handling = opts$protocol_handling,
    # The PARSED scheme (RURL-uxkksgtu): `file:`'s optional host and the
    # ftp: admission are facts about the input, not about its presentation.
    final_scheme = a$raw_scheme,
    refusal = a$refusal,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling,
    scheme_acceptance = opts$scheme_acceptance,
    is_general = if (general_acceptance) facts$route != "web" else NULL,
    # D5 scheme-less userinfo used to overwrite the FINISHED status below,
    # which made the verdict layers not actually the locus that decided the
    # status. It is an L2 policy note, so it is an input to the
    # layers and reaches the status only through pi (RURL-pnprjiis).
    scheme_less_userinfo = a$scheme_less_userinfo,
    file_without_path = facts$rfc_file_bare & !facts$rfc_file_local
  )
  parse_status <- .project_parse_status_vec(verdicts)

  # Phase 13: assemble the 14 typed columns.
  result <- .assemble_parse_result_vec(
    original_url = original_url,
    scheme_output = columns$scheme,
    host_output = columns$host,
    port = columns$port,
    path_output = columns$path,
    raw_query = columns$query,
    fragment = columns$fragment,
    user = columns$user,
    password = columns$password,
    domain = spelled$domain,
    tld = spelled$tld,
    # Encoding-independent identity spellings (RURL-owrdsivt): surfaced straight
    # from Stage A's cached both-spelling decomposition, unaffected by
    # host_encoding (which only selects `domain`/`tld` above).
    domain_ascii = a$domain_ascii,
    domain_unicode = a$domain_unicode,
    tld_ascii = a$tld_ascii,
    tld_unicode = a$tld_unicode,
    is_ip_host = columns$is_ip_host,
    clean_url = if (with_clean_url) {
      .clean_url_vec(a, facts, spelled$domain, parse_status, opts)
    },
    parse_status = parse_status,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling
  )

  # Output-side encoding contract: declare the returned character columns UTF-8.
  out <- .mark_result_utf8(result[!vapply(result, is.null, NA)])
  attr(out, "verdicts") <- verdicts
  # The row fact that says which queries the clean URL filters, for the preview
  # of that filter (query_param_summary()).
  attr(out, "semantic_transform_eligible") <- facts$semantic_transform_eligible
  out
}

# The domain and TLD in the spelling `host_encoding` asks for, taken from Stage
# A's two: idna -> ascii, unicode -> unicode, keep -> ascii for ACE (xn--) hosts
# else unicode. Under `whatwg`, keep is the ASCII host the host parser records
# (RUL-034), so domain/tld are ascii too and agree with the host. Whether they
# are absent, which the parse status reads, does not depend on the choice.
.spelled_domain_tld_vec <- function(a, opts) {
  encoding <- opts$host_encoding
  if (encoding == "keep" && .is_whatwg(opts$url_standard)) {
    encoding <- "idna"
  }
  use_ascii <- switch(encoding,
    idna = rep(TRUE, length(a$host_is_ace)),
    unicode = rep(FALSE, length(a$host_is_ace)),
    a$host_is_ace
  )
  list(
    domain = ifelse(use_ascii, a$domain_ascii, a$domain_unicode),
    tld = ifelse(use_ascii, a$tld_ascii, a$tld_unicode)
  )
}

# The two costly renderings both siblings need, done once: the host with its
# encoding and case, and the web rows' path with its dot segments resolved and
# its encoding, before any case fold. No cleaning option is read, so a caller
# that sets none has its clean URL's host and path here.
.rendered_parts_vec <- function(a, facts, opts) {
  # RFC 3986 section 5.2 resolves references before removing dots, so an
  # unresolved path stays out of every dot pass.
  source <- a$raw_path
  source[facts$route == "reference"] <- NA_character_
  list(
    rendered_host = .render_host_vec(
      a$final_host, a$is_ip_host, facts$host_transform_eligible,
      opts$case_handling, opts
    ),
    rendered_path = .normalize_path_vec(
      source, opts$path_encoding, opts$path_normalization, "keep", "none",
      path_identity = opts$path_identity
    )
  )
}

# The parsed columns (GLOSSARY.md) that Stage B renders: the input's own
# components under the selected standard. No cleaning option is read here, so
# none can change one. The scheme is the PARSED one, whatever
# `protocol_handling` presents (ADR 0010, RURL-uxkksgtu), and scheme
# lowercasing is standards-required, so no row is exempt from it.
.parsed_columns_vec <- function(a, facts, opts) {
  query <- a$raw_query
  fragment <- a$raw_fragment
  if (.is_whatwg(opts$url_standard)) {
    # The encode set is the parsed scheme's: a `foo:` query gained the
    # special-query `'` escape under `protocol_handling = "https"`.
    query <- .whatwg_query_percent_encode(query, a$raw_scheme)
    fragment <- .whatwg_fragment_percent_encode(fragment)
  }
  c(
    list(
      scheme = .apply_case_policy_vec(
        NA_character_, NA_character_, a$raw_scheme, opts$case_handling
      )$scheme,
      host = a$rendered_host,
      is_ip_host = a$is_ip_host,
      # RUL-016: default-ness is judged on the PARSED scheme too.
      # `a$final_scheme` is already `https` under `protocol_handling =
      # "https"`, which nulled a real `http://host:443` port and resurrected
      # an `http://host:80` one the WHATWG record holds as null.
      port = .apply_port_output_policy_vec(
        a$raw_scheme, a$raw_port, opts$url_standard
      ),
      path = .parsed_path_vec(a, facts, opts),
      query = query,
      fragment = fragment
    ),
    .parsed_userinfo_vec(a, facts, opts)
  )
}

# The `path` column: the input's path under the selected standard. Index-page
# and trailing-slash handling never reach it: the WHATWG path state keeps the
# segments, and RFC 3986 section 6.2.3 makes `/dir` and `/dir/` different paths
# (RURL-sudxboym; ADR 0017 D2 rows 5-6).
#
# ADR 0012 D2 decides which rows a step may touch. An opaque path takes no
# hierarchical transform. A general row's path takes the identity and dot steps
# `path_normalization` asks for and nothing else (RURL-kbjzwrkt): no slash
# collapsing and no case fold, which its own clean_url would not show either.
.parsed_path_vec <- function(a, facts, opts) {
  general <- facts$route == "general"
  reference <- facts$route == "reference"
  path <- a$rendered_path
  general_norm <- switch(opts$path_normalization,
    both = "dot_segments", collapse_slashes = "none", opts$path_normalization
  )
  if (general_norm != opts$path_normalization && any(general)) {
    path[general] <- .normalize_path_vec(
      a$raw_path[general], opts$path_encoding, general_norm, "keep", "none",
      path_identity = opts$path_identity
    )
  }
  as_is <- !facts$path_eligible
  path[as_is] <- a$raw_path[as_is]
  if (any(reference)) {
    path[reference] <- .reference_path_vec(a$raw_path[reference], opts)
  }

  folds <- facts$path_eligible & facts$route == "web"
  path[folds] <- .apply_case_policy_vec(
    NA_character_, path[folds], NA_character_, opts$case_handling
  )$path

  # WHATWG path state (#4). Only the column needs this pass: the clean URL
  # keeps the readable spelling, "encode" already ran above and "decode"
  # explicitly requests display. Opaque paths already took the distinct
  # C0-control set in the general parser.
  if (.is_whatwg(opts$url_standard) && opts$path_encoding == "keep") {
    is_list <- facts$path_kind == "list"
    path[is_list] <- .whatwg_path_percent_encode(path[is_list])
  }
  path
}

# The path of an unresolved RFC 3986 reference: the identity step and the
# rendering, with no dot removal.
.reference_path_vec <- function(path, opts) {
  if (opts$path_identity == ".rfc3986_unreserved") {
    path <- .rfc_reference_path_normalize(path)
  }
  .normalize_path_vec(path, opts$path_encoding, "none", "keep", "none")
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
.parsed_userinfo_vec <- function(a, facts, opts) {
  user <- a$raw_user
  password <- a$raw_password
  if (.is_whatwg(opts$url_standard)) {
    split <- which(facts$route == "web" | a$general_userinfo_split)
    user[split] <- .whatwg_userinfo_percent_encode(user[split])
    password[split] <- .whatwg_userinfo_percent_encode(password[split])
  }
  list(user = user, password = password)
}

# RFC 3986 sections 6.2.2.1-2 reserve hex folding and unreserved decoding for
# normalization, and only rfc-syntax permits keeping the host as spelled. There
# the `host` column shows the source's escapes; the clean URL and the explicit
# renderings do not. Only a reg-name admits triplets, even if decoding gives a
# dotted quad (section 3.2.2), so such a host is no IP address. The general
# parser's hosts are as spelled already.
.with_host_as_spelled <- function(columns, a, web_ok, opts) {
  if (identical(opts$url_standard, "rfc3986") &&
        opts$case_handling == "keep" && opts$host_encoding == "keep") {
    spelled <- .as_spelled(a$source_host, a$final_host)
    escaped <- web_ok & .is(a$route, "web") & .detects(spelled, "%")
    columns$host[escaped] <- spelled[escaped]
    columns$is_ip_host[escaped] <- FALSE
  }
  columns
}
