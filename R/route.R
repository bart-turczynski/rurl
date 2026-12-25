# Which parser owns each row, or why none does (#41).
#
# `.route_urls()` is the only place that decides this. Every row leaves it with
# exactly one of the two:
#
#   route    which parser reads the row (`.ROUTE`)
#   refusal  why no parser gets it (`.REFUSAL`)
#
# A refusal is not a parse failure: there the owner read the row and found it
# invalid. A refused row has no string to parse, so no parser can override the
# refusal. GLOSSARY.md defines both terms.

# The parsers. "web" is the in-tree parser of R/parse-web.R, "whatwg_file" the
# WHATWG `file:` state machine, and "general" the opaque, RFC 3986 generic and
# RFC 8089 parsers behind `.general_parse_vec()`.
.ROUTE <- c("web", "whatwg_file", "general")

# The reasons. Settings give the first four, and they are checked before any
# route is picked. The last three are checks on what the web parser can read,
# so they are asked of web rows only: `urn:ietf:rfc:2648` holds no host, and
# the general parser needs none.
#
#   missing          the input is NA
#   scheme-relative  `//host` under `scheme_relative_handling = "error"`
#   scheme           a scheme web acceptance does not take (ADR 0012 D3): one
#                    off the web allowlist or, under `whatwg`, one on it that is
#                    not `.route_scheme()`'s `accepted`, such as `http:?q`. The
#                    one reason the verdict layers report as a policy rejection
#   no-scheme        no scheme under `scheme_policy = "require"`, where the
#                    settings do not admit an RFC 3986 relative reference
#   no-authority     `ftps:80/x` under `whatwg` with inference off: a supported
#                    scheme with no authority for the web parser to read
#   malformed-ip     an IP attempt that is no canonical literal (D2/D3)
#   not-a-host       a scheme-less token that is not host-shaped (D1)
.REFUSAL <- c(
  "missing", "scheme-relative", "scheme", "no-scheme",
  "no-authority", "malformed-ip", "not-a-host"
)

# Give every row of `urls` its route or its refusal, under validated `opts`.
#
# Returns a list of length-n columns:
#   - route, refusal: one of them is NA on every row.
#   - input: the one string the row's parser and the RFC 3986 grammar gate both
#     read. NA on a refused row.
#   - looks_like_protocol: a scheme was written, or `scheme_relative_handling`
#     supplies one for a `//host` row.
#   - is_scheme_relative: the row starts with `//`.
#   - looks_like_host_port: the row reads as a bare `host:port` under scheme
#     inference. Keys and joins read a host and a port in it whatever the
#     route: `rfc3986` routing reads the same text as a scheme and a path.
#   - scheme_inferred: `input` carries an `http://` the source does not.
#   - scheme_less_userinfo: a bare `user@host` row (D5).
#   - authority_delimiter_present: a `//` introduced the authority, in the
#     string as the standard's own rewrites left it (WHATWG reads `http:\\h`
#     and `http:h` as `http://h`). Holds for web rows only; the other parsers
#     report their own.
#   - input_host, is_ipv4_attempt: the host token as written, for the numeric
#     host rules and the host diagnostics.
#   - backslash_rewritten, control_char_stripped, leading_trailing_stripped:
#     what the WHATWG input steps changed, for the diagnostics.
.route_urls <- function(urls, opts) {
  text <- .route_text(urls, opts)
  scheme <- .route_scheme(text, opts)
  host <- .classify_input_host_vec(text$web)

  route <- rep("web", length(urls))
  route[scheme$whatwg_file] <- "whatwg_file"
  route[.route_general(text, scheme, opts)] <- "general"
  refusal <- .settings_refusal(urls, scheme, opts)
  web <- is.na(refusal) & route == "web"
  refusal[web] <- .web_refusal(scheme, host)[web]
  route[!is.na(refusal)] <- NA_character_
  web <- !is.na(route) & route == "web"

  assumed <- opts$scheme_relative_handling %in% c("http", "https")
  list(
    route = route,
    refusal = refusal,
    input = .route_input(text, scheme, route, opts),
    looks_like_protocol = scheme$written | (assumed & scheme$relative),
    is_scheme_relative = scheme$relative,
    looks_like_host_port = scheme$host_port,
    scheme_inferred = web & scheme$bare,
    scheme_less_userinfo = web & scheme$bare & host$has_userinfo,
    authority_delimiter_present = scheme$slashes | scheme$relative,
    input_host = host$host_token,
    is_ipv4_attempt = host$is_ipv4ish,
    backslash_rewritten = text$backslash_rewritten,
    control_char_stripped = text$control_char_stripped,
    leading_trailing_stripped = text$leading_trailing_stripped
  )
}

# The two readings of the source the routes choose between.
#
#   source  after the browser fixer (a no-op unless `fixup_posture =
#           "browser"`) and WHATWG step 1's strip (a no-op under `rfc3986`).
#           Both steps come before any scheme is known, so every route reads
#           their output (RURL-lsgdeisl, RURL-vmsmlflr).
#   web     `source` with the two rewrites WHATWG makes for a special scheme: a
#           `\` read as `/`, and a full-stop variant in the host read as `.`.
#           They must not reach another scheme's string, so the general and
#           WHATWG `file:` parsers read `source`. The same string under
#           `rfc3986`.
.route_text <- function(urls, opts) {
  std <- opts$url_standard
  fixed <- .apply_browser_fixup_vec(
    urls, opts$fixup_posture, std, opts$scheme_policy
  )
  strip <- .strip_whatwg_control_chars_vec(fixed, std)
  slashes <- .rewrite_whatwg_backslashes_vec(strip$url, std)
  list(
    source = strip$url,
    web = .map_whatwg_domain_separators_vec(slashes$url, std)$url,
    backslash_rewritten = slashes$backslash_rewritten,
    control_char_stripped = strip$control_char_stripped,
    leading_trailing_stripped = strip$leading_trailing_stripped
  )
}

# What each row says about its scheme.
#
#   name         the written scheme, folded to lower case, or NA
#   written      TRUE where there is one. A row led by U+FEFF has none: a
#                scheme starts with an ASCII letter under both standards
#                (WHATWG scheme start state; RFC 3986 section 3.1).
#   slashes      `scheme://`
#   relative     `//host`, a network-path reference
#   whatwg_file  a `file:` row under `whatwg`
#   host_port    reads as a bare `host:port` under inference
#   bare         no scheme and no `//`: inference reads it behind `http://`
#   accepted     on the web allowlist (`.SUPPORTED_SCHEMES`). Under `whatwg` it
#                needs its `//`. `.rewrite_whatwg_backslashes_vec()` has written
#                that for a special scheme with something before its `?` or `#`,
#                so `http:`, `http:?q` and `ftps:h.com/x` are left without. An
#                `rfc3986` URL need not have one (sections 3 and 3.1): whether
#                `http:x/a` may go without a host is the verdict layers'
#                question (#37).
#   numeric_ftps `ftps:80/x` under `whatwg` with inference off
.route_scheme <- function(text, opts) {
  whatwg <- .is_whatwg(opts$url_standard)
  infer <- identical(opts$scheme_policy, "infer")
  url <- text$web
  name <- .ascii_tolower(.scheme_prefix(url))
  written <- !is.na(name)
  supported <- name %in% .SUPPORTED_SCHEMES
  slashes <- .detects(url, "\\A[a-zA-Z][a-zA-Z0-9+.-]*+://")
  whatwg_file <- whatwg & .is(name, "file")
  relative <- !is.na(url) & startsWith(url, "//")

  # Asked once, here. A row with `//` behind its scheme is not of this shape,
  # and `file:80` under `whatwg` is a path.
  shape <- rep(FALSE, length(url))
  asked <- which(written & !slashes & !whatwg_file)
  shape[asked] <- .host_port_shape_vec(url[asked])
  host_port <- infer & shape
  # A `?` or `#` ends the port only under inference (RUL-040).
  numeric_ftps <- whatwg & !infer & shape & .is(name, "ftps") &
    !.detects(url, "\\A[^/:]+:[0-9]++[?#]")

  list(
    name = name,
    written = written,
    slashes = slashes,
    relative = relative,
    whatwg_file = whatwg_file,
    host_port = host_port,
    bare = !relative & (!written | host_port),
    accepted = supported & (!whatwg | slashes | whatwg_file | numeric_ftps),
    numeric_ftps = numeric_ftps
  )
}

# `x == value` with NA read as "no".
.is <- function(x, value) {
  !is.na(x) & x == value
}

# `.bytes_detect()` with NA read as "no".
.detects <- function(x, pattern) {
  hit <- .bytes_detect(x, pattern)
  !is.na(hit) & hit
}

# Which rows the general parser owns.
#
# Under `whatwg` they are the non-special schemes (`foo:`, `mailto:`, `ftps:`),
# and only general acceptance admits them. A bare `example.com:8080` also has
# the shape of a scheme; inference reads it as a host and a port (ADR 0010).
# With inference off the scheme state has no exception for a dotted token, so
# `tel:123` and `www.php.net:80/x` are a scheme and an opaque path
# (RURL-lxdwuacn, RUL-014).
#
# Under `rfc3986` inference changes nothing here (RURL-kkuirsnz): `scheme =
# ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )` admits dots, so `example.com` IS
# the scheme of `example.com:8080/x`, and `8080/x` its rootless path.
.route_general <- function(text, scheme, opts) {
  general <- identical(opts$scheme_acceptance, "general")
  if (.is_whatwg(opts$url_standard)) {
    return(general & scheme$written & !scheme$host_port &
             !(scheme$name %in% .WHATWG_SPECIAL_SCHEMES))
  }
  .route_general_rfc3986(text$source, scheme, opts, general)
}

# The `rfc3986` half. Which GRAMMAR a string is read under is `url_standard`'s
# question and which SCHEMES are admitted is `scheme_acceptance`'s, so web
# acceptance sends rows here too (ADR 0007: one axis per question):
#
#   - every `file:` URL, to the RFC 8089 parser. An answer that does not depend
#     on the platform (RURL-obsweger).
#   - an http(s)/ftp(s) URL the web parser has no shape for; see
#     `.rfc3986_unweb_shape()`. A `//` row is asked behind the scheme it is
#     read with, so `///p` is an empty authority and the path `/p` (RFC 3986
#     sections 3.2.2 and 4.2, RURL-ozpxupgq) while `//host` stays a web row.
#
# General acceptance adds every other scheme, and, with inference off, the
# relative references without an authority (section 4.2): `a/../b`, `?q`.
.route_general_rfc3986 <- function(url, scheme, opts, general) {
  own <- .is(scheme$name, "file")
  web_scheme <- scheme$name %in% c("http", "https", "ftp", "ftps")
  asked <- which(web_scheme | scheme$relative)
  own[asked] <- .rfc3986_unweb_shape(
    .with_assumed_scheme(url, scheme$relative, opts)[asked]
  )
  if (general) {
    own <- own | (scheme$written & !web_scheme)
    if (identical(opts$scheme_policy, "require")) {
      own <- own | (!is.na(url) & !scheme$written & !scheme$relative)
    }
  }
  own
}

# TRUE where an http(s)/ftp(s) string has no shape the web parser models.
# That parser reads a special-scheme authority, which always has a host and
# skips any run of slashes. RFC 3986's generic syntax does neither, so these go
# to the parser that reads it (RURL-xfbzkico, RURL-ajikcwkh, RURL-kkuirsnz):
#
#   http:a/b      0 slashes   path-rootless, no authority
#   http:/a       1           path-absolute, no authority
#   http:///a/b   3 or more   an empty authority, path-abempty
#   http://u@/p   2, no host  an authority whose reg-name is empty (S3.2.2)
#
# Two slashes and a host is the ordinary web shape. Byte mode (ADR 0019).
.rfc3986_unweb_shape <- function(url) {
  run <- .bytes_capture(url, "\\A[A-Za-z][A-Za-z0-9+.\\-]*+:(/*+)")[, 2L]
  hostless <- .detects(
    url,
    "\\A[A-Za-z][A-Za-z0-9+.\\-]*://([^/?#@]*@)?(:[0-9]*)?([/?#](?s:.)*)?\\z"
  )
  !.is(run, "//") | hostless
}

# A `//host` row behind the scheme `scheme_relative_handling` reads it with:
# `https:` where the caller asks for it, else `http:`. Under "keep" that is a
# stand-in the results never report.
.with_assumed_scheme <- function(url, relative, opts) {
  prefix <- if (identical(opts$scheme_relative_handling, "https")) {
    "https:"
  } else {
    "http:"
  }
  url[relative] <- paste0(prefix, url[relative])
  url
}

# The refusals the settings give, which hold whatever the row's route would be.
# One reason per row; the reasons cannot meet on a row, save that an NA row is
# only ever missing.
.settings_refusal <- function(urls, scheme, opts) {
  web_only <- identical(opts$scheme_acceptance, "web")
  references <- !web_only && identical(opts$url_standard, "rfc3986")
  refusal <- rep(NA_character_, length(urls))
  if (identical(opts$scheme_policy, "require") && !references) {
    refusal[scheme$bare] <- "no-scheme"
  }
  if (web_only) {
    refusal[scheme$written & !scheme$accepted & !scheme$host_port] <- "scheme"
  }
  if (identical(opts$scheme_relative_handling, "error")) {
    refusal[scheme$relative] <- "scheme-relative"
  }
  refusal[is.na(urls)] <- "missing"
  refusal
}

# The refusals that say the web parser cannot read a row, computed for every
# row and used on web rows only.
#
# A numeric host is no malformed IP: each standard has its own rule for it, and
# the host model applies that after the parse (RURL-luwvkwhd). So `not-a-host`
# lets a bare `2130706433` through as well.
.web_refusal <- function(scheme, host) {
  refusal <- rep(NA_character_, length(scheme$bare))
  host_like <- host$is_canonical_ip | host$is_localhost |
    host$is_dotted_name | host$is_ipv4ish | scheme$host_port
  refusal[scheme$bare & !host_like] <- "not-a-host"
  refusal[host$is_ipish & !host$is_canonical_ip & !host$is_ipv4ish] <-
    "malformed-ip"
  refusal[scheme$numeric_ftps] <- "no-authority"
  refusal
}

# The string each row's parser reads. Nothing after this rewrites it, and the
# RFC 3986 grammar gate judges the same one, so a repair cannot pass a string
# the source did not spell. The two things a setting may add are in it: the
# scheme `scheme_relative_handling` assumes, and the `http://` inference reads
# a bare host behind.
#
# The last rewrite of a web row writes the userinfo bytes WHATWG stores
# percent-encoded, which the parser refuses as written (RURL-micalqvh). It does
# nothing under `rfc3986`.
.route_input <- function(text, scheme, route, opts) {
  web <- which(route == "web")
  input <- rep(NA_character_, length(route))
  input[web] <- .with_assumed_scheme(
    text$web[web], scheme$relative[web], opts
  )
  bare <- web[scheme$bare[web]]
  input[bare] <- paste0("http://", input[bare])
  input[web] <- .encode_userinfo_charset_vec(input[web], opts$url_standard)$url

  other <- which(route != "web")
  input[other] <- .with_assumed_scheme(
    text$source[other], scheme$relative[other], opts
  )
  input
}
