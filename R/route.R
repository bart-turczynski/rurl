# Which parser owns each row, or why none does (#41), and what the owner read
# (#42).
#
# `.route_urls()` is the only place that decides who owns a row. Every row
# leaves it with exactly one of the two:
#
#   route    which parser reads the row (`.ROUTE`)
#   refusal  why no parser gets it (`.REFUSAL`)
#
# A refusal is not a parse failure: there the owner read the row and found it
# invalid. A refused row has no string to parse, so no parser can override the
# refusal. GLOSSARY.md defines both terms.
#
# `.read_components()` runs the owners. Nothing else calls the parsers.

# The parsers. "web" is the in-tree parser of R/parse-web.R, "whatwg_file" the
# WHATWG `file:` state machine, and "general" the opaque, RFC 3986 generic and
# RFC 8089 parsers behind `.general_parse_vec()`.
.ROUTE <- c("web", "whatwg_file", "general")

# The reasons. Settings give the first four, and they are checked before any
# route is picked. The last two are checks on what the web parser can read,
# so they are asked of web rows only: `urn:ietf:rfc:2648` holds no host, and
# the general parser needs none.
#
#   missing          the input is NA
#   scheme-relative  `//host` under `scheme_relative_handling = "error"`
#   scheme           a scheme web acceptance does not take (ADR 0012 D3): one
#                    off the web allowlist or, under `whatwg`, an `ftps:` URL
#                    without a host; see `.route_scheme()`'s `accepted`. The one
#                    reason the verdict layers report as a policy rejection
#   no-scheme        no scheme under `scheme_policy = "require"`, where the
#                    settings do not admit an RFC 3986 relative reference
#   malformed-ip     an IP attempt that is no canonical literal (D2/D3)
#   not-a-host       a scheme-less token that is not host-shaped (D1)
.REFUSAL <- c(
  "missing", "scheme-relative", "scheme", "no-scheme",
  "malformed-ip", "not-a-host"
)

# Give every row of `urls` its route or its refusal, under validated `opts`.
#
# Returns a list of length-n columns:
#   - route, refusal: one of them is NA on every row.
#   - input: the one string the row's parser and the RFC 3986 grammar gate both
#     read. NA on a refused row.
#   - written_scheme: the scheme as the source spells it (`HTTP`), or NA.
#   - looks_like_protocol: a scheme was written, or `scheme_relative_handling`
#     supplies one for a `//host` row.
#   - is_scheme_relative: the row starts with `//`.
#   - looks_like_host_port: the row reads as a bare `host:port` under scheme
#     inference. The host diagnostics ask.
#   - scheme_inferred: `input` carries a scheme the source does not. Keys
#     and joins ask.
#   - scheme_less_userinfo: a bare `user@host` row (D5).
#   - authority_delimiter_present: a `//` introduced the authority, in the
#     string as the standard's own rewrites left it (WHATWG reads `http:\\h`
#     and `http:h` as `http://h`). Holds for web rows only; the other parsers
#     report their own.
#   - input_host, is_ipv4_attempt: the host token as written, for the numeric
#     host rules and the host diagnostics.
#   - host_stops_mapped: that a full stop of the host was not ASCII, so that the
#     host was not either (#84).
#   - backslash_rewritten, control_char_stripped, leading_trailing_stripped:
#     what the WHATWG input steps changed, for the diagnostics; host_in_doubt:
#     that a parser without the backslash step can read another host.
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

  list(
    route = route,
    refusal = refusal,
    input = .route_input(text, scheme, route, opts),
    written_scheme = scheme$spelled,
    looks_like_protocol = scheme$written |
      (.assumes_scheme(opts) & scheme$relative),
    is_scheme_relative = scheme$relative,
    looks_like_host_port = scheme$host_port,
    scheme_inferred = web & scheme$bare,
    scheme_less_userinfo = web & scheme$bare & host$has_userinfo,
    authority_delimiter_present = scheme$slashes | scheme$relative,
    input_host = host$host_token,
    is_ipv4_attempt = host$is_ipv4ish,
    host_stops_mapped = text$host_stops_mapped,
    backslash_rewritten = text$backslash_rewritten,
    host_in_doubt = text$host_in_doubt,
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
#   web     `source` with the two rewrites WHATWG makes for a special scheme,
#           written, assumed or inferred: a `\` read as `/`, with every
#           separator in front of the host skipped, and a full-stop variant in
#           the host read as `.`. A row inference reads has no separator there.
#           They must not reach another scheme's string, so the general and
#           WHATWG `file:` parsers read `source`. The same string under
#           `rfc3986`.
.route_text <- function(urls, opts) {
  std <- opts$url_standard
  fixed <- .apply_browser_fixup_vec(
    urls, opts$fixup_posture, std, opts$scheme_policy
  )
  strip <- .strip_whatwg_control_chars_vec(fixed, std)
  slashes <- .rewrite_whatwg_backslashes_vec(
    strip$url, std, .assumes_scheme(opts)
  )
  bare <- .rewrite_bare_backslashes_vec(slashes$url, opts)
  stops <- .map_whatwg_domain_separators_vec(bare$url, std)
  list(
    source = strip$url,
    web = stops$url,
    host_stops_mapped = stops$mapped,
    backslash_rewritten = slashes$backslash_rewritten |
      bare$backslash_rewritten,
    host_in_doubt = slashes$host_in_doubt | bare$host_in_doubt,
    control_char_stripped = strip$control_char_stripped,
    leading_trailing_stripped = strip$leading_trailing_stripped
  )
}

# What each row says about its scheme.
#
#   spelled      the written scheme, or NA
#   name         that scheme folded to lower case
#   written      TRUE where there is one. A row led by U+FEFF has none: a
#                scheme starts with an ASCII letter under both standards
#                (WHATWG scheme start state; RFC 3986 section 3.1).
#   slashes      `scheme://`
#   relative     `//host`, a network-path reference
#   whatwg_file  a `file:` row under `whatwg`
#   host_port    reads as a bare `host:port` under inference, which is WHATWG's
#                reading alone: RFC 3986 section 3.1 finds a scheme and a path
#                in `example.com:8080` and `tel:123` (#163)
#   bare         no scheme and no `//`: inference reads it behind `http://`
#   accepted     web acceptance admits it, so that a failure is the URL's own
#                and not the setting's. The scheme is on the web allowlist
#                (`.SUPPORTED_SCHEMES`), and an `ftps:` URL under `whatwg` names
#                a host too: `ftps` is not special there, so `ftps:h.com/x`,
#                `ftps:80/x` and `ftps:///x` are valid and have none (#64, #66,
#                #70). A special scheme needs none: `http:` and `http:?q` have
#                no host, and the web parser fails them (WHATWG URL section
#                4.4). Nor does an `rfc3986` URL (sections 3 and 3.1): whether
#                `http:x/a` may go without a host is the verdict layers'
#                question (#37).
.route_scheme <- function(text, opts) {
  whatwg <- .is_whatwg(opts$url_standard)
  infer <- identical(opts$scheme_policy, "infer")
  url <- text$web
  spelled <- .scheme_prefix(url)
  name <- .ascii_tolower(spelled)
  written <- !is.na(name)
  supported <- name %in% .SUPPORTED_SCHEMES
  slashes <- .detects(url, "\\A[a-zA-Z][a-zA-Z0-9+.-]*+://")
  whatwg_file <- whatwg & .is(name, "file")
  relative <- !is.na(url) & startsWith(url, "//")

  # A row with `//` behind its scheme is not of this shape, and `file:80` under
  # `whatwg` is a path.
  host_port <- rep(FALSE, length(url))
  asked <- which(whatwg & infer & written & !slashes & !whatwg_file)
  host_port[asked] <- .host_port_shape_vec(url[asked])
  special <- name %in% .WHATWG_SPECIAL_SCHEMES
  has_authority <- slashes & .detects(url, "\\A[^:]++://[^/?#]")

  list(
    spelled = spelled,
    name = name,
    written = written,
    slashes = slashes,
    relative = relative,
    whatwg_file = whatwg_file,
    host_port = host_port,
    bare = !relative & (!written | host_port),
    accepted = supported & (!whatwg | special | has_authority)
  )
}

# Whether the settings supply the scheme of a `//host` row.
.assumes_scheme <- function(opts) {
  opts$scheme_relative_handling %in% c("http", "https")
}

# `x == value` with NA read as "no".
.is <- function(x, value) {
  !is.na(x) & x == value
}

# Which rows the general parser owns.
#
# Under `whatwg` they are the non-special schemes (`foo:`, `mailto:`, `ftps:`),
# whatever the acceptance, which only says which of them are admitted: `ftps:`
# alone under web acceptance (#70). A bare `example.com:8080` also has
# the shape of a scheme; inference reads it as a host and a port (ADR 0010).
# With inference off the scheme state has no exception for a dotted token, so
# `tel:123` and `www.php.net:80/x` are a scheme and an opaque path
# (RURL-lxdwuacn, RUL-014).
#
# Under `rfc3986` inference changes nothing here (RURL-kkuirsnz): `scheme =
# ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )` admits dots, so `example.com` IS
# the scheme of `example.com:8080/x`, and `8080/x` its rootless path.
.route_general <- function(text, scheme, opts) {
  if (.is_whatwg(opts$url_standard)) {
    return(scheme$written & !scheme$host_port &
             !(scheme$name %in% .WHATWG_SPECIAL_SCHEMES))
  }
  .route_general_rfc3986(
    text$source, scheme, opts, identical(opts$scheme_acceptance, "general")
  )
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
# That parser reads two slashes and an authority with a host. RFC 3986's generic
# syntax allows other shapes, so these go to the parser that reads it
# (RURL-xfbzkico, RURL-ajikcwkh, RURL-kkuirsnz):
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
  refusal
}

# The string each row's parser reads. Nothing after this rewrites it, and the
# RFC 3986 grammar gate judges the same one, so a repair cannot pass a string
# the source did not spell. The two things a setting may add are in it: the
# scheme `scheme_relative_handling` assumes, and the scheme inference reads a
# bare host behind.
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
  input[bare] <- paste0(opts$inferred_scheme, "://", input[bare])
  input[web] <- .encode_userinfo_charset_vec(input[web], opts$url_standard)$url

  other <- which(route != "web")
  input[other] <- .with_assumed_scheme(
    text$source[other], scheme$relative[other], opts
  )
  input
}

# --- The components (#42) ----------------------------------------------------

# Read every row of `urls` with the parser it was routed to, and give back one
# table: what `.route_urls()` says about each row, whether the row parsed, and
# its components, spelled as the parser read them. GLOSSARY.md defines the term.
#
# Every parser fills the same columns (`.component_columns()`), each for its own
# rows, so no parser can overwrite another's and their order does not matter.
#
# The table ends before the host is interpreted. The numeric-host rules and the
# domain lookup are Stage A's, and may still fail a row that `parsed` here.
#
# A row that failed keeps what its parser read, save an undecodable path:
# get_mailto_recipients() splits recipients whatever the verdict (RUL-031). A
# refused row has nothing to keep, nor has one the web parser refused; one that
# only the grammar gate failed has.
.read_components <- function(urls, opts) {
  table <- c(.route_urls(urls, opts), .component_columns(length(urls)))
  readers <- list(
    web = .read_web_rows,
    whatwg_file = .read_whatwg_file_rows,
    general = .read_general_rows
  )
  for (route in .ROUTE) {
    at <- which(table$route == route)
    if (length(at) > 0L) {
      read <- readers[[route]](table$input[at], opts$url_standard)
      for (column in names(read)) {
        table[[column]][at] <- read[[column]]
      }
    }
  }
  .fail_undecodable_paths(table)
}

# The columns every parser fills, with the values of a row nobody read.
#
#   parsed       the parser read the row, and under `rfc3986` its input is in
#                the standard's grammar
#   scheme       as the parser gives it: folded to lower case, except that the
#                general parser keeps the source's spelling (`FOO`)
#   user, password, host, path, query, fragment
#                NA where the part is absent. `user`, `password`, `query` and
#                `fragment` are NA where it is empty too; `has_userinfo`,
#                `query_kind` and `fragment_kind` tell the two apart.
#   host_token   the host before it was decoded or folded; NA for a `whatwg` row
#                that the web parser did not read
#   userinfo     the credentials as written, undivided: everything before the
#                `@`, as `.route_input()` handed it to the parser. NA where
#                there is none, "" where nothing precedes the `@`.
#   port         as an integer
#   port_token   the port as spelled (`080`, or "" behind a bare ":")
#   has_userinfo whether an `@` split the authority (RUL-001)
#   userinfo_split
#                whether the general parser divided the userinfo into a user and
#                a password. The WHATWG userinfo percent-encode set keys off it:
#                encoding an undivided one would spell its ":" as "%3A".
#   query_kind, fragment_kind
#                `.PRESENCE_KIND`
#   path_kind, rfc_path_form
#                the path in the selected standard's own model; the other column
#                is NA (ADR 0012 D2)
#   host_kind    `.HOST_KIND`; NA for a web or WHATWG `file:` row, where it
#                follows from the host once that is interpreted
#   host_form    the general parser's (`.WHATWG_HOST_FORM`, `.RFC_HOST_FORM`)
#   authority_delimiter_present
#                a `//` introduced the authority. The router's answer stands for
#                a web row, whose parser is handed one either way.
.component_columns <- function(n) {
  text <- c(
    "scheme", "user", "password", "userinfo", "host", "host_token",
    "port_token", "path", "query", "fragment", "path_kind", "rfc_path_form",
    "host_kind", "host_form"
  )
  columns <- rep(list(rep(NA_character_, n)), length(text))
  names(columns) <- text
  c(
    list(parsed = rep(FALSE, n)),
    columns,
    list(
      port = rep(NA_integer_, n),
      has_userinfo = rep(FALSE, n),
      userinfo_split = rep(FALSE, n),
      query_kind = rep("absent", n),
      fragment_kind = rep("absent", n)
    )
  )
}

# The web parser's rows, read by the selected standard's row of
# `.WEB_READING_RULES` (R/parse-web.R).
.read_web_rows <- function(input, url_standard) {
  rules <- .WEB_READING_RULES[[url_standard]]
  rows <- lapply(
    input, .parse_web_url_one, rules, observe_presence = TRUE,
    read_ipv4 = FALSE
  )
  read <- which(!vapply(rows, is.null, NA))
  rows <- rows[read]
  # An absent part is NULL in a row. The parser cuts bytes, which are declared
  # UTF-8 here, as every string of the prepared input is.
  part <- function(name) {
    out <- rep(NA_character_, length(input))
    out[read] <- vapply(rows, function(row) {
      .if_null(row[[name]], NA_character_)
    }, "", USE.NAMES = FALSE)
    .mark_host_utf8(out)
  }
  port <- rep(NA_integer_, length(input))
  port[read] <- vapply(rows, function(row) {
    suppressWarnings(as.integer(.if_null(row$port, NA_integer_)))
  }, 1L, USE.NAMES = FALSE)

  c(
    list(
      parsed = seq_along(input) %in% read &
        .rfc3986_uniform_gate_ok(input, url_standard),
      scheme = part("scheme"),
      user = .blank_to_na(part("user")),
      password = .blank_to_na(part("password")),
      userinfo = part("userinfo"),
      has_userinfo = !is.na(part("user")),
      host = .web_read_ipv4(
        part("host"), part("host_token"), rules$host_ipv4
      ),
      host_token = part("host_token"),
      port = port,
      port_token = part("port_token"),
      # Not the parser's `path`, whose dot segments are resolved: that is
      # `path_normalization`'s question.
      path = part("raw_path"),
      query = .blank_to_na(part("query")),
      fragment = .blank_to_na(part("fragment")),
      query_kind = part("query_kind"),
      fragment_kind = part("fragment_kind")
    ),
    # A special scheme's path is a list (WHATWG), and behind an authority RFC
    # 3986 admits only path-abempty (section 3.3).
    if (.is_whatwg(url_standard)) {
      list(path_kind = rep("list", length(input)))
    } else {
      list(rfc_path_form = rep("abempty", length(input)))
    }
  )
}

# The WHATWG `file:` state machine's rows. It reads no credentials and no port:
# a `file:` URL cannot have either (WHATWG URL section 4.2).
.read_whatwg_file_rows <- function(input, url_standard) {
  read <- .parse_whatwg_file_urls_vec(input)
  same <- c(
    "host", "path", "query", "fragment", "query_kind", "fragment_kind",
    "authority_delimiter_present"
  )
  c(
    list(
      parsed = read$ok,
      scheme = rep("file", length(input)),
      path_kind = rep("list", length(input))
    ),
    read[same]
  )
}

# The general parser's rows. The host is never a punycode spelling (ADR 0002).
# Under `whatwg` it is the parser's verbatim. Under `rfc3986` its unreserved
# triplets are decoded, as those of a web row are, since RFC 3986 section
# 6.2.2.2 names no scheme (#160); `host_token` keeps the spelling.
.read_general_rows <- function(input, url_standard) {
  read <- .general_parse_vec(input, url_standard)
  host_token <- rep(NA_character_, length(input))
  if (!.is_whatwg(url_standard)) {
    host_token <- read$host
    # A row the grammar refused can hold a malformed triplet.
    read$host[read$ok] <- .unreserved_host_vec(read$host[read$ok])
  }
  same <- c(
    "scheme", "host", "path", "path_kind", "rfc_path_form", "host_kind",
    "host_form", "query_kind", "fragment_kind", "authority_delimiter_present"
  )
  c(
    list(
      parsed = read$ok,
      host_token = host_token,
      userinfo = read$userinfo,
      has_userinfo = !is.na(read$userinfo),
      query = .blank_to_na(read$query),
      fragment = .blank_to_na(read$fragment),
      port = suppressWarnings(as.integer(read$port)),
      port_token = read$port
    ),
    .general_credentials(read$userinfo, read$userinfo_kind),
    read[same]
  )
}

# The user and password in the general parser's userinfo, as the source wrote
# them (RURL-ovpguvva). `kind` says which rule a row has:
#
#   authority  a WHATWG authority, divided at the FIRST ":" as its state does
#   rfc8089    a `file:` URL's `[ userinfo "@" ]`, which that grammar does not
#              divide: appendix E.1 calls a password there "a serious security
#              exposure", so rurl makes none up
.general_credentials <- function(userinfo, kind) {
  user <- .blank_to_na(userinfo)
  password <- rep(NA_character_, length(user))
  split <- !is.na(user) & .is(kind, "authority")
  colon <- regexpr(":", user, fixed = TRUE)
  at <- which(split & colon > 0L)
  password[at] <- .blank_to_na(
    substring(user[at], colon[at] + 1L, .Machine$integer.max)
  )
  user[at] <- .blank_to_na(substring(user[at], 1L, colon[at] - 1L))
  list(user = user, password = password, userinfo_split = split)
}

# A path whose octets are not valid UTF-8 fails its row (RURL-otrpfhmq): the
# steps that follow cannot read it. `validUTF8()` is a byte test, so the verdict
# is the same in every locale. "latin1" is exempt, as every octet decodes there.
.fail_undecodable_paths <- function(table) {
  bad <- !is.na(table$path) & !validUTF8(table$path) &
    Encoding(table$path) != "latin1"
  table$parsed[bad] <- FALSE
  table$path[bad] <- NA_character_
  table
}

# `table` as Stage A takes it: a general row that failed has no components. The
# other failed rows keep theirs, and no public column shows them. They are not
# dead: a query filter whose pattern cannot be compiled stops the call on any
# row with a query, `http://h.com/a|b?x=1` under `rfc3986` included.
.without_failed_general <- function(table) {
  failed <- which(!table$parsed & .is(table$route, "general"))
  blank <- .component_columns(length(failed))
  for (column in names(blank)) {
    table[[column]][failed] <- blank[[column]]
  }
  table
}
