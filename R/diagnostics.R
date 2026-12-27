# The host type and the diagnostics of a URL under a selected standard (PRD
# sections 6.2, 6.3 and 7; #40): the vocabulary, the accumulator, and the
# functions that read each fact off a parsed row.
#
# They reach the user through `get_host_type()`, `get_url_diagnostics()` and the
# policy helpers, never as a column of `safe_parse_urls()` or a field of
# `safe_parse_url()` (ADR 0006). `url_standard = NULL` was read as "whatwg"
# before it gets here (ADR 0020 D4), so a standard is always named.

# --- Vocabulary (single source of truth) -------------------------------------

# The v1 diagnostics vocabulary (PRD §7). These names are AUTHORITATIVE and
# supersede the provisional research-doc drafts (`non-decimal-ipv4`,
# `ambiguous-octet`, `decoded-reserved`). Downstream consumers (pagerankr,
# sitemapr, semantic) gate on these tokens. `.diag_add()` rejects any token not
# listed here.
.URL_DIAGNOSTICS <- c(
  "ipv4-number-form",
  "ipv4-non-dotted",
  "ipv4-short-form",
  "ipv4-non-decimal",
  "ipv4-octal",
  "ipv4-leading-zero",
  "ipv4-out-of-range",
  "ipv6-non-canonical",
  "ipv6-embedded-ipv4",
  "encoded-dot-segment",
  "encoded-reserved-path-byte",
  "scheme-inferred",
  "explicit-default-port",
  "non-default-port",
  # A failed row's reason, not a fact about a parsed one: under rfc3986 a port
  # above 2147483647, which the `integer` `port` column cannot hold (RUL-036).
  "port-out-of-integer-range",
  "invalid-reverse-solidus",
  "host-depends-on-parser",
  "control-char-stripped",
  "leading-trailing-stripped",
  "host-charset-shimmed",
  "domain-label-too-long",
  "domain-name-too-long",
  "domain-empty-label",
  "domain-hyphen-violation",
  "domain-std3-violation",
  "domain-invalid-ace-label",
  # --- Layer 5 SELECTED diagnostics (ADR 0012 D5, RURL-izsouyxs) -------------
  # These are SELECTED facts, NOT a conformance oracle: absence of any of them
  # NEVER implies conformance (D5). All fire only under scheme_acceptance =
  # "general" (the general-parser branch), except the two WHATWG-generic
  # names and `unicode-outside-rfc3986-uri`, which RUL-030 (2026-10-12)
  # repurposed as the rfc3986 rejection reason on both acceptance routes and,
  # with `port-out-of-integer-range` (RUL-036), one of the two tokens that
  # fire on a failed row. The WHATWG validation-error
  # names are WHATWG-verbatim (deliberate mixed case for `invalid-URL-unit`).
  # The per-scheme facts below are rurl-coined kebab tokens (no reserved names
  # exist for them in ADR 0012 or the design PRDs; the email PRD's
  # `userinfo-form` etc. govern the SEPARATE D7 scheme-less thread, not these).
  "invalid-URL-unit",
  "invalid-credentials",
  "unicode-outside-rfc3986-uri",
  "transform-skipped-ineligible-scheme",
  "ws-fragment-forbidden",
  "ws-userinfo-forbidden",
  "mailto-fragment-discouraged",
  "tel-missing-phone-context",
  "data-missing-comma",
  "file-non-absolute-path",
  # RFC 8089 `file:` facts (RURL-obsweger). These replace the former
  # `file-forbidden-component`, whose name asserted something the RFCs
  # contradict: of the four components it covered, `port` is now a parse
  # failure (Section 2 admits none and no appendix supplies a production),
  # while `userinfo` is expressly sanctioned by App. E.1/F and `query`/
  # `fragment` are inherited generic RFC 3986 components -- for the fragment,
  # RFC 3986 Section 3.5 forbids scheme specs from restricting it at all.
  # Nothing was "forbidden" except the one case that is now an error.
  "file-userinfo-extension",
  "file-component-outside-rfc8089"
)

# The host_type vocabulary (PRD §6.3). get_host_type() emits exactly one of
# these per URL that parsed.
# host_type is a function of (host, url_standard), not the host string alone:
# `2130706433` is `reg-name` under rfc3986 and `ipv4` under whatwg.
# `ipvfuture` is RFC 3986 sec 3.2.2's other IP-literal, which only rfc3986
# parses (ADR 0012's host form; RURL-zniwbsdh).
.HOST_TYPES <- c("domain", "ipv4", "ipv6", "ipvfuture", "reg-name", "missing")

# The scheme_class vocabulary (PRD v2 §5 D7, RURL-jlvyjwog). get_scheme_class()
# emits exactly one of these per URL. Unlike host_type, the classification
# itself (which scheme is WHATWG-special) does not differ between "rfc3986"
# and "whatwg" -- it is a static fact about the resolved scheme, gated by
# url_standard the same way host_type is.
.SCHEME_CLASSES <- c("special", "non-special", "missing-or-error")

# --- Diagnostics accumulator -------------------------------------------------
#
# A per-URL list of character vectors (one URL can carry several tokens). The
# emit API is vectorized: .diag_add() appends a token to every position matching
# a logical mask, which is the exact shape the host/path phases push in
# ("for the rows with this shape, add this token").

# Fresh accumulator: a length-n list of empty character vectors.
.diag_new <- function(n) {
  if (n == 0L) {
    return(list())
  }
  rep(list(character(0)), n)
}

# Append `token` to each accumulator element where `mask` is TRUE. `token` must
# be a single string from .URL_DIAGNOSTICS -- the guard catches typos in the
# emitting tickets at dev time rather than silently coining a new vocabulary.
.diag_add <- function(diag, mask, token) {
  if (length(token) != 1L || !token %in% .URL_DIAGNOSTICS) {
    stop(
      "diagnostic token must be one of .URL_DIAGNOSTICS; got ",
      deparse(token),
      call. = FALSE
    )
  }
  .append_token(diag, mask, token)
}

# `token` added to the character vector of every row where `mask` is TRUE.
.append_token <- function(tokens, mask, token) {
  mask[is.na(mask)] <- FALSE
  if (any(mask)) {
    tokens[mask] <- lapply(tokens[mask], c, token)
  }
  tokens
}

# The twin of each URL whose authority port is a digit run above 2147483647,
# with that port written `0`; NA for every other URL (RUL-036). The authority
# follows `//`, or starts the string on a `bare` row, whose twin stays bare so
# that it must pass the same host-shape check. Its userinfo ends at the one "@"
# rfc3986 admits, and its host is a bracketed IP literal or a run with no ":".
# Read in bytes (ADR 0019).
.port_overflow_twin <- function(url, bare) {
  out <- rep(NA_character_, length(url))
  out[!bare] <- .port_zeroed(url[!bare], "(?:[A-Za-z][A-Za-z0-9+.-]*:)?//")
  out[bare] <- .port_zeroed(url[bare], "")
  out
}

# `url` with an overflowing port written `0`, where its authority follows
# `prefix` (a pattern); NA elsewhere.
.port_zeroed <- function(url, prefix) {
  out <- rep(NA_character_, length(url))
  re <- paste0(
    "(?s)^(", prefix, "(?:[^/?#@]*@)?",
    "(?:\\[[^\\]/?#]*\\]|[^/?#:@\\[\\]]*)):([0-9]+)([/?#].*)?\\z"
  )
  hit <- .bytes_detect(url, re)
  hit[is.na(hit)] <- FALSE
  if (!any(hit)) {
    return(out)
  }
  port <- .bytes_replace(url[hit], re, "\\2")
  idx <- which(hit)[.port_out_of_integer_range(port)]
  if (length(idx) > 0L) {
    out[idx] <- .bytes_replace(url[idx], re, "\\1:0\\3")
  }
  out
}

# --- The facts (#40) ---------------------------------------------------------

# The host type and the diagnostics of the distinct URLs `url`, from their Stage
# A columns `a` and the row facts read off those (R/parse-state.R). Nothing here
# parses a row that parsed; only `.failed_row_diagnostics()` parses, to say why
# a row failed. Returns the two columns `._url_metadata_vec()` does.
#
# Each block below pushes its own tokens, and their order is the order of a
# row's tokens in the result. A row that failed has none but its reason.
.derive_url_metadata_vec <- function(a, facts, opts, url) {
  live <- !a$null_row
  # The host-shape and credentials facts describe a URL AUTHORITY
  # (RURL-cjxdaqym), so they need a row whose parse produced one. A general row
  # says so: a WHATWG opaque path and an RFC 3986 path-rootless or path-absolute
  # hier-part (section 3) have none. A web row counts as having one, but
  # `file:u@1.2.3.999` under `whatwg` still has no host, so the host facts ask
  # for that as well.
  general <- live & facts$route %in% c("general", "reference")
  has_authority <- live & !(general & facts$host_kind == "absent")
  has_userinfo <- has_authority &
    (!is.na(a$raw_user) | !is.na(a$raw_password))

  host_type <- .host_type_vec(a, live, opts)
  diag <- .diag_new(length(url))
  diag <- .host_shape_diagnostics(diag, a, host_type, has_authority)
  diag <- .path_diagnostics(diag, a$raw_path, live, facts, opts)
  # The router's reading, which no other column tells (#139).
  diag <- .diag_add(
    diag, live & .scheme_was_supplied(a, opts), "scheme-inferred"
  )
  diag <- .port_diagnostics(diag, a, live)
  diag <- .input_step_diagnostics(diag, a, live)
  diag <- .domain_diagnostics(diag, a, host_type, has_authority, opts)
  if (.is_whatwg(opts$url_standard)) {
    diag <- .diag_add(diag, has_userinfo, "invalid-credentials")
    diag <- .diag_add(
      diag, live & .has_invalid_url_unit(url), "invalid-URL-unit"
    )
  } else {
    diag <- .failed_row_diagnostics(diag, url, a, opts)
  }
  # The facts below are about schemes only general acceptance admits, or ride
  # the general parser (ADR 0012 D5). `facts$state` is NULL under web.
  if (identical(opts$scheme_acceptance, "general")) {
    diag <- .diag_add(
      diag, live & !facts$semantic_transform_eligible,
      "transform-skipped-ineligible-scheme"
    )
    diag <- .websocket_diagnostics(
      diag, a, live, has_userinfo, facts$state, opts
    )
    diag <- .scheme_diagnostics(diag, a, facts$state, general, opts)
  }
  list(host_type = host_type, diagnostics = diag)
}

# One `.HOST_TYPES` token per row, NA where the row failed. It reads the host as
# the standard's host model left it: an RFC reg-name, or the IPv4 address WHATWG
# coerces it to.
.host_type_vec <- function(a, live, opts) {
  host <- a$final_host
  has_host <- live & !is.na(host) & nzchar(host)
  is_ip <- has_host & !is.na(a$is_ip_host) & a$is_ip_host
  # A bracketed IPvFuture literal is an IP host (`.detect_ip_host_vec()`) of
  # neither address family, whatever its tail holds (`[v1.fe80::1]` has colons),
  # so it goes last (RURL-zniwbsdh).
  is_future <- is_ip & .state_bytes_test(host, .RFC3986_BRACKET_IPVFUTURE_RE)
  is_name <- has_host & !is_ip

  out <- rep(NA_character_, length(host))
  out[live & !has_host] <- "missing"
  out[is_name] <- "reg-name"
  out[is_name & .has_registrable_domain(a, is_name, opts)] <- "domain"
  out[is_ip] <- "ipv4"
  out[is_ip & .bytes_detect(host, ":", fixed = TRUE)] <- "ipv6"
  out[is_future] <- "ipvfuture"
  out
}

# Which of the `asked` rows have a registrable domain. Asked of pslr on every
# call, not read off the cached `domain_ascii`: with a pslr that cannot name its
# list (`.psl_default_identity()`), that one is as old as its cache entry, and
# the answer must follow `pslr::psl_use()`. An opaque host has none
# (`.general_hosts_opaque()`).
.has_registrable_domain <- function(a, asked, opts) {
  if (.general_hosts_opaque(opts)) {
    asked <- asked & !.is(a$route, "general")
  }
  out <- rep(FALSE, length(asked))
  if (any(asked)) {
    domain <- .psl_registered_domain(
      .psl_annotation_host_vec(a$final_host[asked]), opts$tld_source, "ascii",
      opts$engine
    )
    out[asked] <- !is.na(domain) & nzchar(domain)
  }
  out
}

# The `ipv4-*` and `ipv6-*` facts, keyed to the host the source spells, not the
# address read from it, and the same under both standards: a numeric reg-name
# under `rfc3986` has the tokens it would have under `whatwg`. A row without a
# parsed host has none, since its `input_host` is then the router's guess at a
# host inside a path.
.host_shape_diagnostics <- function(diag, a, host_type, has_authority) {
  diag <- .ipv4_host_diagnostics(
    diag, a$input_host, has_authority & host_type != "missing"
  )
  # A zone ID is a parse failure under both standards, and an IPvFuture literal
  # is never an IPv6 host (RURL-dxwsksor).
  .ipv6_host_diagnostics(
    diag, a$input_host, has_authority & host_type == "ipv6"
  )
}

# The two facts about a percent-escape in the path, the same under both
# standards: `encoded-reserved-path-byte` where the path keeps an escaped
# "/", "?" or "#" once its dot segments are resolved, and `encoded-dot-segment`
# where a segment is `.` or `..` with a dot written `%2e`. The second needs a
# path whose dot segments mean something: an opaque path has none, and a
# reference waits for its base (`.rendered_parts_vec()`).
#
# Byte mode (ADR 0019). The hex digit's case is spelled as a class: the wrappers
# refuse `(?i)`, and no non-ASCII code point folds to `e` or `f`. The end anchor
# is `\z`: a segment that ends in U+2028 or CR is not `%2e` (WHATWG URL,
# "single-dot URL path segment").
.path_diagnostics <- function(diag, path, live, facts, opts) {
  resolves <- live & facts$path_eligible & facts$route != "reference"
  reserved <- function(path) .bytes_detect(path, "%(?:2[Ff]|3[Ff]|23)")
  keeps <- live & .is(reserved(path), TRUE)
  dots <- which(keeps & resolves & .is(.bytes_detect(
    path, "(?:\\A|/)(?:\\.|%2[Ee]){1,2}(?:/|\\z)"
  ), TRUE))
  if (length(dots) > 0L) {
    keeps[dots] <- reserved(.normalize_path_vec(
      path[dots], "keep", opts$path_normalization, "keep", "none",
      path_identity = opts$path_identity
    ))
  }
  diag <- .diag_add(diag, keeps, "encoded-reserved-path-byte")
  .diag_add(
    diag, resolves & .bytes_detect(
      path,
      "(?:\\A|/)(?:%2[Ee]|\\.%2[Ee]|%2[Ee]\\.|%2[Ee]%2[Ee])(?:/|\\z)"
    ),
    "encoded-dot-segment"
  )
}

# A port against its scheme's default (`.SCHEME_DEFAULT_PORTS`), whatever
# `port_handling` presents. A scheme without a default never matches, so any
# port on it is a non-default one (RURL-qdlvldts).
.port_diagnostics <- function(diag, a, live) {
  has_port <- live & !is.na(a$raw_port)
  default <- .scheme_default_port_vec(a$raw_scheme)
  is_default <- has_port & !is.na(default) & a$raw_port == default
  diag <- .diag_add(diag, is_default, "explicit-default-port")
  .diag_add(diag, has_port & !is_default, "non-default-port")
}

# What WHATWG's input steps changed in a row, and the one fact about what its
# host parser let through. None fires under `rfc3986`, which has no such step.
#
#   invalid-reverse-solidus    a "\" was read as "/" (RURL-ledntyab)
#   host-depends-on-parser     that "\" ends the host, with an "@" behind it
#                              (#77)
#   control-char-stripped      step 1 removed a tab, LF or CR (RURL-tyetpjym)
#   leading-trailing-stripped  step 1 cut C0 controls or spaces off an end, a
#                              tab, LF or CR there included (RURL-yvxpanix)
#   host-charset-shimmed       the host holds a code point of
#                              `.WEB_HOST_GAP_BYTES`, literal or decoded. The
#                              shim of ADR 0009 is gone (ADR 0013); the public
#                              token kept its name.
.input_step_diagnostics <- function(diag, a, live) {
  diag <- .diag_add(
    diag, live & a$backslash_rewritten, "invalid-reverse-solidus"
  )
  has_host <- !is.na(a$final_host) & nzchar(a$final_host)
  diag <- .diag_add(
    diag, live & has_host & a$host_in_doubt, "host-depends-on-parser"
  )
  diag <- .diag_add(
    diag, live & a$control_char_stripped, "control-char-stripped"
  )
  diag <- .diag_add(
    diag, live & a$leading_trailing_stripped, "leading-trailing-stripped"
  )
  .diag_add(diag, live & a$host_charset_shimmed, "host-charset-shimmed")
}

# The DNS-length and UTS #46 facts of a host name (RURL-vowqpmdg), read off the
# parsed host by `.punycoder_host_probe()` (R/domain.R), the same under both
# standards: an invalid ACE label parses under `whatwg`, whose domain parser
# runs with beStrict = false, as it does in an RFC 3986 reg-name (RUL-023). An
# IP literal is not probed: `use_std3` would flag its "[" and ":".
.domain_diagnostics <- function(diag, a, host_type, has_authority, opts) {
  host <- a$final_host
  host[!(has_authority & host_type %in% c("domain", "reg-name"))] <-
    NA_character_
  if (!.is_whatwg(opts$url_standard)) {
    host <- .decoded_reg_name(host)
  }
  probe <- .punycoder_host_probe(host)
  tokens <- c(
    label_too_long = "domain-label-too-long",
    name_too_long = "domain-name-too-long",
    empty_label = "domain-empty-label",
    hyphen_violation = "domain-hyphen-violation",
    std3_violation = "domain-std3-violation",
    invalid_ace_label = "domain-invalid-ace-label"
  )
  for (fact in names(tokens)) {
    diag <- .diag_add(diag, probe[[fact]], tokens[[fact]])
  }
  diag
}

# The name that an RFC 3986 reg-name holds: its triplets decoded and its full
# stops as dots, as `domain` reads it (RFC 3986 section 3.2.2; RUL-046, #118).
# One that decodes to no UTF-8 stays as written.
.decoded_reg_name <- function(host) {
  name <- .bytes_replace(
    .psl_annotation_host_vec(host), .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE
  )
  name[is.na(name)] <- host[is.na(name)]
  name
}

# WHATWG's `invalid-URL-unit` covers a malformed `%`-escape and a non-URL code
# point. A selected fact, not a validation engine (ADR 0012 D5): a `%` without
# two hex digits, or an ASCII character that is clearly no URL code point.
# Backslash and C0 controls have tokens of their own. Byte mode (ADR 0019); PCRE
# has no `\u` escape, so U+0060 is a literal.
.has_invalid_url_unit <- function(url) {
  .bytes_detect(url, "%(?![0-9A-Fa-f]{2})") |
    .bytes_detect(url, "[ \"<>`{}|^]")
}

# The reason an `rfc3986` row failed, where one thing alone failed it. Each
# candidate row has a twin with only that thing repaired, and the token fires
# where the twin parses under the same options. A row that fails for another
# reason too has a failing twin, since naming one reason would mislead.
#
#   unicode-outside-rfc3986-uri  directly written non-ASCII (RUL-030; RFC 3986
#                                sections 2, 2.5 and 3.2.2). The twin writes
#                                each such octet as its triplet, which is the
#                                advice the token gives.
#   port-out-of-integer-range    a port above 2147483647 (RUL-036). RFC 3986
#                                section 3.2.3 admits any `*DIGIT`, but the
#                                `port` column is an R integer: a declared
#                                limit, not a syntax verdict. The twin's port is
#                                `0`.
.failed_row_diagnostics <- function(diag, url, a, opts) {
  failed <- which(a$null_row & !is.na(url))
  if (length(failed) == 0L) {
    return(diag)
  }
  twins <- list(
    `unicode-outside-rfc3986-uri` = .ascii_twin(url[failed]),
    `port-out-of-integer-range` = .port_overflow_twin(
      url[failed], bare = .read_as_bare_host(a, opts)[failed]
    )
  )
  for (token in names(twins)) {
    twin <- twins[[token]]
    asked <- which(!is.na(twin))
    if (length(asked) > 0L) {
      parsed <- !._parse_stage_a_vec(twin[asked], opts)$null_row
      hit <- rep(FALSE, length(url))
      hit[failed[asked[parsed]]] <- TRUE
      diag <- .diag_add(diag, hit, token)
    }
  }
  diag
}

# The twin of each URL that holds directly written non-ASCII, with those octets
# percent-encoded; NA for every other URL.
.ascii_twin <- function(url) {
  asked <- which(!is.na(.rfc3986_generic_uri_ok(url)$diagnostic))
  out <- rep(NA_character_, length(url))
  out[asked] <- vapply(
    url[asked], .web_escape_high_bytes, character(1), USE.NAMES = FALSE
  )
  out
}

# Which rows inference read as a bare host behind an `http://` of its own, so
# that their authority starts the string. A scheme-shaped `host:port` is one
# unless the general parser got it: it reads a scheme and a rootless path there
# (RUL-014).
.read_as_bare_host <- function(a, opts) {
  bare <- identical(opts$scheme_policy, "infer") & !a$is_scheme_relative &
    (!a$looks_like_protocol | a$looks_like_host_port)
  if (identical(opts$scheme_acceptance, "general")) {
    bare <- bare & !.is(a$route, "general")
  }
  bare
}

# RFC 6455 section 3 forbids a fragment and a userinfo in a `ws:` or `wss:` URL.
# Told under `whatwg` only.
.websocket_diagnostics <- function(diag, a, live, has_userinfo, state, opts) {
  is_ws <- live & .is_whatwg(opts$url_standard) &
    .ascii_tolower(a$raw_scheme) %in% c("ws", "wss")
  diag <- .diag_add(
    diag, is_ws & state$fragment_kind != "absent", "ws-fragment-forbidden"
  )
  .diag_add(diag, is_ws & has_userinfo, "ws-userinfo-forbidden")
}

# The facts about one scheme's own rules, for the rows the general parser read
# (`general`). `state` is their recorded state, which tells an empty part from
# an absent one.
.scheme_diagnostics <- function(diag, a, state, general, opts) {
  scheme <- .ascii_tolower(a$raw_scheme)
  path <- a$raw_path
  has_fragment <- state$fragment_kind != "absent"

  # RFC 6068 section 2: SHOULD NOT have a fragment.
  diag <- .diag_add(
    diag, general & scheme == "mailto" & has_fragment,
    "mailto-fragment-discouraged"
  )
  # RFC 2397: the comma is mandatory.
  has_comma <- .is(.bytes_detect(path, ",", fixed = TRUE), TRUE)
  diag <- .diag_add(
    diag, general & scheme == "data" & !has_comma, "data-missing-comma"
  )
  # RFC 3966: a local number, one without a leading "+", needs the
  # `;phone-context=` parameter, whose name ignores case. Each letter is an
  # ASCII class (ADR 0019); no non-ASCII code point folds to one of them.
  tel_ok <- .is(startsWith(path, "+"), TRUE) | .is(.bytes_detect(
    path, ";[Pp][Hh][Oo][Nn][Ee]-[Cc][Oo][Nn][Tt][Ee][Xx][Tt]="
  ), TRUE)
  diag <- .diag_add(
    diag, general & scheme == "tel" & !tel_ok, "tel-missing-phone-context"
  )
  if (.is_whatwg(opts$url_standard)) {
    return(diag)
  }
  # `file:` rows are general ones under `rfc3986` only (RURL-obsweger): a path
  # that is not absolute; a userinfo, which RFC 8089 has only in the
  # non-normative appendices E.1 and F; and a port, query or fragment, which it
  # never mentions, so they come from the generic syntax alone.
  is_file <- general & scheme == "file"
  diag <- .diag_add(
    diag, is_file & state$rfc_path_form %in% c("rootless", "empty"),
    "file-non-absolute-path"
  )
  diag <- .diag_add(
    diag, is_file & a$authority_userinfo, "file-userinfo-extension"
  )
  .diag_add(
    diag,
    is_file & (state$query_kind != "absent" | has_fragment |
                 !is.na(state$port)),
    "file-component-outside-rfc8089"
  )
}

# --- IPv4 host shape diagnostics ---------------------------------------------

# A part of a host that is no IPv4 number: at the start or after a dot, a part
# that is not all-decimal or 0x-hex digits followed by a dot or the true end. A
# host without one is an IPv4 attempt, as in the Phase-1 classifier's `ipv4ish`
# test, which keeps ICU's `$`. WHATWG reads a bare `0x` prefix as zero, so the
# hex digit run may be empty. The search is linear in the host, where the
# repeated group it inverts was the backtracking shape RURL-rrumztrf removed.
# Byte mode (ADR 0019).
.RE_IPV4ISH_BAD_PART <-
  "(?:^|\\.)(?!(?:0[xX][0-9a-fA-F]*|[0-9]+)(?:\\.|\\z))"

# Parse one IPv4 part to its numeric value (as a double, so 32-bit values stay
# exact) honoring the WHATWG radix rules: `0x`/`0X` prefix -> hex, a leading
# `0` on a multi-digit part -> octal, else decimal. Returns NA for a digit
# outside the detected radix (e.g. the `8` in octal `08`).
.parse_ipv4_part_value <- function(part) {
  if (grepl("^0[xX]", part)) {
    digits <- sub("^0[xX]", "", part)
    base <- 16
  } else if (grepl("^0[0-9]+$", part)) {
    digits <- part
    base <- 8
  } else {
    digits <- part
    base <- 10
  }
  chars <- strsplit(digits, "", fixed = TRUE)[[1]]
  vals <- match(.ascii_toupper(chars), c(0:9, "A", "B", "C", "D", "E", "F")) - 1
  if (length(vals) == 0L) {
    return(0)
  }
  if (anyNA(vals) || any(vals >= base)) {
    return(NA_real_)
  }
  Reduce(function(acc, d) acc * base + d, vals, 0)
}

# Each host as the numeric-host test reads it, so that a number is told by its
# shape however it is written: percent-decoded, its full stops and digits mapped
# as UTS #46 maps them, and without the one trailing dot WHATWG's "ends in a
# number" checker drops. NA where the host does not decode or map.
#
# Every host is read so, a reg-name under `rfc3986` and the opaque host of
# `ssh:` under `whatwg` included, though neither standard reads those as
# numbers: the facts are about the spelling, and a client may.
#
# The mapping runs only where it can matter. It gives every ASCII byte back, in
# lower case at most, so a host that holds one outside an IPv4 number's own, as
# most IDNs do (`bücher.de`), maps to no number.
.ipv4_candidate_vec <- function(host) {
  host <- .psl_annotation_host_vec(host)
  asked <- which(
    .bytes_detect(host, .NON_ASCII_BYTE) &
      !.bytes_detect(host, "(?![0-9A-Fa-fXx.])[\\x01-\\x7f]")
  )
  # The full stops go first, as in `.apply_host_standard_model_vec()`: punycoder
  # 1.3.0 refuses the empty last label a mapped one leaves.
  host[asked] <- .whatwg_domain_to_ascii(.bytes_replace(
    host[asked], .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE
  ))
  .bytes_replace(host, "\\.\\z", "")
}

# Which `ipv4-*` token holds for each host of `.ipv4_candidate_vec()`: a named
# list of logical columns, in .URL_DIAGNOSTICS order. A host that is no IPv4
# attempt, or a canonical dotted quad, has none. The tokens are independent
# facts: an octal part is at once octal, leading-zero and non-decimal.
.ipv4_shape_facts <- function(host) {
  attempt <- which(!is.na(host) & !.bytes_detect(host, .RE_IPV4ISH_BAD_PART))
  parts <- strsplit(host[attempt], ".", fixed = TRUE)
  k <- lengths(parts)
  part <- as.character(unlist(parts))
  row <- rep(seq_along(k), k)
  # TRUE for each host with a part `hit` holds for.
  any_part <- function(hit) seq_along(k) %in% row[hit]

  hex <- any_part(grepl("^0[xX]", part))
  # A leading-zero decimal-looking part (010, 0177, 08) is an octal attempt.
  octal <- any_part(grepl("^0[0-9]+$", part))
  # Out of range is only meaningful for 2 to 4 parts: a whole-host number is a
  # valid shorthand, and more parts are no IPv4 address at all. Each part but
  # the last holds one octet; the last fills the octets that are left.
  most <- rep(255, length(part))
  most[cumsum(k)] <- 256^(5 - k) - 1
  asked <- which(k[row] %in% 2:4)
  distinct <- unique(part[asked])
  value <- vapply(distinct, .parse_ipv4_part_value, 1)
  value <- value[match(part[asked], distinct)]
  over <- any_part(asked[which(value > most[asked])])

  facts <- list(
    `ipv4-number-form` = k == 1L,
    `ipv4-non-dotted` = k == 1L & !hex & !octal,
    `ipv4-short-form` = k > 1L & k < 4L,
    `ipv4-non-decimal` = hex | octal,
    `ipv4-octal` = octal,
    `ipv4-leading-zero` = octal,
    `ipv4-out-of-range` = over
  )
  lapply(facts, function(hit) seq_along(host) %in% attempt[hit])
}

# Push the ipv4-* facts onto the `mask` rows of `diag`, one .diag_add() call
# per token, so the cost grows with the rows and not with their square (#50).
.ipv4_host_diagnostics <- function(diag, input_host, mask) {
  rows <- which(mask)
  facts <- .ipv4_shape_facts(.ipv4_candidate_vec(input_host[rows]))
  for (token in names(facts)) {
    hit <- rep(FALSE, length(diag))
    hit[rows] <- facts[[token]]
    diag <- .diag_add(diag, hit, token)
  }
  diag
}

# --- IPv6 host diagnostics ---------------------------------------------------

# Push the two ipv6-* facts onto the `mask` rows of `diag`. `input_host` is the
# bracketed source token. Both facts are complete: each fires on every masked
# row its predicate holds for.
#   - ipv6-non-canonical: the source text is not the WHATWG IPv6 serialization
#     of the address (RFC 5952 section 4; never the section 5 mixed form).
#     The serializer is the one the whatwg arm already renders hosts with.
#   - ipv6-embedded-ipv4: raddr names an IPv4 embedding. The address ranges
#     are raddr's (ADR 0018 D1); rurl only projects the fact. raddr reads
#     the serializer's output, so the reading cannot differ between arms. A
#     literal the serializer cannot read comes back unchanged, and raddr then
#     reads the source; no literal the host model calls IPv6 does that.
.ipv6_host_diagnostics <- function(diag, input_host, mask) {
  mask[is.na(mask)] <- FALSE
  if (!any(mask)) {
    return(diag)
  }
  canonical <- rep(NA_character_, length(input_host))
  canonical[mask] <- .serialize_whatwg_ipv6_hosts_vec(input_host[mask])
  diag <- .diag_add(
    diag, mask & input_host != canonical, "ipv6-non-canonical"
  )

  kind <- rep(NA_character_, length(input_host))
  # The address inside the brackets, cut in bytes (ADR 0019). The cut drops
  # one byte at each end, so it runs only where those bytes are the ASCII
  # "[" and "]"; any other token gives raddr NA, never a split code point.
  inner <- canonical[mask]
  framed <- !is.na(inner) & startsWith(inner, "[") & endsWith(inner, "]")
  cut <- rep(NA_character_, length(inner))
  cut[framed] <- .bytes_cut(
    inner[framed], 2L, .byte_length(inner[framed]) - 1L
  )
  addr <- raddr::addr_whatwg(cut)
  kind[mask] <- as.character(raddr::addr_embedded_kind(addr))
  .diag_add(diag, mask & !is.na(kind), "ipv6-embedded-ipv4")
}

# --- Metadata pipeline -------------------------------------------------------

# The host type and the diagnostics of each URL under the validated `opts`: a
# list of `host_type` (a character vector) and `diagnostics` (a list of
# character vectors). Separate from the 14 parse columns, which it never widens
# (ADR 0006).
#
# Each distinct URL is described once.
._url_metadata_vec <- function(url, opts) {
  rows <- .cached_rows(url, opts)
  a <- rows$columns
  facts <- .row_facts_vec(a, !a$null_row, opts)
  meta <- .derive_url_metadata_vec(a, facts, opts, rows$uniq)
  lapply(meta, function(column) column[rows$pos])
}

# The Stage A rows of `url` for the helpers that describe a URL. They come from
# the cache the parse fills, and go into it where they are new, so a URL parsed
# before under the same Stage A options is not parsed again. The input boundary
# (RURL-cwzickqy) is `._stage_a_rows_cached()`'s. Attributes go because that
# deduplicates, and `unique()` reads a matrix by row.
.cached_rows <- function(url, opts) {
  attributes(url) <- NULL
  ._stage_a_rows_cached(url, opts)
}
