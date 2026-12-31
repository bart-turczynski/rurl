# Parsing phases: the decomposed helpers behind the parse engine.
#
# ---------------------------------------------------------------------------
# Each phase owns one normalization step. The `*_vec` functions are the real,
# vectorized implementation: they accept and return length-n column vectors
# (options are validated scalars per call, so every switch()/if hoists OUTSIDE
# the vector ops -- each phase is straight-line vectorized code selected once).
# The vector engine chains them in two stages (parse.R): ._parse_stage_a_vec()
# runs the option-independent, cacheable phases and ._parse_stage_b_vec() runs
# the presentation phases over the cached Stage A columns.
#
# The per-phase unit tests (test-parse-phases.R) call these functions directly.
# `.parse_web_url_one()` reads one URL at a time; `.read_web_rows()` (R/route.R)
# loops over the web rows and makes the raw columns.
# ---------------------------------------------------------------------------

# Byte-mode spellings of the two ICU regex behaviors the boolean and
# replacement calls in this file had, and keep, since they moved off stringi
# (RURL-oahhlnvf, ADR 0019). R/strings-base.R refuses a bare `$`, so a
# pattern names the end it means.
#
# `.ICU_END` is ICU's `$` outside multiline mode: the true end of the input,
# or the point before a final line terminator (LF, VT, FF, CR, CRLF, U+0085,
# U+2028 or U+2029, spelled as UTF-8 bytes). `\z` is the true end only. A
# site whose class before the anchor absorbs every terminator writes `\z`,
# which is then the same; the rest write `.ICU_END`, so a row such as
# "1.2.3.4\n" keeps the reading it had. The lookbehind refuses the point
# between the CR and LF of a final CRLF, which ICU's `$` does not take: CRLF
# is one terminator.
.ICU_END <- paste0(
  "(?=(?:\\r\\n|[\\n\\x0b\\x0c\\r]|\\xc2\\x85|\\xe2\\x80[\\xa8\\xa9])?\\z)",
  "(?!(?<=\\r)\\n)"
)

# Only tests of a HOST read a line terminator that way. In the rest of a URL a
# raw U+000B, U+000C, U+0085, U+2028 or U+2029 is data like any other code
# point: WHATWG percent-encodes it in a path and in an opaque host, and fails
# it in the host of a special scheme (WHATWG URL sections 3.5 and 4.4; #68). So
# the cuts between its parts and the tests of a path run to the true end, with
# `(?s)`, a negated class or `\z`, and never with a `.` or a `$` that stops at
# a line.
#
# PCRE's match limit counts each retry of a group or an assertion after a repeat
# gives back a byte, so a repeat here is possessive, or is followed by a literal
# its class excludes (PCRE then makes it possessive), or ends the match; a
# repeat that may give back must not be retried at every byte. Each iteration of
# a repeated group counts too, so a group is not repeated once per delimiter of
# the row. Every cut and test below is linear in the row and stays under the
# limit at any length (RURL-atlidhyh).

# A line terminator, and the same at the true end.
.ICU_TERMINATOR <- paste0(
  "(?:\\r\\n|[\\n\\x0b\\x0c\\r]|\\xc2\\x85|\\xe2\\x80[\\xa8\\xa9])"
)
.ICU_FINAL_TERMINATOR <- paste0(.ICU_TERMINATOR, "\\z")

# A terminator that is not the final one: one not followed by the true end.
# The atomic group takes a CRLF whole, so its CR is never read as a
# terminator of its own.
.ICU_INNER_TERMINATOR <- paste0(
  "(?>\\r\\n?|[\\n\\x0b\\x0c]|\\xc2\\x85|\\xe2\\x80[\\xa8\\xa9])(?!\\z)"
)

# Where an authority ends: the first "/", "?" or "#", to the end of the row.
.FROM_PATH_DELIM <- "(?s)[/?#].*\\z"

# The last "@" and what follows it. The only "@" from which "@"-free bytes run
# to the end is the last one. An anchored `\A(?s:.)*@` ran to the end and gave
# the row back byte by byte to reach that "@", and past ~1e7 bytes hit PCRE's
# match limit (RURL-atlidhyh); unanchored, each start is a fresh match and the
# possessive run gives nothing back.
.FROM_LAST_AT <- "@[^@]*+\\z"

# A leading "[" through the first "]".
.ICU_BRACKET_HEAD <- "\\A\\[[^\\]]*+\\]"

# What follows the last "@" of each authority: its host and port. All of it
# where there is no "@".
.after_last_at <- function(authority) {
  at <- .bytes_locate(authority, .FROM_LAST_AT)[, "start"]
  has <- which(!is.na(at))
  authority[has] <- .bytes_cut(
    authority[has], at[has] + 1L, .Machine$integer.max
  )
  authority
}

# A whole run of C0 controls and spaces, for a trailing trim: the pattern
# appends the end it means. The lookbehind lets the run start only where a
# run starts, and the run is possessive. A shorter run from the same start
# ends before a run byte, which no end follows: every ASCII line terminator
# is a run byte, and U+0085, U+2028 and U+2029 can only follow the whole run.
# So the match is the one `[\x00-\x20]+` found, but where that pattern was
# tried at each byte of an inner run and gave the rest back byte by byte,
# quadratic in the run and over PCRE's match limit past ~1e7 bytes
# (RURL-atlidhyh), this is tried once per run and gives nothing back.
.C0_SPACE_RUN <- "(?<![\\x00-\\x20])[\\x00-\\x20]++"

# The ICU `sub("^(\\[[^\\]]*\\]).*$", "\\1", x)`: a bracketed host, without
# what follows it on its line. `[^\]]*` may cross a terminator; `.*$` then
# needs the rest to be one line, and the final terminator stays.
.icu_cut_after_bracket <- function(x) {
  .bytes_check_input(x)
  out <- x
  m <- regexpr(.ICU_BRACKET_HEAD, x, perl = TRUE, useBytes = TRUE)
  hit <- !is.na(m) & m > 0L
  if (any(hit)) {
    len <- attr(m, "match.length")[hit]
    xs <- x[hit]
    rest <- .bytes_cut(xs, len + 1L, .Machine$integer.max)
    ok <- !grepl(.ICU_INNER_TERMINATOR, rest, perl = TRUE, useBytes = TRUE)
    fin <- regexpr(.ICU_FINAL_TERMINATOR, rest, perl = TRUE, useBytes = TRUE)
    final <- ifelse(fin > 0L, .bytes_cut(rest, fin, .Machine$integer.max), "")
    xs[ok] <- paste0(.bytes_cut(xs[ok], 1L, len[ok]), final[ok])
    out[hit] <- xs
  }
  .bytes_utf8(out)
}

# The WHATWG forbidden domain code points (`.WHATWG_FORBIDDEN_HOST_CP`,
# R/utils.R) as a byte-mode class: the same ASCII set, with the ICU `\u`
# escapes PCRE does not read written as `\x`.
.WHATWG_FORBIDDEN_HOST_CP_BYTES <- "[\\x01-\\x1f\\x7f #%/:<>?@\\[\\]\\\\^|]"

# A byte outside 0x01-0x7F: the byte-mode form of the ICU class
# `[^\u0001-\u007f]`. On valid UTF-8 the two find the same rows; ICU read an
# undecodable octet as U+FFFD, which is non-ASCII too.
.NON_ASCII_BYTE <- "[^\\x01-\\x7f]"

# One part of a host that is not an IPv4-attempt number: at the start or
# after a dot, a part that is not `0x` + hex digits or decimal digits
# followed by a dot or ICU's end. A host is an IPv4 attempt when no such part
# exists (`.classify_input_host_vec()`, RURL-rrumztrf).
.IPV4ISH_BAD_PART <- paste0(
  "(?:^|\\.)(?!(?:0[xX][0-9a-fA-F]*+|[0-9]++)(?:\\.|", .ICU_END, "))"
)

# A last path segment that is an index page, with an optional trailing "/": the
# rows `index_page_handling = "strip"` hands to `._strip_index_page()`. That is
# `index` or `default` with an ending that servers use for one, and nothing
# behind it: `index.xml` is a feed and `index.html.bak` a copy (#126). The help
# of the option lists the endings. The letters are classes of both ASCII cases,
# since `(?i)` asks the session's locale. A raw line separator in the path is
# data (#68), so the end is `\z`.
.INDEX_PAGE_NAME <- .either_case(paste0(
  "(?:index|default)[.]",
  "(?:html?|xhtml|shtml|php[3-8]?|phtml|aspx?|jsp|jsf|do|cfm|cgi|pl|py)"
))
.INDEX_PAGE_TAIL <- paste0("/", .INDEX_PAGE_NAME, "/?\\z")
.INDEX_PAGE_SEGMENT <- paste0("\\A", .INDEX_PAGE_NAME, "\\z")

# A host bracketed end to end: the ICU `^\[.*\]$`, with ICU's `.` and `$`
# (`.serialize_whatwg_ipv6_host()`). ICU's `.*` holds no terminator, so a
# row has that shape when it starts with "[", this closing "]" matches, and
# `.ICU_INNER_TERMINATOR` does not.
.IPV6_BRACKETED_SHAPE <- paste0("\\]", .ICU_END)

# The per-host patterns of `.detect_ip_host_vec()`,
# `.host_ends_in_number_vec()` and `.serialize_whatwg_ipv6_hosts_vec()`, each
# ending at ICU's `$`. A canonical IPv4 octet is 0..255 with no leading zero
# (rejects 00, 01, 007, 010).
.ICU_IPV4_OCTET <- "(25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9][0-9]|[0-9])"
.ICU_IPV4_CANONICAL <- paste0(
  "^", .ICU_IPV4_OCTET, "(?:\\.", .ICU_IPV4_OCTET, "){3}", .ICU_END
)
# `.ICU_IPV6_IPV4_TAIL` was the ICU `^\[?([0-9a-fA-F:]+:)<quad>\]?$`. The
# dotted quad holds no ":", so its first octet is the digits after the last
# ":" of the hex-and-colon run, up to the first "."; the run is taken whole,
# possessively, and a lookbehind checks that it ends in ":" and a canonical
# octet, with a run byte before the ":". Retrying the quad after every
# earlier ":" hit PCRE's match limit on a host of millions of groups, and an
# atomic `(?>[0-9a-fA-F:]+:)` still gave a long last group back byte by byte
# (RURL-atlidhyh). Each lookbehind branch is fixed-length, which every PCRE
# release accepts.
.ICU_IPV6_RUN_BYTE <- "[0-9a-fA-F:]"
.ICU_IPV6_RUN_ENDS_IN_OCTET <- paste0(
  "(?<=",
  paste0(.ICU_IPV6_RUN_BYTE, ":",
         c("25[0-5]", "2[0-4][0-9]", "1[0-9][0-9]", "[1-9][0-9]", "[0-9]"),
         collapse = "|"),
  ")"
)
.ICU_IPV6_IPV4_TAIL <- paste0(
  "^\\[?", .ICU_IPV6_RUN_BYTE, "++", .ICU_IPV6_RUN_ENDS_IN_OCTET,
  "(?:\\.", .ICU_IPV4_OCTET, "){3}\\]?", .ICU_END
)
.ICU_IPV6_HEX_SHAPE <- paste0("^\\[?[0-9a-fA-F:]++\\]?", .ICU_END)
.ICU_IPV6_SERIALIZABLE <- paste0("^\\[[0-9A-Fa-f:.]++\\]", .ICU_END)
.ICU_TRAILING_DOT <- paste0("\\.", .ICU_END)
# The dotted-quad tail of a bracketed IPv6 host, matched whole. The ICU
# capture it replaces was `^(.*:)(<quad>)$`; the quad holds no ":", so it can
# only follow the last ":". `.whatwg_ipv6_fold_quad()` cuts at the last
# ":" and tests the rest against this pattern. In one regex, an atomic
# `(?>.*:)` gave bytes back to the last ":" one by one (RURL-yqmoztoj), and
# possessive `(?:[^:]*+:)++` counted a step per ":", so both hit PCRE's
# match limit on a host of ~1e7 bytes (RURL-rweowcfz).
.IPV6_QUAD_TAIL <- paste0(
  "\\A", .ICU_IPV4_OCTET, "\\.", .ICU_IPV4_OCTET, "\\.",
  .ICU_IPV4_OCTET, "\\.", .ICU_IPV4_OCTET, "\\z"
)
.ICU_NUMBER_LAST_LABEL <- paste0(
  "(?:\\A|\\.)(?:[0-9]++|0[xX][0-9a-fA-F]*+)", .ICU_END
)

# `.bytes_detect()` and `.bytes_replace()` for a pattern that is a constant of
# this file. They skip `.bytes_check_pattern()`, whose first walk over the bytes
# of a long pattern such as `.ICU_IPV6_IPV4_TAIL` costs more than the match in
# the per-host helpers; tests/testthat/test-stringi-bool-parse-phases.R runs
# each constant passed here through that check instead. The rest is the
# wrappers' own handling: the input check, NA in and NA out, and a result
# declared UTF-8.
.const_detect <- function(x, re) {
  .bytes_check_input(x)
  out <- grepl(re, x, perl = TRUE, useBytes = TRUE)
  out[is.na(x)] <- NA
  out
}
.const_replace <- function(x, re, replacement) {
  .bytes_check_input(x)
  .bytes_utf8(sub(re, replacement, x, perl = TRUE, useBytes = TRUE))
}
# `.bytes_split_fixed(s, sep, keep_trailing_empty = TRUE)[[1L]]` for one
# non-NA string and a constant separator, without the separator check, for
# the per-host IPv6 serializer. The trailing-field rule is the wrapper's: a
# trailing empty field and `""` -> `""` survive, as `stri_split_fixed()`
# gave (ADR 0005), and the dropped field is found by counting bytes.
.const_split_keep_trailing <- function(s, sep) {
  .bytes_check_input(s)
  p <- strsplit(s, sep, fixed = TRUE, useBytes = TRUE)[[1L]]
  used <- sum(nchar(p, type = "bytes")) + length(p) * nchar(sep, type = "bytes")
  if (nchar(s, type = "bytes") == used) {
    p <- c(p, "")
  }
  .bytes_utf8(p)
}

# Each ASCII letter of `x` as a two-case class, `http` -> `[Hh][Tt][Tt][Pp]`.
# Byte mode does no case-insensitive matching (ADR 0019, decision 2). `x` is
# ASCII letters and digits only, here the special-scheme names.
.ascii_letter_classes <- function(x) {
  vapply(x, function(w) {
    ch <- strsplit(w, "", fixed = TRUE)[[1L]]
    up <- chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", ch)
    lo <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", ch)
    paste(ifelse(up == lo, ch, paste0("[", up, lo, "]")), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

# Phase 1 helper (vector): classify the host token of each raw input for the
# host-shape gate. rurl only fabricates a scheme for URL-shaped input, so we
# must isolate and inspect the host before the web parse. Returns, per element:
#   has_userinfo    - an '@' appears in the authority (user[:pass]@host)
#   is_localhost    - the bare host is an allowlisted single-label host
#   is_dotted_name  - >= 2 non-empty dot-separated labels (example.com, a.b.c)
#   is_ipish        - the host is an IP *attempt*: all-decimal / 0x-hex / octal
#                     / short-form groups, or anything containing ':' (IPv6)
#   is_canonical_ip - a valid IPv4 dotted-quad, bracketed IPv6 or bracketed
#                     RFC 3986 IPvFuture per the strict detector (rejects
#                     leading-zero octets and coerced forms). It exempts the
#                     row from the `bad_ip` reject and makes it `host_like`
#                     for scheme inference; only the rfc3986 parsers then
#                     accept an IPvFuture (RURL-zniwbsdh)
# Purely a function of the input string; used to drive rejection in Phase 1.
.classify_input_host_vec <- function(url) {
  # Strip a leading "scheme://" or scheme-relative "//", then the path/query/
  # fragment, to isolate the authority (userinfo + host + port).
  # The first of those ends the authority, whatever stands behind it: a raw line
  # separator in a path is path text (WHATWG URL section 4.4, path state; #68).
  # Byte mode (ADR 0019).
  s <- .bytes_replace(url, "^[a-zA-Z][a-zA-Z0-9+.-]*://", "")
  s <- .bytes_replace(s, "^//", "")
  authority <- .bytes_replace(s, .FROM_PATH_DELIM, "")

  has_userinfo <- .bytes_detect(authority, "@", fixed = TRUE)
  has_userinfo[is.na(has_userinfo)] <- FALSE

  # Host = authority after any userinfo, minus the port. Bracketed IPv6 keeps
  # its "[...]"; otherwise drop a single trailing ":port". `startsWith()`, not
  # stri_startswith_fixed(), which reads past a U+FEFF that starts its input
  # (see .starts_with_bom()): a host led by the mark is not bracketed
  # (RURL-opwjlnla).
  host_ui <- .after_last_at(authority)
  bracketed <- startsWith(host_ui, "[")
  bracketed[is.na(bracketed)] <- FALSE
  # `[^:]*` takes every line terminator, so `\z` reads as ICU's `$` did. The
  # run is possessive: a shorter run never reaches `\z`, and giving it back
  # byte by byte after each earlier ":" hit PCRE's match limit on a long row
  # (RURL-atlidhyh).
  host_token <- ifelse(
    bracketed,
    .icu_cut_after_bracket(host_ui),
    .bytes_replace(host_ui, ":[^:]*+\\z", "")
  )

  host_lower <- .ascii_tolower(host_token)
  is_localhost <- host_lower %in% .SPECIAL_SINGLE_LABEL_HOSTS

  # Two or more non-empty dot-separated labels. A linear check, not the
  # repeated group `^[^.]+(\.[^.]+)+$`: ICU's backtrack stack overflowed on a
  # host of about 4e5 labels and threw for the whole vector (RURL-rrumztrf).
  # A dot, and no empty label: none first, last or doubled. `[^.]` took a line
  # terminator too, so ICU's `$` added nothing there.
  is_dotted_name <- .bytes_detect(host_token, ".", fixed = TRUE) &
    !.bytes_detect(host_token, "^\\.|\\.\\.|\\.\\z")
  is_dotted_name[is.na(is_dotted_name)] <- FALSE

  # inet_aton / WHATWG IPv4 attempts: dotted groups each all-decimal or 0x-hex
  # (12345, 0x7f000001, 0x, 017700000001, 192.168, 1.2.3.4, 256.1.1.1,
  # 1.2.3.4.5), plus any ':' host (IPv6, incl. bracketed). WHATWG's IPv4
  # number parser treats a bare "0x" prefix as zero after stripping the prefix.
  # Read as the inverted search for one bad part, linear in the host, where
  # the repeated group `^(...)(\.(...))*$` overflowed ICU's backtrack stack on
  # a many-label host (RURL-rrumztrf). A part starts at the start or after a
  # dot, and must be a number followed by a dot or ICU's end (`.ICU_END`).
  ipv4ish <- !.bytes_detect(host_token, .IPV4ISH_BAD_PART)
  ipv4ish[is.na(ipv4ish)] <- FALSE
  ipv6ish <- .bytes_detect(host_token, ":", fixed = TRUE)
  ipv6ish[is.na(ipv6ish)] <- FALSE
  is_ipish <- ipv4ish | ipv6ish

  # Canonical per the strict detector (Phase 5): rejects leading-zero octets,
  # out-of-range/wrong-arity, and integer/hex/octal coercion; accepts 1.2.3.4
  # and [::1].
  is_canonical_ip <- .detect_ip_host_vec(host_token)

  list(
    has_userinfo = has_userinfo,
    is_localhost = is_localhost,
    is_dotted_name = is_dotted_name,
    is_ipish = is_ipish,
    is_canonical_ip = is_canonical_ip,
    # Original (pre-parse) host token and the IPv4-attempt flag, surfaced for
    # the url_standard host model (RURL-luwvkwhd): the web parser coerces
    # numeric IPv4
    # forms itself, so the model reads the original token to keep an RFC 3986
    # reg-name uncoerced and to compute shape-keyed diagnostics.
    host_token = host_token,
    is_ipv4ish = ipv4ish
  )
}

# Phase 1 helper (vector): WHATWG literal backslash-as-slash recognition
# (RURL-ledntyab, PRD v2 D2, §5.2). Under url_standard = "whatwg", for schemes
# in .WHATWG_SPECIAL_SCHEMES (http/https/ftp/file -- NOT ftps, which WHATWG
# does not define as special), a literal backslash is treated identically to a
# forward slash everywhere the WHATWG state machine checks for one: the
# scheme-relative "//" marker, the authority/path boundary, and path-segment
# separators. For rurl's authority-based special schemes (http/https/ftp), the
# same pre-parse step also implements the WHATWG special-authority-slashes
# state for inputs with no slash run at all: `http:example.com` is handed to the
# parser as `http://example.com`. This must run BEFORE the parse (the parser
# never treats "\" as a separator and rejects missing `//` authority forms), so
# it rewrites the raw string here in Phase 1, ahead of every other scheme/host
# regex in this function -- once rewritten, the existing "://"/"//" detection,
# host classification, and the parser handoff need no further changes.
#
# The leading run right after "scheme:" is handled as its own case (mirroring
# the WHATWG "special authority slashes"/"special authority ignore slashes"
# states) rather than a blind 1:1 "\" -> "/" substitution: that run -- of ANY
# length and ANY mix of "/" and "\" -- is collapsed to exactly "//" before
# authority parsing continues, so a single "\" (RURL-ledntyab's own acceptance
# case "http:\host\path"), a double "\\" ("http:\\host\path"), and an
# already-canonical "//" all normalize the same way. A run of length 0 (no
# separator at all, e.g. "http:host/path") is authority-introducing for the
# http/https/ftp subset, but not for file (left to the file-state slice). AFTER
# the authority marker, a literal "\" remains a plain 1:1 "\" -> "/" rewrite
# (path-segment separators, and the authority/path boundary when it isn't part
# of the run).
#
# Recognition only, no decoding: `%5C` (a percent-encoded backslash) is inert
# literal text here, never treated as a separator -- it contains no actual
# backslash byte. The query and fragment are never touched: only the span from
# just after "scheme:" up to the first literal "?"/"#" is eligible, so a
# backslash inside `?q=a\b#frag\c` stays untouched even on a rewritten row.
#
# Returns `url` (rewritten for eligible rows, unchanged otherwise) and
# `backslash_rewritten`, a logical mask marking rows where a literal "\" byte
# actually participated in a rewrite (in the leading run or the remainder) --
# used to emit the `invalid-reverse-solidus` diagnostic. A leading run that was
# ALREADY all forward slashes (a plain "http://", or the spec-accurate
# multi-slash collapse of e.g. "http:///host") changes no backslash, so it does
# NOT set this flag even though the string may still be rewritten.
# `host_in_doubt` marks the rewritten rows `.at_behind_host_backslash()` finds.
#
# `scheme_assumed` says that the caller supplies an `http:` or `https:` to a row
# without a scheme that starts with two separators. Such a row takes the same
# two states, relative slash and special authority ignore slashes, so its run
# and its later backslashes are read the same way (#69): `///h`, `/\h` and `\\h`
# name the host `h`, and `//h\@x` does too, not `x`.
.rewrite_whatwg_backslashes_vec <- function(url, url_standard,
                                            scheme_assumed = FALSE) {
  n <- length(url)
  no_op <- list(
    url = url, backslash_rewritten = rep(FALSE, n),
    host_in_doubt = rep(FALSE, n)
  )
  if (!.is_whatwg(url_standard)) {
    return(no_op)
  }

  # Byte mode (ADR 0019): a row led by U+FEFF has no scheme, so it is never
  # eligible. The stringi match read past the mark and needed a mask
  # (RURL-iiehsbfg); the close-out removed it (RURL-dddxutjf).
  scheme_match <- .bytes_capture(url, "^([a-zA-Z][a-zA-Z0-9+.-]*):")
  scheme_lower <- .ascii_tolower(scheme_match[, 2L])
  relative <- scheme_assumed & .detects(url, "\\A[/\\\\]{2}")
  eligible <- relative | (
    !is.na(scheme_lower) & scheme_lower %in% .WHATWG_SPECIAL_SCHEMES
  )
  if (!any(eligible)) {
    return(no_op)
  }

  # What stands in front of the run: "scheme:", or nothing. `nchar(NA, type =
  # "bytes")` is 2 by default; `keepNA = TRUE` keeps a row with neither NA.
  prefix <- scheme_match[, 1L]
  prefix[relative] <- ""
  colon_len <- nchar(prefix, type = "bytes", keepNA = TRUE)

  # Every span below is located in and cut from `url` itself, which starts with
  # the scheme, in bytes from locator to cut (ADR 0019). Some stringi
  # functions read past a U+FEFF that starts their input, so cutting or
  # rewriting a span that starts with one ("http://\ufeff/p" leaves
  # "\ufeff/p") once lost it, and "http:///p" then read "p" as its host
  # (RURL-iiehsbfg).
  #
  # The query/fragment boundary is the first literal '?' or '#' -- an
  # unencoded delimiter byte, so it is safe to locate before any rewriting. The
  # scheme holds neither, so it always falls after the colon.
  qf_start <- .bytes_locate(url, "[?#]")[, "start"]
  before_end <- ifelse(is.na(qf_start), .Machine$integer.max, qf_start - 1L)
  before <- .bytes_cut(url, colon_len + 1L, before_end)
  after <- ifelse(
    is.na(qf_start), "", .bytes_cut(url, qf_start, .Machine$integer.max)
  )

  # Leading run of one or more '/'/'\' right after `prefix` -- the
  # authority-introducing marker, of any length/composition. Neither character
  # is '?' or '#', so the run always lies inside `before`.
  run <- .bytes_capture(before, "\\A([/\\\\]+)")[, 2L]
  has_run <- !is.na(run)

  run_len <- ifelse(has_run, nchar(run, type = "bytes"), 0L)
  remainder <- .bytes_cut(url, colon_len + run_len + 1L, before_end)

  # Beyond the leading run, a literal backslash is a plain separator: rewrite
  # it 1:1 to '/' (path segments, and the authority/path boundary when the
  # authority had no run of its own, e.g. "http://host\path"), behind the
  # collapsed "//" marker. The byte-mode replace reads a U+FEFF that starts
  # `remainder` as data.
  rewritten_remainder <- paste0(
    "//", .bytes_replace(remainder, "\\", "/", all = TRUE, fixed = TRUE)
  )

  no_run_authority <- eligible & !has_run &
    scheme_lower %in% .SPECIAL_AUTHORITY_SCHEMES &
    !is.na(before) & before != ""

  # No run at all is usually left untouched. For http/https/ftp under WHATWG,
  # synthesize the missing authority marker. Otherwise: collapse an existing
  # run to exactly "//" and splice the (possibly rewritten) remainder back on.
  rewritten_before <- ifelse(
    has_run | no_run_authority, rewritten_remainder, before
  )

  run_had_backslash <- has_run & .bytes_detect(run, "\\", fixed = TRUE)
  run_had_backslash[is.na(run_had_backslash)] <- FALSE
  remainder_had_backslash <- (has_run | no_run_authority) &
    .bytes_detect(remainder, "\\", fixed = TRUE)
  remainder_had_backslash[is.na(remainder_had_backslash)] <- FALSE
  # file:///path carries an empty file authority. Collapsing an all-forward-
  # slash run from "///" to "//" would turn it into file://path, which the
  # parser
  # treats as a non-local file host and rejects. Keep file rows byte-for-byte
  # when no literal backslash is present; actual backslash repair still uses the
  # shared special-scheme path above.
  file_no_backslash <- scheme_lower == "file" & has_run &
    !run_had_backslash & !remainder_had_backslash
  file_no_backslash[is.na(file_no_backslash)] <- FALSE
  rewritten_before[file_no_backslash] <- before[file_no_backslash]

  changed <- eligible & (run_had_backslash | remainder_had_backslash)
  changed[is.na(changed)] <- FALSE

  url_out <- url
  url_out[eligible] <- paste0(
    prefix[eligible], rewritten_before[eligible], after[eligible]
  )

  in_doubt <- changed
  in_doubt[changed] <- .at_behind_host_backslash(before[changed])

  list(url = url_out, backslash_rewritten = changed, host_in_doubt = in_doubt)
}

# Whether a "\" ends the host in `before`, a URL from behind its scheme to its
# query or fragment, with an "@" before the next "/": `//good.com\@evil.com/`. A
# parser to which "\" is plain data, as it is to curl, takes `good.com\` for
# credentials and `evil.com` for the host (#77).
.at_behind_host_backslash <- function(before) {
  .detects(before, "\\A[/\\\\]*+[^/\\\\]++\\\\[^/]*@")
}

# The same reading for a row that inference puts `http://` in front of (#71): a
# `\` before the query or fragment is a `/`, so the row reads as its twin with
# forward slashes does. `good.com\@evil.com` names the host `good.com`, and
# `\\h`, like `//h`, is a network-path reference and no bare host. Left alone,
# the backslash passed for userinfo and the host became `evil.com`.
#
# Inference takes a row without a scheme, or one that reads as `host:port`; the
# second is asked of the twin, since a `\` ends that port too. A special scheme
# is .rewrite_whatwg_backslashes_vec()'s, and in any other `\` is data.
.rewrite_bare_backslashes_vec <- function(url, opts) {
  rewritten <- rep(FALSE, length(url))
  in_doubt <- rewritten
  if (.is_whatwg(opts$url_standard) && identical(opts$scheme_policy, "infer")) {
    at <- which(.detects(url, "\\A[^?#\\\\]*+\\\\"))
    before <- .bytes_capture(url[at], "\\A([^?#]*+)")[, 2L]
    twin <- paste0(
      .bytes_replace(before, "\\", "/", all = TRUE, fixed = TRUE),
      .bytes_cut(url[at], nchar(before, type = "bytes") + 1L,
                 .Machine$integer.max)
    )
    scheme <- .ascii_tolower(.scheme_prefix(url[at]))
    bare <- is.na(scheme) | (
      !(scheme %in% .WHATWG_SPECIAL_SCHEMES) & .host_port_shape_vec(twin)
    )
    url[at[bare]] <- twin[bare]
    rewritten[at[bare]] <- TRUE
    in_doubt[at[bare]] <- .at_behind_host_backslash(before[bare])
  }
  list(url = url, backslash_rewritten = rewritten, host_in_doubt = in_doubt)
}

# Whether each string starts with U+FEFF, matched as bytes with base R. Some
# stringi functions read past a U+FEFF that starts their input, subject and
# pattern alike, as a byte-order mark: on stringi 1.8.9 (ICU 71.1),
# stri_match_*_regex(), the *_fixed() family, stri_sub() and
# stri_escape_unicode() do (stri_locate_*_fixed() included), while
# stri_detect_regex(), stri_replace_*_regex() and stri_locate_*_regex() count
# it. A start-anchored stringi match can therefore succeed on a row led by
# U+FEFF where none of its patterns could, since U+FEFF is not an ASCII alpha,
# a C0 control, a space or a slash; callers masked such rows with this, under
# every url_standard (RURL-vhionecz, RURL-biunpazk). Byte mode reads the mark
# as data (ADR 0019), so only the guards that still front a stringi call use
# this: ADR 0005's table, and the `stri_enc_toutf8()` splice of
# .url_key_frame() (ADR 0019 semantic exception 2(d)). NA reads FALSE.
.starts_with_bom <- function(x) {
  grepl("^\ufeff", x, useBytes = TRUE)
}

# One undecodable part of a string, as the WHATWG Encoding Standard's UTF-8
# decoder reads it: the longest start of a well-formed sequence that breaks off
# (a "maximal subpart"), or else one octet. The first line steps over each
# well-formed sequence, so that none of its octets counts as undecodable.
.ILL_FORMED_PART <- paste0(
  "(?:", .web_utf8_multi_regex, ")(*SKIP)(*FAIL)",
  "|\\xE0[\\xA0-\\xBF]|[\\xE1-\\xEC\\xEE\\xEF][\\x80-\\xBF]|\\xED[\\x80-\\x9F]",
  "|\\xF0[\\x90-\\xBF][\\x80-\\xBF]?|[\\xF1-\\xF3][\\x80-\\xBF]{1,2}",
  "|\\xF4[\\x80-\\x8F][\\x80-\\xBF]?",
  "|[\\x80-\\xFF]"
)

# Decode `x` as the URL Standard's input is decoded: UTF-8 with one U+FFFD
# per maximal subpart of an undecodable sequence (the WHATWG Encoding
# Standard's UTF-8 decoder). A U+FEFF that starts a string is data in a URL and
# stays (RURL-tfttelwo). Shared by the `whatwg` input trim, resolve_url() and
# the query decode. This was stringi's stri_enc_toutf8(), which signals a
# warning for every such part, and that took nearly all of its time (#155);
# .url_key_frame() still calls it, on fields that are valid already.
.utf8_decode_replacing <- function(x) {
  .bytes_replace(x, .ILL_FORMED_PART, "\ufffd", all = TRUE)
}

# WHATWG input stripping -- the basic URL parser's step 1, BOTH halves
# (RURL-tyetpjym, RURL-yvxpanix). Step 1 says, in this order:
#   1a. Remove any leading and trailing C0 control or SPACE (U+0000..U+0020)
#       from the input.
#   1b. Remove ALL ASCII tab (U+0009), LF (U+000A) and CR (U+000D) from the
#       input, everywhere in the string.
# Both run before any component is parsed, so every downstream scheme/host
# regex and the backslash recognizer see the already-stripped string. rurl
# otherwise rejects a control char in the authority (the parser errors) and
# percent-encodes a trailing space into the path -- correct under RFC 3986,
# which has no strip step and requires such bytes to be percent-encoded -- so
# this runs ONLY under url_standard == "whatwg" and is a byte-for-byte no-op
# otherwise. Note the spec order matters for fact attribution: a LEADING tab is
# removed by 1a, not 1b.
#
# Neither strip is silent. Two SEPARATE masks are returned, because they are two
# different facts (ADR 0006 -- surface the mutation as a FACT; ADR 0009's
# precedent of a new token for a new fact):
#   - `leading_trailing_stripped` -> the `leading-trailing-stripped` diagnostic
#     (rows where 1a removed a leading/trailing C0-or-space run).
#   - `control_char_stripped` -> the `control-char-stripped` diagnostic (rows
#     where 1b removed an interior tab/LF/CR). Only tab/LF/CR are removed by
#     1b; other interior C0 controls are left to the web parser.
# A row can carry both. Resolves the control-char-in-authority family: c0-tab
# probe, eq-U6 (LF), yal-002 (TAB), yal-003 (CR/LF), which WHATWG
# strips-and-accepts.
#
# This function is deliberately the single seam for step 1: putting it here
# (never at a call site) keeps every strip byte-identical. It is not all
# that comes before a parser, though: .route_text() runs the browser fixer first
# (RURL-vmsmlflr). A caller that runs this alone sees what a parser sees only
# where the fixer is a no-op or cannot change its answer: the url-key and
# resolve surfaces never run under `fixup_posture = "browser"`.
.strip_whatwg_control_chars_vec <- function(url, url_standard) {
  n <- length(url)
  no_op <- list(
    url = url,
    control_char_stripped = rep(FALSE, n),
    leading_trailing_stripped = rep(FALSE, n)
  )
  if (!.is_whatwg(url_standard)) {
    return(no_op)
  }

  # Step 1a: leading/trailing C0-control-or-SPACE. `\z` (true end of input), not
  # `$`, because LF/CR/VT/FF all live inside this class. Both trims run in byte
  # mode (ADR 0019), which counts a leading U+FEFF, so a row led by one keeps
  # it (see .starts_with_bom()).
  #
  # The URL Standard's parser reads scalar values, and the decoder that gives
  # them writes U+FFFD for each undecodable sequence, so every later step of
  # the `whatwg` route, the `file:` parser among them, must see that decoded
  # copy. The leading trim used to be stringi's ICU regex, whose read was that
  # decode; it is now explicit, in .utf8_decode_replacing(), on the rows that
  # are not valid UTF-8 only, and the trims are base R (RURL-dddxutjf). The
  # decoders write the same U+FFFD per maximal subpart (test-decode-at-once.R).
  url_out <- url
  bad <- !is.na(url) & !validUTF8(url)
  if (any(bad)) {
    url_out[bad] <- .utf8_decode_replacing(url[bad])
  }
  trimmed <- .bytes_replace(url_out, "\\A[\\x00-\\x20]++", "")
  trimmed <- .bytes_replace(trimmed, paste0(.C0_SPACE_RUN, "\\z"), "")
  differs <- !is.na(trimmed) & trimmed != url_out
  if (any(differs)) {
    url_out[differs] <- trimmed[differs]
  }
  # The fact: a C0-or-space run at either end, matched by the same classes and
  # anchors as the strip, so it reads code points and no encoding mark or
  # session charset can move it.
  lt <- .bytes_detect(url, "^[\\x00-\\x20]|[\\x00-\\x20]\\z")
  lt[is.na(lt)] <- FALSE

  # Step 1b: every remaining tab/LF/CR, anywhere.
  had <- .bytes_detect(url_out, "[\\t\\n\\r]")
  had[is.na(had)] <- FALSE
  if (any(had)) {
    url_out[had] <- .bytes_replace(url_out[had], "[\\t\\n\\r]", "", all = TRUE)
  }

  list(
    url = url_out,
    control_char_stripped = had,
    leading_trailing_stripped = lt
  )
}

# The three code points UTS #46 maps to ASCII "." (section 4, step 1): U+3002,
# U+FF0E and U+FF61, as a byte-mode alternation of their UTF-8 sequences
# (ADR 0019): E3 80 82, EF BC 8E and EF BD A1. UTF-8 is self-synchronizing, so
# each sequence matches only the code point it spells.
.UTS46_FULL_STOP_VARIANTS <-
  "(?:\\xe3\\x80\\x82|\\xef\\xbc\\x8e|\\xef\\xbd\\xa1)"

# TRUE where a host holds one of them and no other non-ASCII code point.
.ascii_but_for_full_stops <- function(host) {
  .bytes_detect(host, .UTS46_FULL_STOP_VARIANTS) & !.bytes_detect(
    .bytes_replace(host, .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE),
    .NON_ASCII_BYTE
  )
}

# WHATWG / UTS-46 alternative full-stop mapping (RURL-odsmwsxu). UTS-46
# domain-to-ASCII -- the "map" step the WHATWG host parser runs for special
# schemes -- maps three alternative full-stop code points to ASCII "." before a
# host is split into labels: U+3002 (ideographic full stop), U+FF0E (fullwidth
# full stop), and U+FF61 (halfwidth ideographic full stop). rurl hands the raw
# string to the web parser, which does NOT apply UTS-46, so a Unicode-dot host
# like "127。0。0。1" reaches it with its separators intact, is never split into
# numeric labels, and so never coerces to the canonical dotted-quad (an
# SSRF-relevant loopback/metadata obfuscation -- browsers coerce). The upstream
# host-shape gate is no help either: .classify_input_host_vec()'s ipv4-attempt
# test splits on ASCII "." only, so a literal-Unicode-dot host is not even seen
# as an IPv4 attempt. Mapping the three code points to "." here, BEFORE the
# parse,
# lets the existing IPv4 coercion and label handling see "127.0.0.1" (and, for
# names, "例え。jp" -> "例え.jp").
#
# SCOPED TO THE HOST ONLY. A full-stop variant in the path/query/fragment
# is legitimate content (e.g. a path "/文書。pdf") and MUST NOT be rewritten, so
# only the authority span -- between the "//" that introduces it and the first
# "/", "?" or "#" -- is considered, and within it only the host-and-port part
# after the LAST "@" (where the WHATWG authority state splits userinfo off).
# Userinfo is not a domain: WHATWG percent-encodes it with the userinfo
# percent-encode set, so "a。b@h" keeps "a%E3%80%82b". A host that starts with
# "[" goes to the IPv6 parser, which has no UTS-46 step and fails on any code
# point but an ASCII hex digit, ":" or ".", so a bracketed literal is never
# mapped either (RURL-mkbfseqs). A variant full stop in the port fails the port
# state whether mapped or not. Opaque "scheme:foo" inputs (no "//") carry no
# authority and are left untouched; a backslash run has already been collapsed
# to "//" upstream, so this sees the normalized form. Runs ONLY under
# url_standard == "whatwg" (RFC 3986 has no UTS-46 mapping -- these bytes stay
# literal), and is a byte-for-byte no-op otherwise. Recognition only: a
# percent-encoded form ("%E3%80%82") is left as written here; the WHATWG host
# model maps it once the host is decoded (.apply_host_standard_model_vec()). No
# diagnostic is emitted -- this is ordinary WHATWG host normalization (like
# host-lowercasing), not a lossy repair of malformed input. `mapped` marks the
# rows whose host it changed: such a host was not ASCII as given, which the
# host model has to know (#84).
.map_whatwg_domain_separators_vec <- function(url, url_standard) {
  no_op <- list(url = url, mapped = rep(FALSE, length(url)))
  if (!.is_whatwg(url_standard)) {
    return(no_op)
  }
  # A row led by U+FEFF has neither a scheme nor "//": the byte-mode capture
  # reads the mark as data and finds neither (ADR 0019), so the mask the
  # stringi match needed is gone (RURL-dddxutjf).
  authority <- .bytes_capture(
    url, "^(?:[a-zA-Z][a-zA-Z0-9+.-]*:)?//([^/?#]*+)"
  )[, 2L]
  eligible <- !is.na(authority) &
    .bytes_detect(authority, .UTS46_FULL_STOP_VARIANTS)
  eligible[is.na(eligible)] <- FALSE
  if (!any(eligible)) {
    return(no_op)
  }
  # Every span below is located in and cut from `url` itself, which starts with
  # the scheme or "//", in bytes from locator to cut (ADR 0019): the stringi
  # fixed locators and stri_sub() read past a U+FEFF that starts their input,
  # so splitting `authority` once dropped a mark that starts the userinfo
  # (RURL-exdlurql). The authority ends at the first "/", "?" or "#"; userinfo
  # runs through the LAST "@" in it, where `.FROM_LAST_AT` starts in
  # the authority's bytes. A greedy `[^/?#]*@` backtracked byte by byte from
  # the end of the authority and hit PCRE's match limit on a long one
  # (RURL-yqmoztoj); the possessive `(?:[^/?#@]*+@)++` that replaced it still
  # counted a step per "@" and hit it on ~1e7 of them, and a fixed
  # `gregexpr()` is quadratic in the number of matches (RURL-atlidhyh). A
  # negated class, not `.*`: ICU `.` stops at U+000B, U+000C, U+0085, U+2028
  # and U+2029, which would leave the host unsplit for a later step to map.
  prefix <- "^(?:[a-zA-Z][a-zA-Z0-9+.-]*:)?//"
  prefix_end <- .bytes_locate(url, prefix)[, "end"]
  authority_end <- .bytes_locate(url, paste0(prefix, "[^/?#]*+"))[, "end"]
  userinfo_at <- .bytes_locate(
    .bytes_cut(url, prefix_end + 1L, authority_end), .FROM_LAST_AT
  )[, "start"]
  host_start <- prefix_end + ifelse(is.na(userinfo_at), 0L, userinfo_at) + 1L
  before_host <- .bytes_cut(url, 1L, host_start - 1L)
  host_port <- .bytes_cut(url, host_start, authority_end)
  after_authority <- .bytes_cut(url, authority_end + 1L, .Machine$integer.max)
  eligible <- eligible & !startsWith(host_port, "[") &
    .bytes_detect(host_port, .UTS46_FULL_STOP_VARIANTS)
  eligible[is.na(eligible)] <- FALSE
  if (!any(eligible)) {
    return(no_op)
  }
  mapped_host_port <- .bytes_replace(
    host_port, .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE
  )
  url_out <- url
  url_out[eligible] <- paste0(
    before_host[eligible], mapped_host_port[eligible], after_authority[eligible]
  )
  list(url = url_out, mapped = eligible)
}

# WHATWG userinfo charset acceptance (RURL-micalqvh, half (a)). The parser
# refuses an authority whose userinfo carries any of 30 ASCII code points --
# SPACE (0x20), the C0 controls (0x00-0x1F) and DEL (0x7F) -- so
# `http://a b@host/` errors even though WHATWG parses it and keeps the host.
# Every other userinfo byte the parser already accepts, including non-ASCII and
# existing percent-triplets, so the set is exactly those 30 and no wider. Each
# is a member of the WHATWG userinfo percent-encode set, i.e. the
# percent-encoded form written here IS the spelling WHATWG stores; the parser
# is asked
# to parse with `decode = FALSE`, so no restore step is needed (contrast the ADR
# 0009 host shim, which substitutes non-spec filler and must restore). "%" is
# not in the set, so an already-encoded userinfo (`%25DOMAIN`, `u%40ser`) is
# never double-encoded.
#
# THIS IS NOT COMPENSATION, which is why it survived RURL-ezhzpkhg deletion 3
# while the repeated-"@" repair that used to share this function did not. That
# repair (RURL-zqhgezuq) compensated for a parse seam that rejected a second
# "@" -- the C-03 disposition in design/work/url-v3/contracts/
# validation-intervention-contract.md owns that history. Splitting at the LAST
# "@" is what the WHATWG authority state does, so the behavior moved into the
# parser (`last_at_userinfo` in `.WEB_READING_RULES`). What is left
# here changes the SPELLING of a userinfo the parser would otherwise refuse, and
# the spelling it writes is the one WHATWG stores -- a normalization the parser
# cannot infer, because `rfc3986` must keep the same bytes source-preserving.
#
# GATED ON `.is_whatwg()` EXPLICITLY, for exactly that reason: `rfc3986` has no
# userinfo production for a space or a control byte.
.encode_userinfo_charset_vec <- function(url, url_standard) {
  no_op <- list(url = url)
  if (!.is_whatwg(url_standard)) {
    return(no_op)
  }

  m <- .bytes_capture(
    url, "^([a-zA-Z][a-zA-Z0-9+.-]*:)(//)([^/?#]*+)((?s:.*))\\z"
  )
  authority <- m[, 4L]
  # A row led by U+FEFF has no scheme, so the byte-mode capture finds none
  # and the row is left as written (ADR 0019); the mask the stringi match
  # needed (RURL-opwjlnla) is gone (RURL-dddxutjf). The pipeline never hands
  # this helper such a row anyway: `.route_urls()` refuses it or reads it
  # behind an inferred "http://".
  has_at <- !is.na(authority) &
    .bytes_detect(authority, "@", fixed = TRUE)
  has_at[is.na(has_at)] <- FALSE

  # Any of the 30 parser-refused code points inside the userinfo span
  # (everything before the LAST "@"). The first match of `@[^@]*+\z` starts at
  # the last "@", so `sub()` cuts what stringi's replace-last did. The run is
  # possessive: a greedy one gave back the bytes after each earlier "@" one by
  # one and hit PCRE's match limit on a long row (RURL-atlidhyh).
  eligible <- rep(FALSE, length(url))
  if (any(has_at)) {
    userinfo_span <- .bytes_replace(authority[has_at], "@[^@]*+\\z", "")
    hit <- .bytes_detect(userinfo_span, "[\\x00-\\x20\\x7f]")
    hit[is.na(hit)] <- FALSE
    eligible[has_at] <- hit
  }

  if (!any(eligible)) {
    return(no_op)
  }

  repaired <- vapply(which(eligible), function(i) {
    a <- authority[i]
    # Byte-indexed for the same reason as the shim's slice (RURL-kmpnbvdl):
    # `authority` is a capture, so it is declared UTF-8 no matter what
    # octets it holds, and `substr()` threw on `http://a@@<80>b/`. The last
    # "@" is where `.FROM_LAST_AT` starts. (`.last_byte_index()` is
    # linear too since RURL-rweowcfz; this one regex was the RURL-atlidhyh
    # fix and stays.)
    last <- regexpr(.FROM_LAST_AT, a, perl = TRUE, useBytes = TRUE)[1L]
    paste0(
      .percent_encode_userinfo_charset(.bytes_cut(a, 1L, last - 1L)),
      .bytes_cut(a, last, .Machine$integer.max)
    )
  }, character(1), USE.NAMES = FALSE)

  url_out <- url
  url_out[eligible] <- paste0(
    m[eligible, 2L], m[eligible, 3L], repaired, m[eligible, 5L]
  )
  no_op$url <- url_out
  no_op
}

# Percent-encode the 30 ASCII code points refused in a userinfo: SPACE,
# the C0 controls and DEL. U+0000 cannot occur in an R string (and
# `rawToChar(as.raw(0L))` is ""), so the literal table covers 0x01-0x20 and
# 0x7F; the regex above still names the full 0x00-0x20 range. "%" is absent from
# the table, so the substitution is idempotent over already-encoded input.
# The replaces run in byte mode (ADR 0019), so a userinfo led by U+FEFF keeps
# the mark. The stringi fixed replace read past it and lost it
# (RURL-rfgbozdr), so an "@" was spliced on first and cut off as a byte; the
# close-out removed the splice (RURL-dddxutjf).
.percent_encode_userinfo_charset <- function(userinfo) {
  codes <- c(seq.int(1L, 32L), 127L)
  chars <- vapply(codes, function(i) rawToChar(as.raw(i)), character(1))
  # One literal at a time, in table order, as `vectorize_all = FALSE` did. No
  # replacement holds a byte of the table, so the order cannot matter.
  out <- userinfo
  for (k in seq_along(codes)) {
    out <- .bytes_replace(
      out, chars[k], sprintf("%%%02X", codes[k]), all = TRUE, fixed = TRUE
    )
  }
  out[is.na(userinfo)] <- NA_character_
  out
}

# The WHATWG IPv4 canonicalization that used to run here is gone
# (RURL-ezhzpkhg deletion 4, the last of the five). It rewrote a WHATWG-valid
# IPv4 host inside the URL STRING before the parse, because the old engine
# refused WPT-valid forms such as `0x.0x.0`; the in-tree parser owns the address
# grammar directly, as `host_ipv4` (R/parse-web.R). Its companion
# `.parse_whatwg_ipv4_host()` / `.parse_whatwg_ipv4_number()` went with it,
# reconciled into `.web_ipv4_normalize(host, ipv4)` -- one function with a flag,
# so the three forms the two flavors disagree about are stated once instead of
# having to be rediscovered by diffing two near-identical normalizers. The
# WHATWG flavor has since left the tree altogether: it is
# `raddr::addr_whatwg()` behind `.whatwg_ipv4_read()` (RURL-cbrfphfr, ADR 0018's
# 2026-10-09 amendment).
#
# `.host_ends_in_number_vec()` STAYS: it is also the WHATWG host model's trigger
# in `.apply_host_standard_model_vec()`, which is where "a host that ends in a
# number must parse as an address" belongs.

# Uppercase the hex digits of every percent-triplet, leaving all other
# characters alone (RFC 3986 section 6.2.2.1). Unlike
# `.rfc_unreserved_normalize` this does NOT decode unreserved triplets -- it is
# the case rule only, for callers that must not change which octets stay
# encoded.
.pct_hex_upper <- function(x) {
  .gsub_decodable("%([0-9a-f]{2})", "%\\U\\1", x, perl = TRUE)
}

# WHATWG domain to ASCII (UTS #46 ToASCII with CheckHyphens, UseSTD3ASCIIRules
# and VerifyDnsLength false), NA on failure. The standard fails it twice over:
# when UTS #46 reports an error, and when "result is the empty string". Up to
# punycoder 1.3.0 a host that maps to nothing (a soft hyphen, U+00AD) came back
# NA, because the all-relaxed call rejected the empty label. Later punycoder
# keeps an empty label without VerifyDnsLength, as UTS #46 section 4.2 step 4
# says, and returns "", so the empty result is folded into NA here and every
# caller keeps one failure test (RURL-tsmevksk). A non-empty result with empty
# labels, such as ".", is not the empty string and passes through.
#
# A host that is not ASCII fails with an invalid `xn--` label too (#103):
# punycoder accepts one that decodes to another `xn--` label, which UTS #46
# section 4.1 forbids. An ASCII host keeps punycoder's answer, since the
# standard lets its invalid label pass.
#
# A host that fails is asked about once more with its valid `xn--` labels
# decoded (#99): punycoder's decoder refuses one whose basic part holds an ASCII
# character such as "_", which RFC 3492 and UTS #46 section 4 step 4 accept. A
# host with an invalid label is not, nor one that is no UTF-8.
#
# The full stops of UTS #46 section 4 step 1 become dots first. Up to 1.3.0
# punycoder reads a "." at the end as the root, but not a U+3002 there.
.whatwg_domain_to_ascii <- function(host) {
  normalize <- function(x) {
    .normalize_without_dns_length(
      .bytes_replace(x, .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE)
    )
  }
  out <- normalize(host)
  mixed <- .bytes_detect(host, .NON_ASCII_BYTE)
  asked <- which(!is.na(host) & (mixed | is.na(out)) & validUTF8(host))
  if (length(asked) > 0L) {
    read <- .decode_mapped_ace_vec(host[asked])
    out[asked[read$invalid & mixed[asked]]] <- NA_character_
    again <- is.na(out[asked]) & read$host != host[asked]
    out[asked[again]] <- normalize(read$host[again])
  }
  out[!is.na(out) & out == ""] <- NA_character_
  out
}

# The WHATWG `file:` host, which is NEVER null (RURL-uhwivndf). WHATWG's "file
# state" sets url's host to the EMPTY STRING before any authority is read, and
# nothing in the file host state can put it back to null: `localhost` is
# explicitly mapped to the empty string, not dropped. So this returns "" -- an
# empty, PRESENT host -- where it used to return NA, and NA is now reserved for
# "this row did not parse". That distinction is what lets the serializer emit
# the `//` the standard requires for every `file:` URL.
.whatwg_file_normalize_host <- function(host) {
  if (is.na(host) || host == "") {
    return("")
  }
  # Base R, not stri_startswith_fixed(), which reads past a U+FEFF that
  # starts `host`: "<U+FEFF>[::1]" is a domain, and fails (RURL-azcvukyh).
  if (startsWith(host, "[")) {
    return(.whatwg_file_ipv6_host(host))
  }

  # The host parser percent-decodes the host, and a "%" not followed by two hex
  # digits survives as a literal "%", a forbidden domain code point, so any
  # such "%" fails the host (RURL-zkirywwb). `.web_host_percent_decode()`
  # returns NULL for exactly those hosts, and for a decoded NUL, which is
  # forbidden too. `utils::URLdecode()`, used here before, dropped a "%" at the
  # end of the host, so `file://a%41%/p` parsed as host `aa`.
  #
  # The decoder rebuilds the string with `rawToChar()`, so the decoded octets
  # come back marked "unknown" (native) -- an INPUT-side gap the host
  # chokepoint in `.parse_urls_vec()` cannot cover, because the WHATWG `file:`
  # parser is in-tree and produces this host itself. Under `LC_ALL=C` those
  # bytes are then read as native characters, so `file://a%C2%ADb/p` (soft
  # hyphen) missed the UTS-46 mapping that `file://a<U+00AD>b/p` gets and the
  # row was rejected. `.mark_host_utf8()` DECLARES the decoded octets UTF-8
  # (`Encoding<-`; never `enc2utf8()`, which would transcode from the session
  # locale) so `host_normalize()` and the forbidden-code-point gate below see
  # the same host in every locale.
  decoded <- host
  if (grepl("%", host, fixed = TRUE)) {
    decoded <- .web_host_percent_decode(host)
    if (is.null(decoded)) {
      return("\u0001")
    }
    decoded <- .mark_host_utf8(decoded)
  }
  # On failure the decoded host is kept; the host model
  # (`.apply_host_standard_model_vec()`) maps it again and fails the row. So is
  # a host that is ASCII but for its full stops: the model maps them, and must
  # still see that the host was not ASCII as given (#84).
  if (!.ascii_but_for_full_stops(decoded)) {
    normalized <- .whatwg_domain_to_ascii(decoded)
    if (!is.na(normalized)) {
      decoded <- normalized
    }
  }
  # The host parser asks for forbidden code points in the MAPPED host, step
  # "if asciiDomain contains a forbidden domain code point": the mapping turns
  # a fullwidth colon into ":", and the host model would then take `a:b` for
  # an address (#72). A forbidden code point as written is still there after the
  # mapping, but for "<" and ">" before U+0338 (#117).
  #
  # Byte mode, `perl = TRUE, useBytes = TRUE` (ADR 0019), base R rather than
  # `.bytes_detect()`: this runs once per `file:` host, inside a vapply, and
  # the pattern is a constant ASCII class. `decoded` is declared UTF-8 above.
  if (grepl(.WHATWG_FORBIDDEN_HOST_CP_BYTES, decoded, perl = TRUE,
            useBytes = TRUE)) {
    return("\u0001")
  }
  if (identical(.ascii_tolower(decoded), "localhost")) {
    return("")
  }
  decoded
}

# A `file:` host that starts with "[" (RURL-ohtwkdgi). The host parser sends
# it to the IPv6 parser: "If input does not end with U+005D (]), IPv6-unclosed
# validation error, return failure", and the text between the brackets must
# pass the IPv6 parser (WHATWG URL Standard, host parsing, IPv6 parser).
# `.whatwg_file_normalize_host()` used to return such a host unchecked, and the
# host model behind it reads any bracketed hex-and-colon run as an IP literal
# and only reserializes it, so `[1:]`, `[1::2::3]`, `[:::]` and `[12345::]`
# parsed as written. The check is the one the `http:` route runs,
# `.web_ipv6_valid()`. A failure returns the "\u0001" marker the normalizer's
# other failures use, which the host model rejects. A valid host goes on as
# written, and the host model's WHATWG IPv6 serializer writes it.
.whatwg_file_ipv6_host <- function(host) {
  hb <- .web_bytes(host)
  if (hb[length(hb)] != 0x5DL ||
      !.web_ipv6_valid(.web_chr(hb[-c(1L, length(hb))]))) {
    return("\u0001")
  }
  host
}

.whatwg_file_drive_path <- function(path) {
  .bytes_replace(path, "^/([A-Za-z])\\|(?=/|\\z)", "/\\1:")
}

# WHATWG "path state" for a `file:` path that a Windows drive letter can root
# (RURL-msefniuz). The standard's `..` step calls "shorten a URL's path", which
# returns WITHOUT removing anything when "url's scheme is 'file', path's size
# is 1, and path[0] is a normalized Windows drive letter" -- so
# `file:///C:/../` is `file:///C:/`, and `file:///C:/a/../..` is `file:///C:/`.
# The dot-segment resolution every other row gets, Phase 3's
# `._remove_dot_segments_whatwg()` (`.normalize_path_vec()` below), is RFC 3986
# section 5.2.4's algorithm and knows no drive letter: it shortened past `C:`
# and produced `file:///`.
#
# Phase 3 receives the path but not the scheme, and `http://h/C:/..` MUST still
# shorten to `/` -- the drive-letter clause is `file:`-only -- so the rule
# lives here, in the one parser that only ever sees `file:` rows, and is scoped
# to the rows where section 5.2.4 can give the wrong answer: a path that holds
# a segment spelled as a drive letter and a dot segment. The letter need not
# come first: `/x/../C:/../p` is `/C:/p`, because the first `..` leaves `C:` at
# the root (#78). Every other `file:` path still reaches Phase 3 with its dots
# intact, exactly as before. `.whatwg_file_remove_dot_segments()` below does the
# walk; WHATWG's dot segments are ATOMS (`.`, `%2e`, case-insensitive; a
# double-dot is any two of them), and that routine reads only the literal
# spellings, so whole encoded dot segments are folded to literals first. Phase 3
# then finds no dot segment in these rows and leaves them untouched.
.whatwg_file_shorten_drive_path <- function(path) {
  # Byte mode (ADR 0019): `%2e` either case is spelled `%2[eE]`, which loses
  # no fold (ICU folds nothing else to "e").
  end <- "(?:/|\\z)"
  mask <- !is.na(path) &
    .bytes_detect(path, "/[A-Za-z][:|](?=/|\\z)") &
    .bytes_detect(path, paste0("/(?:\\.|%2[eE]){1,2}", end))
  if (!any(mask)) {
    return(path)
  }
  p <- path[mask]
  p <- .bytes_replace(p, paste0("(?<=/)(?:\\.|%2[eE]){2}(?=", end, ")"), "..",
                      all = TRUE)
  p <- .bytes_replace(p, paste0("(?<=/)%2[eE](?=", end, ")"), ".", all = TRUE)
  path[mask] <- vapply(
    p, .whatwg_file_remove_dot_segments, character(1), USE.NAMES = FALSE
  )
  path
}

# WHATWG "path state" over a whole path, replacing RFC 3986 section
# 5.2.4 for a `file:` result: `..` shortens the path EXCEPT past a lone
# normalized drive letter ("shorten a URL's path"), `.` and a final `..` leave
# an empty segment behind exactly as section 5.2.4 does, and a first segment
# spelled `C|` is rewritten to `C:` (the "(platform-independent) Windows drive
# letter quirk"). The segment cut keeps a TRAILING empty segment -- plain
# `strsplit` drops one, and `/C:/` is ["C:", ""] -- which is the same trap the
# serializer's `/.` guard records (R/parse-phases.R); hence
# `keep_trailing_empty = TRUE`, which is also what the stringi split it
# replaces did (ADR 0019). The split runs in byte mode, so a U+FEFF that
# starts the body is data and stays on its segment: the "/" once spliced on
# to shield it from stringi's mark skipping (RURL-dglgcwit) is no longer
# needed. An empty body (`path` is "/") gives one empty segment, as before.
.whatwg_file_remove_dot_segments <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }
  rooted <- startsWith(path, "/")
  body <- if (rooted) .bytes_cut(path, 2L, .Machine$integer.max) else path
  segs <- .bytes_split_fixed(body, "/", keep_trailing_empty = TRUE)[[1L]]
  # The path so far is the first `depth` elements of `out`. Growing and cutting
  # a vector instead copied it at every segment.
  out <- character(length(segs))
  depth <- 0L
  for (s in segs) {
    if (identical(s, "..")) {
      depth <- .whatwg_file_shortened(depth, out[[1L]])
    } else if (!identical(s, ".")) {
      if (depth == 0L) {
        s <- .bytes_replace(s, "^([A-Za-z])\\|\\z", "\\1:")
      }
      depth <- depth + 1L
      out[[depth]] <- s
    }
  }
  # A final dot segment leaves an empty one. `s` is the last segment here.
  if (s %in% c(".", "..")) {
    depth <- depth + 1L
    out[[depth]] <- ""
  }
  paste0(if (rooted) "/" else "", paste(out[seq_len(depth)], collapse = "/"))
}

# "Shorten a URL's path" for a `file:` path of `depth` segments, `first` the
# first of them: how many are left.
.whatwg_file_shortened <- function(depth, first) {
  if (depth == 1L && .bytes_detect(first, "^[A-Za-z]:\\z")) {
    return(depth)
  }
  max(depth - 1L, 0L)
}

.parse_whatwg_file_urls_vec <- function(url) {
  n <- length(url)
  out <- list(
    ok = rep(FALSE, n),
    host = rep(NA_character_, n),
    path = rep(NA_character_, n),
    query = rep(NA_character_, n),
    fragment = rep(NA_character_, n),
    query_kind = rep("absent", n),
    fragment_kind = rep("absent", n),
    authority_delimiter_present = rep(FALSE, n)
  )
  if (n == 0L) {
    return(out)
  }

  rest <- .bytes_capture(url, "^[Ff][Ii][Ll][Ee]:((?s:.*))\\z")[, 2L]
  ok <- !is.na(rest)
  if (!any(ok)) {
    return(out)
  }

  parts <- .split_query_fragment_vec(rest[ok])
  file_path_raw <- parts$rest
  # Byte mode (ADR 0019): a host-less path led by U+FEFF keeps the mark. The
  # stringi fixed replace read past it and lost it (RURL-rjpljsui), so those
  # rows took a spliced "/", which the close-out removed (RURL-dddxutjf).
  file_path <- .bytes_replace(file_path_raw, "\\", "/", all = TRUE,
                              fixed = TRUE)

  # Empty, not NA: WHATWG's file state gives every `file:` URL a non-null host,
  # and the host-less forms (`file:`, `file:/p`, `file:C|/m/`) carry the empty
  # string. See .whatwg_file_normalize_host().
  host <- rep("", length(file_path))
  path <- file_path
  has_authority <- .bytes_detect(file_path_raw, "^[/\\\\]{2}")
  has_authority[is.na(has_authority)] <- FALSE
  if (any(has_authority)) {
    # Every span is located in and cut from the raw path, which starts with
    # the two-slash marker, in bytes from locator to cut (ADR 0019). Some
    # stringi functions read past a U+FEFF that starts their input, so cutting
    # the authority from the text after the marker, which can start with one,
    # once put the slash in the host and lost the path's first character
    # (RURL-azcvukyh). The authority holds no slash or backslash, so it needs
    # no rewrite.
    raw <- file_path_raw[has_authority]
    authority_end <- .bytes_locate(raw, "^[/\\\\]{2}[^/\\\\]*")[, "end"]
    slash <- .bytes_locate(raw, "^[/\\\\]{2}[^/\\\\]*[/\\\\]")[, "end"]
    authority <- .bytes_cut(raw, 3L, authority_end)
    auth_path <- ifelse(
      is.na(slash), "/", .bytes_cut(raw, slash, .Machine$integer.max)
    )
    auth_path <- .bytes_replace(auth_path, "\\", "/", all = TRUE,
                                fixed = TRUE)

    # WHATWG "file host state": a buffer that is a Windows drive letter -- an
    # ASCII alpha followed by `:` OR `|` -- is not a host at all; the state
    # falls through to "path state" with the buffer intact, and the host stays
    # the empty string the file state set. `file://C:/` is `file:///C:/`
    # exactly as `file://C|/` is (RURL-ufsltsit: the `:` spelling was missed,
    # so `file://C:/` was rejected outright).
    drive_authority <- .bytes_detect(authority, "^[A-Za-z][:|]\\z")
    drive_authority[is.na(drive_authority)] <- FALSE
    if (any(drive_authority)) {
      # The buffer IS the first path segment, so a slash-less `file://d:` has
      # the path `/d:` -- the "/" a real host would get from the path start
      # state is not appended, because the path state consumed the buffer.
      drive_tail <- ifelse(
        is.na(slash[drive_authority]), "", auth_path[drive_authority]
      )
      auth_path[drive_authority] <- paste0(
        "/",
        .bytes_cut(authority[drive_authority], 1L, 1L),
        ":",
        drive_tail
      )
      authority[drive_authority] <- ""
    }

    host[has_authority] <- vapply(
      authority, .whatwg_file_normalize_host, character(1), USE.NAMES = FALSE
    )
    path[has_authority] <- auth_path
  }

  no_authority <- !has_authority
  if (any(no_authority)) {
    no_auth_idx <- which(no_authority)
    path[no_auth_idx] <- ifelse(path[no_auth_idx] == "", "/", path[no_auth_idx])
    # Base startsWith(): stri_startswith_fixed() reads past a leading U+FEFF.
    needs_leading <- !startsWith(path[no_auth_idx], "/")
    needs_leading[is.na(needs_leading)] <- FALSE
    lead_idx <- no_auth_idx[needs_leading]
    path[lead_idx] <- paste0("/", path[lead_idx])
  }

  path <- .whatwg_file_drive_path(path)
  path <- .whatwg_file_shorten_drive_path(path)
  # No rule for an empty authority introduced by a backslash (RURL-vhuozous):
  # the path above is cut from the raw input, so it already counts the
  # separators after the authority, and the WHATWG path start state consumes
  # one of them whichever spelling it has. `file:\\` is `file:///` like
  # `file://`, and `file:\\\\` is `file:////` like `file:////`.

  out$ok[ok] <- TRUE
  out$host[ok] <- host
  out$path[ok] <- path
  out$query[ok] <- .blank_to_na(parts$query)
  out$fragment[ok] <- .blank_to_na(parts$fragment)
  out$query_kind[ok] <- .presence_kind(parts$query)
  out$fragment_kind[ok] <- .presence_kind(parts$fragment)
  out$authority_delimiter_present[ok] <- has_authority
  out
}

# Bounded browser string fixer (RURL-jynceqrj, ADR 0012 Layer 6a; PRD Part 1).
# A deterministic single pass, gated on fixup_posture == "browser", that repairs
# the raw input string before any parsing. A byte-for-byte no-op for every other
# posture (returns `url` untouched), so the default parse path is unchanged.
#
# Steps (each feeds the next):
#   1. Outer C0/space trim -- strip leading/trailing U+0000..U+0020 from the
#      whole input (WHATWG "C0 control or space"). This trim has a whatwg-gated
#      sibling: WHATWG step 1's first half, in
#      .strip_whatwg_control_chars_vec() (RURL-yvxpanix), does the same trim for
#      every posture when url_standard == "whatwg". This one stays load-bearing
#      because it is the ONLY outer trim under url_standard = "rfc3986" / no
#      selector, where step 1 does not run at all.
#   2. `;`->`:` -- rewrite a leading `scheme;` to `scheme:` ONLY when the scheme
#      token is in the recognized-scheme set. A `;` after any other token is
#      left verbatim.
#   3. `://` insertion -- insert `://` after `scheme:` for a scheme in the
#      authority table that is missing its authority slashes, or one of them
#      (e.g. `http:example.com` and `http:/example.com` ->
#      `http://example.com`). Outside the set: verbatim.
#   3b. File-path guess -- scheme-less input that starts with exactly one `/`
#      becomes `file://` + input (`/Users/me/a.pdf` ->
#      `file:///Users/me/a.pdf`), as Chromium's SegmentURLInternal()
#      (components/url_formatter/url_fixer.cc) picks `file:` for a leading
#      separator on POSIX. `//` stays scheme-relative, counting a `/` or `\`
#      behind ASCII tab/LF/CR, which WHATWG step 1 removes next; `~` is not
#      expanded, as that needs the caller's home directory (RURL-anubcmpd).
#      This step invents a scheme, so it runs only where the infer seam would:
#      `scheme_policy = "infer"`, and only under `url_standard = "whatwg"`,
#      whose file state the fixed row is written for. It sits here, not at the
#      inference step of `.route_input()`, because the `file:` rows are told
#      apart before that step runs.
#
# The recognized-scheme set is .WHATWG_SPECIAL_SCHEMES (referenced directly,
# not copied); the authority table is that set minus `file`. `ftps` is
# naturally excluded (it is not special under WHATWG), so `ftps;host` /
# `ftps:host` stay verbatim -- no special-casing. `file` is left out of step 3
# because the WHATWG file state sends a host-less `file:p` to the path state
# (`file:///p`); inserting `//` made `p` a host. Chromium agrees on POSIX:
# FixupURLInternal() hands an explicit `file:` to GURL unchanged, and
# DoParseFileUrl() (url/url_parse_file.cc) reads zero slashes as a local path
# (RURL-anubcmpd). For every other special scheme step 3 changes nothing the
# WHATWG special authority slashes state would not already do.
# Step 4 (fallback `http`) is NOT here: it is the existing scheme_policy =
# "infer" prepend seam (ADR 0012 D4).
.apply_browser_fixup_vec <- function(url, fixup_posture,
                                     url_standard = "whatwg",
                                     scheme_policy = "infer") {
  if (!identical(fixup_posture, "browser")) {
    return(url)
  }

  # Step 1: outer C0/space trim (U+0000..U+0020 at either end). NA passes
  # through unchanged. Byte mode (ADR 0019). A final U+0085, U+2028 or U+2029
  # is no space, and keeps the run in front of it (#68).
  url <- .bytes_replace(url, "^[\\x00-\\x20]+", "")
  url <- .bytes_replace(url, paste0(.C0_SPACE_RUN, "\\z"), "")

  # Recognized-scheme set = .WHATWG_SPECIAL_SCHEMES; authority table =
  # .SPECIAL_AUTHORITY_SCHEMES, the same set minus `file`. Schemes are ASCII
  # case-insensitive (WHATWG URL Standard, scheme state; RFC 3986 section
  # 3.1), so each letter is a two-case class: byte mode does no
  # case-insensitive matching (ADR 0019, decision 2). The ICU `(?i)` this
  # replaced also folded U+017F, U+00DF and U+FB01 (`httpſ;`, `wß;`,
  # `ﬁle;`), which are not ASCII case variants of a scheme. The ordered
  # `;`/`:` delimiter after the alternation keeps a longer scheme (https) from
  # being truncated to a shorter prefix (http) and keeps non-scheme tokens
  # (httpx;) from matching.
  scheme_alt <- paste(
    .ascii_letter_classes(.WHATWG_SPECIAL_SCHEMES), collapse = "|"
  )
  authority_alt <- paste(
    .ascii_letter_classes(.SPECIAL_AUTHORITY_SCHEMES), collapse = "|"
  )

  # Step 2: leading `scheme;` -> `scheme:`, recognized schemes only. \1 keeps
  # the matched scheme's original case.
  url <- .bytes_replace(url, paste0("^(", scheme_alt, ");"), "\\1:")

  # Step 3: `scheme:` with fewer than two authority slashes -> `scheme://`,
  # authority-table schemes only. A single slash is COMPLETED to two, not
  # prefixed with two more (`http:/a` -> `http://a`, host `a`, as a browser
  # reads it): writing `http:///a` invented an empty authority, which the
  # `rfc3986` arm reads as such (RFC 3986 sec 3.2), so the row lost its host
  # (RURL-vmsmlflr). The `(?!/)` lookahead after the optional slash leaves an
  # already-slashed `scheme://` (incl. the step-2 output) and a longer run
  # (`scheme:///`) untouched. Under `whatwg` both spellings were the same URL
  # (the special authority slashes states skip every slash), so that arm does
  # not move.
  url <- .bytes_replace(
    url, paste0("^(", authority_alt, "):/?(?!/)"), "\\1://"
  )

  # Step 3b: a leading single `/` (not `//`, not `/\`, with tab/LF/CR between
  # them ignored) -> `file://` + input.
  if (identical(url_standard, "whatwg") && identical(scheme_policy, "infer")) {
    url <- .bytes_replace(
      url, "^(?=/(?![\\t\\n\\r]*[/\\\\]))", "file://"
    )
  }

  url
}

# Phase 3 (vector): path decoding, slash/dot normalization, index stripping,
# trailing-slash policy, and optional percent-encoding. Dot-segment resolution,
# and the genuinely scalar steps (index stripping, decoding), which run via
# vapply, see only the rows that can change (a `.bytes_detect()` mask), so real
# data pays for them on ~0 rows.
#
# Two ORTHOGONAL axes (ADR 0011), applied as independent, composing steps:
#   1. path IDENTITY (`path_identity`) -- the url_standard profile's
#      normalization of which percent-octets are canonicalized in the path a
#      URL denotes (".rfc3986_unreserved" / ".whatwg_preserve"; "none" =
#      default). Profile-internal; never a public argument.
#   2. path PRESENTATION (`path_encoding`) -- the public keep/encode/decode
#      readable-vs-browser rendering, which LAYERS on any identity mode.
# "decode" runs in front of the cleaning policies, since a clean URL is written
# in the letters it gives and must not change when it is cleaned again (#136).
# It never decodes a separator, so an encoded one stays data. "encode" is
# terminal.
.normalize_path_vec <- function(raw_path,
                                path_encoding,
                                path_normalization,
                                index_page_handling,
                                trailing_slash_handling,
                                path_identity = "none",
                                collapse_after_dots = FALSE,
                                index_slash_eligible = TRUE,
                                case_handling = "keep") {
  path <- raw_path
  if (path_identity != "none") {
    path <- .path_identity_step(path, path_encoding, path_identity)
  }
  # Decoding adds no "/" and folding none either, so what follows sees the
  # segments of the source, but in the letters that are written: `index%2Ehtml`
  # shown as `index.html` is an index page (#136).
  if (path_encoding == "decode") {
    path <- .path_present(path, path_encoding, path_identity)
  }
  path <- .path_fold_case(path, case_handling, path_encoding == "decode")
  if (path_normalization %in% c("collapse_slashes", "both")) {
    path <- .path_collapse_slashes(path)
  }
  if (path_normalization %in% c("dot_segments", "both")) {
    path <- .path_resolve_dots(path, path_identity)
  }
  # Slash collapsing on the dot-resolved path: the `whatwg` arm's clean_url-only
  # "both" (ADR 0020 D4a), where the WHATWG path state removes dot segments
  # first. It runs before index and trailing-slash handling, which then see
  # the collapsed path.
  if (isTRUE(collapse_after_dots)) {
    path <- .path_collapse_slashes(path)
  }
  if (index_page_handling == "strip") {
    if (trailing_slash_handling == "strip") {
      path <- .path_trailing_slash(path, "strip", index_slash_eligible)
    }
    path <- .path_strip_index(
      path, index_slash_eligible, slash = trailing_slash_handling != "strip"
    )
  }
  if (trailing_slash_handling != "none") {
    path <- .path_trailing_slash(
      path, trailing_slash_handling, index_slash_eligible
    )
  }
  if (path_encoding == "encode") {
    path <- .path_present(path, path_encoding, path_identity)
  }
  path
}

# `fun`, a function of one string, on the rows of `path` that `at` marks.
.path_map <- function(path, at, fun) {
  if (any(at)) {
    path[at] <- vapply(path[at], fun, character(1), USE.NAMES = FALSE)
  }
  path
}

# Identity: apply the profile's path-identity normalization.
.path_identity_step <- function(path, path_encoding, path_identity) {
  normalize <- if (path_identity == ".rfc3986_unreserved") {
    # url_standard = "rfc3986" (RURL-gjltzwmp, PRD S6.1): decode ONLY
    # unreserved percent-encoded octets, and do it BEFORE dot-segment removal
    # -- ordering is normative, not incidental. Decoding first folds an
    # encoded dot (%2E / %2E%2E) to a literal "."/".." segment, which the
    # dot_segments step then resolves via the existing literal matcher.
    # Reserved bytes (%2F, %3F, %23, ...) are never decoded here.
    .rfc_unreserved_normalize
  } else if (path_identity == ".whatwg_preserve" && path_encoding != "encode") {
    # url_standard = "whatwg" (RURL-bbmuehsx, PRD S6.1): never decode or
    # canonicalize existing percent-triplets. Dot-segment resolution uses
    # the encoded-dot-aware remover, so encoded dot segments (%2e/%2e%2e) still
    # resolve without a general decode.
    .whatwg_preserve_normalize
  }
  # "none" (`profile = "rfc-syntax"`: RFC 3986 syntax, no normalization) has
  # no identity step, so a triplet keeps its source hex case. The retired
  # no-selector profile uppercased it here, which is RFC 3986 section 6.2.2.1
  # case normalization (RURL-mbhuhwzk).
  if (is.null(normalize)) {
    return(path)
  }
  .path_map(
    path, !is.na(path) & .bytes_detect(path, "%", fixed = TRUE), normalize
  )
}

.path_collapse_slashes <- function(path) {
  mask <- !is.na(path) & nzchar(path)
  path[mask] <- gsub("/+", "/", path[mask], perl = TRUE)
  path
}

# Dot-segment resolution (RFC 3986 S5.2.4), or -- under the "whatwg" path
# profile (RURL-bbmuehsx) -- the encoded-dot-aware variant that recognizes
# "%2e"/"%2E" alongside literal "." without a general path decode. Both
# removers are identity for paths without a matching dot segment, so only
# candidate rows are processed.
.path_resolve_dots <- function(path, path_identity) {
  # Byte mode (ADR 0019): `%2e` either case is `%2[eE]`, which loses no fold
  # (ICU folds nothing else to "e").
  if (identical(path_identity, ".whatwg_preserve")) {
    dot_remover <- ._remove_dot_segments_whatwg
    detect_pattern <- "(?:^|/)(?:\\.|%2[eE]){1,2}(?:/|\\z)"
  } else {
    dot_remover <- ._remove_dot_segments
    detect_pattern <- "(?:^|/)\\.{1,2}(?:/|\\z)"
  }
  mask <- !is.na(path) & nzchar(path) & .bytes_detect(path, detect_pattern)
  if (any(mask)) {
    path[mask] <- dot_remover(path[mask])
  }
  path
}

# Index/default page stripping (only where such a trailing segment appears).
# `slash`: whether the slash of the directory stays.
.path_strip_index <- function(path, eligible, slash) {
  mask <- eligible & !is.na(path) & nzchar(path) &
    .bytes_detect(path, .INDEX_PAGE_TAIL)
  .path_map(path, mask, function(p) ._strip_index_page(p, slash))
}

# Trailing-slash policy (after normalization/index handling), in bytes. "strip"
# cuts every slash at the end, and leaves the root its one. Otherwise a missing
# slash is added, to an empty path as well: with an authority it is the root
# (RFC 3986 section 6.2.3), and a clean URL is only written with one (#136).
.path_trailing_slash <- function(path, handling, eligible) {
  mask <- eligible & !is.na(path)
  if (handling == "strip") {
    mask <- mask & endsWith(path, "/") & path != "/"
    cut <- .bytes_replace(path[mask], "(?<!/)/++\\z", "")
    cut[!nzchar(cut)] <- "/"
    path[mask] <- cut
  } else {
    mask <- mask & !endsWith(path, "/")
    path[mask] <- paste0(path[mask], "/")
  }
  path
}

# The path in one letter case. A non-ASCII letter and its escape are one
# spelling (WHATWG URL section 4.4, path state), so such escapes are decoded
# before the case changes. Those letters are then written as escapes, or as they
# are where `readable` says so. The escape of an ASCII character is another path
# than the character there, so it stays an escape, with its hex digits in
# capitals (RFC 3986 section 6.2.2.1). Only the letter in it changes: `%41`
# becomes `%61` (#167).
.path_fold_case <- function(path, case_handling, readable) {
  if (!case_handling %in% c("lower", "upper")) {
    return(path)
  }
  at <- !is.na(path)
  text <- .path_map(
    path[at], .bytes_detect(path[at], "%[89A-Fa-f][0-9A-Fa-f]"),
    .path_decode_non_ascii_one
  )
  text <- .pct_hex_upper(.apply_case_policy_vec(
    NA_character_, text, NA_character_, case_handling
  )$path)
  text <- .fold_escaped_letters(text, case_handling)
  if (!readable) {
    # The C0 control percent-encode set: every byte of a non-ASCII letter.
    text <- .whatwg_component_percent_encode(text, integer(0))
  }
  path[at] <- text
  path
}

# The escapes of A to Z (%41 to %5A) and a to z (%61 to %7A) as those of the
# same letters in the other case, which differ in their first hex digit only. No
# other octet is touched. The hex digits have to be capitals.
.fold_escaped_letters <- function(path, case_handling) {
  swap <- if (case_handling == "lower") {
    c("%4([1-9A-F])" = "%6\\1", "%5([0-9A])" = "%7\\1")
  } else {
    c("%6([1-9A-F])" = "%4\\1", "%7([0-9A])" = "%5\\1")
  }
  for (escape in names(swap)) {
    path <- .bytes_replace(path, escape, swap[[escape]], all = TRUE)
  }
  path
}

# One path with its well-formed non-ASCII triplets decoded, and no other.
.path_decode_non_ascii_one <- function(s) {
  .decode_triplets(s, "%[89A-Fa-f][0-9A-Fa-f]")
}

# Path presentation; `.normalize_path_vec()` says when each kind runs.
.path_present <- function(path, path_encoding, path_identity) {
  if (path_encoding == "decode") {
    # "decode" decodes only what RFC 3986 lets it decode without naming another
    # path: a triplet for an unreserved octet (section 6.2.2.2) and a run that
    # forms well-formed non-ASCII UTF-8 (the readable rendering). Every other
    # ASCII triplet stays as written -- reserved (`%2F`, `%3F`, `%23`, ...),
    # `%25`, controls, space and the other octets outside unreserved -- since
    # a reserved character and its triplet are not equivalent (section 2.2)
    # and `%2541` must not become a new triplet `%41` (RURL-eokizmdi). It used
    # to decode every triplet, so `/a%2Fb/c` presented as `/a/b/c`.
    ok <- !is.na(path)
    mask <- ok & .bytes_detect(path, "%", fixed = TRUE)
    # The decoded path is declared UTF-8, as `.pct_unescape()` declared it.
    pass <- ok & !mask
    if (any(pass)) {
      Encoding(path[pass]) <- "UTF-8"
    }
    path <- .path_map(path, mask, .path_decode_readable_one)
  } else if (path_encoding == "encode") {
    # "encode" only adds escapes, under every standard: it never decodes, so an
    # existing triplet (`%2F`, `%00`, `%41`) and every "/" and empty segment
    # stay as written (RURL-dbyavcjt). It used to decode the whole path and
    # escape each segment again, which turned `%2F` into a separator and lost
    # trailing empty segments: `/a%2Fb/` came back `/a/b/`, `/a//` came back
    # `/a/`. It escapes with the WHATWG path percent-encode set under the
    # WHATWG profile and with what RFC 3986 `pchar` leaves out otherwise.
    path <- if (identical(path_identity, ".whatwg_preserve")) {
      .whatwg_path_percent_encode(path)
    } else {
      .rfc3986_path_percent_encode(path)
    }
  }
  path
}

# The `path_encoding = "decode"` rendering of one path holding a "%"
# (RURL-eokizmdi). Each maximal run of `%XX` triplets is read as octets: an
# ASCII octet decodes only when it is RFC 3986 unreserved, and otherwise its
# triplet stays as written (hex case included); the non-ASCII octets decode
# where they form well-formed UTF-8 (`.web_utf8_token_regex`, RFC 3629) and
# are kept as uppercase triplets where they do not (RURL-yarkccco). A `%`
# that does not begin a triplet is left alone. A hex digit's triplet right
# behind such a `%`, or behind it and one hex digit, stays as written: decoded,
# it could finish a triplet that the input does not have (`%2%65` would be
# `%2e`, a dot; #95). Every later octet of a run stands behind that whole
# triplet or behind a character that is no part of one. Built from raw bytes,
# so the result is the same in every locale.
.path_decode_readable_one <- function(s) {
  .decode_triplets(s, "%[0-9A-Fa-f]{2}")
}

# Tables by octet (index = octet + 1). Unreserved: ALPHA / DIGIT / "-" / "." /
# "_" / "~" (RFC 3986 section 2.3). The value of a hex digit is NA for any other
# octet.
.OCTET_UNRESERVED <- 0:255 %in% c(
  0x30:0x39, 0x41:0x5A, 0x61:0x7A, 0x2D, 0x2E, 0x5F, 0x7E
)
.OCTET_HEX_VALUE <- local({
  value <- rep(NA_integer_, 256L)
  value[c(0x30:0x39, 0x41:0x46, 0x61:0x66) + 1L] <- c(0:15, 10:15)
  value
})

# The rule above, for the triplets of `s` that `pattern` matches. All of them
# are worked out together, so a triplet costs no R call of its own (#155).
.decode_triplets <- function(s, pattern) {
  at <- as.integer(gregexpr(pattern, s, perl = TRUE, useBytes = TRUE)[[1L]])
  if (at[1L] == -1L) {
    return(.bytes_utf8(s))
  }
  bytes <- charToRaw(s)
  hex_value <- function(place) .OCTET_HEX_VALUE[as.integer(bytes[place]) + 1L]
  octet <- 16L * hex_value(at + 1L) + hex_value(at + 2L)
  high <- octet >= 0x80L
  decode <- .OCTET_UNRESERVED[octet + 1L] & !.behind_cut_off_triplet(
    bytes, at, !is.na(.OCTET_HEX_VALUE[octet + 1L])
  )
  if (any(high)) {
    well_formed <- .in_well_formed_sequence(octet, at, high)
    decode <- decode | well_formed
    lone <- which(high & !well_formed)
    bytes[at[lone] + 1L] <- .web_hex_digits[octet[lone] %/% 16L + 1L]
    bytes[at[lone] + 2L] <- .web_hex_digits[octet[lone] %% 16L + 1L]
  }
  if (any(decode)) {
    first <- at[decode]
    bytes[first] <- as.raw(octet[decode])
    bytes <- bytes[-c(first + 1L, first + 2L)]
  }
  .bytes_utf8(rawToChar(bytes))
}

# For each triplet at `at`: whether it is one of `asked` and the octets in front
# of it end in a "%" that begins no triplet, alone or with one hex digit behind
# it. In front of a triplet that follows another stand two hex digits, never a
# "%".
.behind_cut_off_triplet <- function(bytes, at, asked) {
  out <- logical(length(at))
  asked <- which(asked & at > 1L)
  percent <- as.raw(0x25)
  before <- bytes[at[asked] - 1L]
  # A place 0 would drop out of the subscript; the octet there is `before`'s
  # own, which gives the same answer.
  second <- bytes[pmax(at[asked] - 2L, 1L)]
  out[asked] <- before == percent | (
    second == percent & !is.na(.OCTET_HEX_VALUE[as.integer(before) + 1L])
  )
  out
}

# For each triplet's octet: whether it belongs to a well-formed UTF-8 sequence
# of more than one octet, all written as triplets with nothing in between. The
# octets are laid out as one string for that, with a space for each ASCII octet
# and for each gap.
.in_well_formed_sequence <- function(octet, at, high) {
  n <- length(at)
  place <- seq_len(n) + cumsum(c(FALSE, at[-1L] - at[-n] != 3L))
  text <- rep(as.raw(0x20), place[n])
  text[place[high]] <- as.raw(octet[high])
  laid_out <- rawToChar(text)
  if (validUTF8(laid_out)) {
    return(high)
  }
  found <- gregexpr(
    .web_utf8_multi_regex, laid_out, perl = TRUE, useBytes = TRUE
  )[[1L]]
  inside <- logical(length(text))
  if (found[1L] != -1L) {
    size <- attr(found, "match.length")
    inside[rep.int(as.integer(found), size) + sequence(size) - 1L] <- TRUE
  }
  inside[place]
}

# Phase 4 (vector): the scheme `clean_url` PRESENTS under protocol policy
# (ADR 0010: the dial answers only how the scheme is presented in clean_url).
# It is never the parsed scheme: the `scheme` column, the verdicts and every
# parse-path classifier read `raw_scheme` (RURL-uxkksgtu; the serialize seam
# still reads `final_scheme`, but it always runs with
# protocol_handling = "keep", where the two agree). "http", "https" and
# "strip" act only on a row the parse read as http or https, and "strip" only
# on one with a host: under RFC 3986 `https:example.com/a` has none, and
# stripped it would be what `https://example.com/a` becomes (#164). A web
# presentation is not a license to rewrite or drop an arbitrary admitted
# scheme (ADR 0012; ADR 0017 D2 row 2), `mailto:user@example.com` must never
# present as an https URL, and no serializer is handed an NA scheme for a
# non-web row (`file:` keeps its optional host, `foo:` never renders "NA:").
# "none" never presents the http that scheme inference fabricated
# (`scheme_inferred`: the row reached the web parser with an "http://" prefix
# rurl added), a scheme-less `host:port` included (RURL-ndwnalfe). A row whose
# parse took the token as its scheme (`http:8080` or `example.com:8080` under
# RFC 3986, section 3.1) was not inferred and keeps it. So does a `//host` row,
# whose scheme is a setting's or the stand-in `http`: without one it would look
# like the path `host` (section 4.2, #165).
.derive_final_scheme_vec <- function(protocol_handling, scheme_inferred,
                                     raw_scheme, host) {
  web <- !is.na(raw_scheme) & .ascii_tolower(raw_scheme) %in% c("http", "https")
  switch(protocol_handling,
    none = ifelse(scheme_inferred, NA_character_, raw_scheme),
    strip = ifelse(web & !is.na(host) & nzchar(host), NA_character_,
                   raw_scheme),
    http = ifelse(web, "http", raw_scheme),
    https = ifelse(web, "https", raw_scheme),
    keep = raw_scheme
  )
}

# Phase 5 (vector): detect whether each host is an IP literal (IPv4, IPv6 or
# a bracketed RFC 3986 IPvFuture).
# NA/"" hosts are FALSE; IPv4 requires four dot-separated CANONICAL octets --
# 0..255 with NO leading zeros (D3: a leading zero is octal in inet_aton, so
# "192.168.010.1" silently means "192.168.8.1"; rurl refuses to guess and treats
# zero-padded octets as non-IP); IPv6 requires balanced brackets and either a
# valid embedded canonical dotted-quad tail or a conservative hex/colon match.
# This is the single strict IP validator, reused by the Phase-1 host-shape gate
# (.classify_input_host_vec) against the input token.
.detect_ip_host_vec <- function(raw_host) {
  n <- length(raw_host)
  valid_h <- !is.na(raw_host) & raw_host != ""

  # IPv4: four canonical octets (`.ICU_IPV4_CANONICAL`).
  ipv4 <- rep(FALSE, n)
  # Byte mode (ADR 0019) with ICU's `$` (`.ICU_END`), so a host that ends in
  # a final line terminator reads as it did.
  match4 <- .const_detect(raw_host, .ICU_IPV4_CANONICAL)
  match4[is.na(match4)] <- FALSE
  ipv4 <- valid_h & match4

  # IPv6.
  ipv6 <- rep(FALSE, n)
  has_open <- .bytes_detect(raw_host, "[", fixed = TRUE)
  has_close <- .bytes_detect(raw_host, "]", fixed = TRUE)
  balanced <- valid_h & (has_open == has_close)
  balanced[is.na(balanced)] <- FALSE

  # A detector, not stri_match_first_regex(), which reads past a U+FEFF that
  # starts its input (see .starts_with_bom()) and so read an address in
  # a mark-led host (RURL-opwjlnla); byte mode counts the mark.
  tail_match <- .const_detect(raw_host, .ICU_IPV6_IPV4_TAIL)
  tail_match[is.na(tail_match)] <- FALSE
  # The tail regex already enforces canonical octets, so a match is sufficient.
  has_tail <- balanced & tail_match
  ipv6[has_tail] <- TRUE

  # Conservative check for balanced hosts without an embedded dotted-quad tail.
  no_tail <- balanced & !has_tail
  if (any(no_tail)) {
    hex_shape <- .const_detect(raw_host, .ICU_IPV6_HEX_SHAPE)
    hex_shape[is.na(hex_shape)] <- FALSE
    has_colon <- .bytes_detect(raw_host, ":", fixed = TRUE)
    has_colon[is.na(has_colon)] <- FALSE
    ipv6[no_tail] <- (hex_shape & has_colon)[no_tail]
  }

  # IPvFuture: RFC 3986 sec 3.2.2's other IP-literal (RURL-zniwbsdh), so no
  # www, PSL, domain or IDNA step reads it as a name, and the Phase-1 gate
  # does not reject `[v1.fe80::1]` as a malformed IPv6 attempt. Recognizing
  # the shape accepts nothing: only the rfc3986 selector parses one
  # (`ip_future` in `.WEB_READING_RULES`, and the general route), and the
  # `whatwg` parsers still fail it.
  ipvfuture <- valid_h &
    .state_bytes_test(raw_host, .RFC3986_BRACKET_IPVFUTURE_RE)

  ipv4 | ipv6 | ipvfuture
}

# Phase 5b helper (vector): the WHATWG "ends in a number" checker
# (https://url.spec.whatwg.org/#ends-in-a-number-checker) -- the trigger that
# forces a host through the WHATWG IPv4 parser. Drops a single trailing dot,
# then returns TRUE when the FINAL label is a decimal integer (all ASCII digits,
# so leading-zero "09"/"08" count) or a hex literal ("0x"/"0X" + hex digits).
# Those are exactly the labels the IPv4 number parser accepts, so a TRUE host
# MUST parse to a valid IPv4 address or the whole host parse fails -- there is
# no reg-name fallback. This is broader than the all-numeric-parts is_ipv4ish
# flag: it also fires on mixed reg-name/number hosts (foo.09), hex/octal final
# labels (foo.0x4), trailing-dot forms (1.2.3.08.), and >4-part hosts the parser
# leaves literal (0x1.2.3.4.5.). NA/"" hosts are FALSE.
.host_ends_in_number_vec <- function(host) {
  n <- length(host)
  ok <- !is.na(host) & host != ""
  if (!any(ok)) {
    return(rep(FALSE, n))
  }
  # Drop one trailing "." (a single empty final part), then test the last
  # label. Byte mode (ADR 0019), keeping ICU's `$` and `.`: a final line
  # terminator stays after the trimmed dot. This was the ICU cut `^.*\.`
  # (through the last dot before the first terminator) and then the label
  # test `^[0-9]+$` or `^0[xX][0-9a-fA-F]*$`. Neither class takes a
  # terminator, so a host with an inner one was never a number; on any other
  # host the label after its last dot, or the whole host, is the one cut.
  # Read so, it is two linear tests, with no repeated group to overflow on a
  # host of millions of labels.
  trimmed <- .const_replace(host, .ICU_TRAILING_DOT, "")
  num <- .const_detect(trimmed, .ICU_NUMBER_LAST_LABEL)
  num[is.na(num)] <- FALSE
  if (any(num)) {
    num[num] <- !.const_detect(trimmed[num], .ICU_INNER_TERMINATOR)
  }
  ok & num
}

# Whether each host is the ICU `^\[.*\]$`: a "[", then no terminator but a
# final one, with a "]" before it. Byte mode, `perl = TRUE, useBytes = TRUE`
# (ADR 0019), with ICU's `.` and `$`. Base R rather than `.bytes_detect()`:
# this runs once per bracketed host, inside a vapply. NA is FALSE.
.ipv6_bracketed_shape <- function(host) {
  !is.na(host) & startsWith(host, "[") &
    grepl(.IPV6_BRACKETED_SHAPE, host, perl = TRUE, useBytes = TRUE) &
    !grepl(.ICU_INNER_TERMINATOR, host, perl = TRUE, useBytes = TRUE)
}

# Phase 5b helper (scalar): WHATWG IPv6 serializer for bracketed literals. The
# WHATWG host parser stores IPv6 as eight 16-bit pieces; dotted-quad tails are
# folded into two pieces before serialization, and the longest zero run is
# compressed (`[::127.0.0.1]` -> `[::7f00:1]`). Invalid inputs return unchanged,
# and the host model behind this makes no IPv6 validity decision: a route that
# builds a bracketed host must validate it first, as `.web_parse_host()` and
# `.whatwg_file_ipv6_host()` do (RURL-ohtwkdgi).
.serialize_whatwg_ipv6_host <- function(host) {
  # The shape test lets one final line terminator follow the "]". The stringi
  # cut `stri_sub(host, 2L, -2L)` then dropped only the terminator, `inner`
  # kept the "]", no hextet parsed and the host came back unchanged, as it
  # does here directly. Every other row ends in "]" and holds no terminator,
  # so `inner` is bytes 2 to n - 1 (ADR 0019).
  if (!.ipv6_bracketed_shape(host) || !endsWith(host, "]")) {
    return(host)
  }
  inner <- .bytes_cut(host, 2L, nchar(host, type = "bytes") - 1L)
  hextets <- .whatwg_ipv6_hextets(.whatwg_ipv6_fold_quad(inner))
  if (is.null(hextets)) {
    return(host)
  }
  words <- strtoi(hextets, base = 16L)
  paste0("[", .ipv6_text(words, .ipv6_zero_run(words)), "]")
}

# An address with its dotted-quad tail, if it has one, written as two hextets.
.whatwg_ipv6_fold_quad <- function(inner) {
  # The byte length of the head through the last ":".
  colon <- .last_byte_index(inner, ":")
  if (colon == 0L) {
    return(inner)
  }
  # The test runs base R on a constant of this file, as `.const_detect()`
  # does. It admits only octets of 0 to 255.
  quad <- .bytes_cut(inner, colon + 1L, nchar(inner, type = "bytes"))
  if (!grepl(.IPV6_QUAD_TAIL, quad, perl = TRUE, useBytes = TRUE)) {
    return(inner)
  }
  octets <- as.integer(strsplit(quad, ".", fixed = TRUE)[[1L]])
  paste0(
    .bytes_cut(inner, 1L, colon),
    sprintf("%x", octets[1L] * 256L + octets[2L]), ":",
    sprintf("%x", octets[3L] * 256L + octets[4L])
  )
}

# The eight hextets of an address, "0" for each one its "::" stands for, or
# NULL where it is not one.
.whatwg_ipv6_hextets <- function(inner) {
  # Both splits keep a trailing empty field (the stri_split_fixed() reading,
  # ADR 0005), not strsplit()'s: strsplit() drops an empty last field, so
  # `"1::"` split to "1" and `[1:2:3:4:5:6:7::]` went down the no-"::" branch
  # unserialized (RURL-sqmhtldq), and `"8:"` split to "8", quietly repairing
  # an invalid trailing ":". Empty fields now survive and fail.
  parts <- .const_split_keep_trailing(inner, "::")
  if (length(parts) > 2L) {
    return(NULL)
  }
  split_side <- function(x) {
    if (is.na(x) || x == "") {
      return(character(0))
    }
    .const_split_keep_trailing(x, ":")
  }
  hextets <- split_side(parts[1L])
  if (length(parts) == 2L) {
    # A "::" stands for at least one hextet, so beside eight written ones the
    # count comes out wrong and the address fails below.
    right <- split_side(parts[2L])
    zero_count <- 8L - length(hextets) - length(right)
    hextets <- c(hextets, rep("0", max(zero_count, 1L)), right)
  }
  if (length(hextets) == 8L && all(grepl("^[0-9A-Fa-f]{1,4}$", hextets))) {
    hextets
  }
}

# Phase 5b helper (vector): delegates IPv6 WHATWG serialization to the scalar
# parser only for bracketed rows that can change.
.serialize_whatwg_ipv6_hosts_vec <- function(host) {
  out <- host
  elig <- !is.na(host) &
    .const_detect(host, .ICU_IPV6_SERIALIZABLE)
  elig[is.na(elig)] <- FALSE
  if (any(elig)) {
    out[elig] <- vapply(
      host[elig], .serialize_whatwg_ipv6_host, character(1),
      USE.NAMES = FALSE
    )
  }
  out
}

# Phase 5b (vector): the url_standard host IPv4/reg-name model (RURL-luwvkwhd,
# PRD §6.2).
#
# The web parser already coerces numeric IPv4 forms itself (2130706433 ->
# 127.0.0.1,
# 192.168.010.1 -> 192.168.8.1) and keeps out-of-range / over-arity forms
# literal (256.1.1.1, 1.2.3.4.5). So `engine_host` is the coerced spelling and
# `input_host` (the original pre-parse token) is the un-coerced one. For an
# IPv4 attempt (`is_attempt`):
#   - rfc3986: parse faithfully as a reg-name -- restore the original token and
#     treat it as an IP only if the ORIGINAL was already a canonical quad.
#     Never fatal (every such token is a valid RFC 3986 reg-name).
#   - whatwg: every host that ends in a number is read by the WHATWG IPv4
#     parser (`.whatwg_ipv4_read()`, i.e. `raddr::addr_whatwg()`). An address
#     replaces the host; a failure (out-of-range, > 4 parts, a digit outside
#     its radix) makes the row fatal.
# Non-attempt hosts (ordinary names, IPv6, missing) pass through untouched.
# `stops_mapped` marks the hosts whose full stops were not all ASCII before the
# parse (`.map_whatwg_domain_separators_vec()`).
# Returns updated `host`, `is_ip`, and a `fatal` mask the caller folds into the
# null-row set.
.apply_host_standard_model_vec <- function(input_host, engine_host,
                                           is_ip_engine, url_standard,
                                           is_attempt,
                                           stops_mapped = rep(FALSE, n)) {
  n <- length(engine_host)
  host <- engine_host
  is_ip <- is_ip_engine
  fatal <- rep(FALSE, n)

  if (identical(url_standard, "rfc3986")) {
    # Reg-name: keep the original token; IP only if it was already canonical.
    # RFC 3986 has no numeric-host special case, so the all-numeric is_ipv4ish
    # attempt set is the right (and unchanged) trigger here.
    att <- is_attempt & !is.na(is_attempt)
    if (any(att)) {
      input_canonical <- .detect_ip_host_vec(input_host)
      host[att] <- input_host[att]
      is_ip[att] <- input_canonical[att]
    }
  } else {
    # WHATWG: a host that "ends in a number" MUST parse as IPv4 or the whole
    # host parse fails -- independent of whether the web parser coerced it.
    # This trigger (not is_ipv4ish) closes the gap where obfuscated/mixed forms
    # the web parser leaves as reg-names (foo.09, foo.0x4, 1.2.3.08.,
    # 0x1.2.3.4.5.)
    # bypassed the gate and were wrongly accepted with warning-invalid-tld.
    #
    # The trigger is read in the HOST PARSER's own order (RURL-lxdwuacn):
    # percent-decode, then domain-to-ASCII, and only THEN "ends in a number"
    # (#concept-host-parser steps 3-6). `engine_host` is already
    # percent-decoded under this profile (`host_pct`, R/parse-web.R), and the
    # UTS-46 mapping is applied here for the test only -- the recorded host
    # keeps its Unicode spelling, since `host_encoding` selects the rendering
    # later. Reading the trigger off the SOURCE token missed both spellings
    # WPT pins: `%30%78%63%30%2e%30%32%35%30.01` decodes to `0xc0.0250.01` and
    # the fullwidth `０Ｘｃ０．０２５０．０１` maps to it, and each is
    # `192.168.0.1`. The web parser itself never takes the IPv4 reading of a
    # token holding a "%", and that stays so: it reproduces the engine it was
    # calibrated against (ADR 0018); this is the standard's host MODEL, layered
    # over it, and the address reading it applies is the standard's IPv4
    # parser as `raddr` owns it (`.whatwg_ipv4_read()`, ADR 0018's
    # 2026-10-09 amendment). An NA there is the IPv4 parser's failure, which
    # fails the host and so the URL.
    # `startsWith()`: stri_startswith_fixed() reads past a U+FEFF that starts
    # its input (see .starts_with_bom()), and a host led by the mark is not
    # bracketed (RURL-opwjlnla).
    reg_like <- !is.na(host) & host != "" & !startsWith(host, "[")
    reg_like[is.na(reg_like)] <- FALSE
    # A percent-encoded U+3002, U+FF0E or U+FF61 is a full stop once decoded,
    # as a raw one is (RURL-esztpdhx): UTS #46 maps all three to "." before it
    # splits labels. The raw spelling was mapped before the parse
    # (.map_whatwg_domain_separators_vec()), so the decoded one is mapped here,
    # and both spellings reach the PSL and the status as the same host. Left
    # unmapped, a trailing one failed the row: punycoder 1.3.0's domain to
    # ASCII rejects the empty last label a MAPPED full stop leaves (`a。`
    # gives NA where `a.` gives `a.`), so `http://example.com%E3%80%82/` was
    # an error where WHATWG gives the host `example.com.`. Only a non-ASCII
    # host can hold one, and a host that held nothing else is ASCII after it.
    nonascii_all <- reg_like & .bytes_detect(host, .NON_ASCII_BYTE)
    nonascii_all[is.na(nonascii_all)] <- FALSE
    given_nonascii <- nonascii_all | (reg_like & stops_mapped)
    if (any(nonascii_all)) {
      host[nonascii_all] <- .bytes_replace(
        host[nonascii_all], .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE
      )
      nonascii_all[nonascii_all] <-
        .bytes_detect(host[nonascii_all], .NON_ASCII_BYTE)
    }
    candidate <- host
    mapped <- rep(NA_character_, n)
    if (any(nonascii_all)) {
      mapped[nonascii_all] <- .whatwg_domain_to_ascii(host[nonascii_all])
      use_mapped <- nonascii_all & !is.na(mapped)
      candidate[use_mapped] <- mapped[use_mapped]
    }
    # The standard asks for forbidden code points in the mapped host. The
    # mapping leaves each one in place but for "<" and ">" with a U+0338 behind
    # it (`.web_joined_bytes()`, #117). So a host that holds one of the two goes
    # on as mapped, and the test below reads that.
    joined <- which(nonascii_all & !is.na(mapped) &
                      .bytes_detect(host, "[<>]"))
    host[joined] <- mapped[joined]
    att <- reg_like & .host_ends_in_number_vec(candidate)
    if (any(att)) {
      ipv4 <- .whatwg_ipv4_read(candidate[att])
      canonical <- !is.na(ipv4)
      host[att] <- ifelse(canonical, ipv4, candidate[att])
      is_ip[att] <- canonical
      fatal[att] <- !canonical
    }
    # The domain parser lets a failed ToASCII pass only where the domain is
    # ASCII as given (WHATWG URL section 3.3). A host that is ASCII now but held
    # another full stop is not, so an invalid `xn--` label fails it (#84). The
    # hosts that are still not ASCII went through ToASCII above.
    asked <- which(given_nonascii & !nonascii_all)
    fatal[asked] <- fatal[asked] | .uts46_error_vec(host[asked])

    # WHATWG forbidden host/domain code points (RURL-jfuqpwvh). A special-scheme
    # host is a DOMAIN: WHATWG fails the host parse if domain-to-ASCII produces
    # a forbidden domain code point, or if domain-to-ASCII itself fails (a
    # disallowed / ignored-to-empty code point). rurl previously accepted these
    # as reg-names with warning-no-tld; the whatwg profile now rejects them
    # (flips the ADR 0004 boundary; governed axis per ADR 0007). Two narrow
    # signals on the resolved reg-name host (IP literals excluded):
    #   (B) an ASCII forbidden code point survives to the host (| ^ DEL space %
    #       and structural bytes) -- a cheap charclass, catches what UTS-46
    #       leaves intact (or, for DEL, silently drops);
    #   (A) a NON-ASCII host fails UTS-46 domain-to-ASCII (U+FFFD/U+FFFF
    #       noncharacters, a soft-hyphen-only host collapsing to empty) -- one
    #       vectorized .whatwg_domain_to_ascii() over just the non-ASCII rows;
    #       or its domain-to-ASCII RESULT holds a forbidden code point, which is
    #       where WHATWG tests for one: U+FF03, U+FF0F, U+FF1F, U+FF1A, U+FF05,
    #       U+00A0 and U+3000 map to # / ? : % and space (RURL-crsrkcoh).
    reg <- !is_ip & !is.na(host) & host != ""
    if (any(reg)) {
      bad_cp <- reg & .bytes_detect(host, .WHATWG_FORBIDDEN_HOST_CP_BYTES)
      bad_cp[is.na(bad_cp)] <- FALSE
      fatal <- fatal | bad_cp

      # `mapped` is the one domain-to-ASCII pass above, computed over every
      # non-ASCII reg-name; a row still non-ASCII here was not an address.
      nonascii <- reg & !bad_cp & .bytes_detect(host, .NON_ASCII_BYTE)
      nonascii[is.na(nonascii)] <- FALSE
      bad_mapped <- nonascii & !is.na(mapped) &
        .bytes_detect(mapped, .WHATWG_FORBIDDEN_HOST_CP_BYTES)
      bad_mapped[is.na(bad_mapped)] <- FALSE
      fatal <- fatal | (nonascii & is.na(mapped)) | bad_mapped
    }

    # WHATWG IPv6 serializer (RURL-thjmzaam): bracketed IPv6 literals serialize
    # as eight 16-bit pieces with zero compression; an embedded dotted-quad IPv4
    # tail never remains dotted.
    host <- .serialize_whatwg_ipv6_hosts_vec(host)
  }

  list(host = host, is_ip = is_ip, fatal = fatal)
}

# Phase 7 (vector, RURL-jhsbzmsj): the PSL ANNOTATION candidate for a host.
#
# `rfc3986` keeps a reg-name's percent-encoding in the host IDENTITY (host_pct =
# "keep"), because the RFC profile has to be source-preserving. The PSL cannot
# read a label containing "%", so a percent-encoded IDN host would carry no
# domain/TLD at all. RFC 3986 §3.2.2 explicitly admits percent-encoded UTF-8
# non-ASCII names in reg-name and requires IDNA transformation before a DNS
# lookup, while §6.2.2.2 authorizes only unreserved decoding for URI
# normalization -- so the decoded view is a legitimate basis for a DNS-facing
# ANNOTATION even though it must never become the identity.
#
# Hence: decode EXACTLY ONCE as UTF-8, solely to build the candidate. This must
# not affect acceptance, `final_host`, serialization, or identity -- it is
# reachable only from this function, which returns domain/TLD and nothing else.
#
# "Exactly once" is well defined here because no ACCEPTED host can carry a
# literal "%": an input spelling one (`%25`) is rejected under every profile, so
# a "%" in `final_host` is always an undecoded triplet. Verified across the
# whole octet sweep, not assumed.
#
# A failed decode (a malformed triplet, a decoded NUL) or a decode that is not
# valid UTF-8 yields NA -- the `unknown` annotation. `validUTF8()` is the
# validator on purpose: it is byte-based and locale-independent (the
# RURL-kmpnbvdl defect class), and strict enough to reject overlong forms and
# encoded surrogates, which are not legitimate spellings of a code point.
#
# Everything after the decode is the EXISTING pslr path, deliberately: the
# annotation for an `rfc3986` host then agrees with the one `whatwg` computes
# for the same decoded host, including its rejections (U+FFFD stays unknown, a
# soft hyphen is mapped away by IDNA).
.psl_annotation_host_vec <- function(hosts) {
  candidate <- hosts
  pct <- .bytes_detect(hosts, "%", fixed = TRUE)
  pct[is.na(pct)] <- FALSE
  if (!any(pct)) {
    return(candidate)
  }
  candidate[pct] <- vapply(hosts[pct], function(one) {
    decoded <- .web_host_percent_decode(one)
    if (is.null(decoded) || !validUTF8(decoded)) {
      return(NA_character_)
    }
    Encoding(decoded) <- "UTF-8"
    decoded
  }, character(1), USE.NAMES = FALSE)
  candidate
}

# Phase 7 (vector): derive the registrable domain and TLD from each host using
# the Public Suffix List. This is the hot path: pslr is queried ONCE per output
# spelling over the UNIQUE non-IP hosts (host-level de-dup; many URLs share a
# host) rather than once per URL. `host_encoding` selects the emitted spelling,
# mirroring get_host(): "unicode" decodes IDNs, "idna" emits ASCII A-labels, and
# "keep" follows each input host's own spelling (ASCII if it is an A-label).
#
# The PSL is queried on the name a host stands for (`.lookup_name_vec()`), never
# on the identity host -- the two differ only for a percent-encoded `rfc3986`
# reg-name.
.derive_domain_tld_vec <- function(final_host, is_ip_host, tld_source,
                                   host_encoding = "keep", engine = NULL) {
  n <- length(final_host)
  domain <- rep(NA_character_, n)
  tld <- rep(NA_character_, n)
  annot_host <- .lookup_name_vec(final_host)
  elig <- !is_ip_host & !is.na(annot_host) & annot_host != ""
  if (!any(elig)) {
    return(list(domain = domain, tld = tld))
  }

  hosts <- annot_host[elig]
  uniq_hosts <- unique(hosts)

  spelling <- if (host_encoding == "idna") {
    rep("ascii", length(uniq_hosts))
  } else if (host_encoding == "unicode") {
    rep("unicode", length(uniq_hosts))
  } else {
    ifelse(.host_is_ace_vec(uniq_hosts), "ascii", "unicode")
  }

  dom_uniq <- rep(NA_character_, length(uniq_hosts))
  tld_uniq <- rep(NA_character_, length(uniq_hosts))

  ascii_mask <- spelling == "ascii"
  if (any(ascii_mask)) {
    dom_uniq[ascii_mask] <- .psl_registered_domain(
      uniq_hosts[ascii_mask], tld_source, "ascii", engine
    )
    tld_uniq[ascii_mask] <- .psl_public_suffix(
      uniq_hosts[ascii_mask], tld_source, "ascii", engine
    )
  }
  uni_mask <- !ascii_mask
  if (any(uni_mask)) {
    dom_uniq[uni_mask] <- .psl_registered_domain(
      uniq_hosts[uni_mask], tld_source, "unicode", engine
    )
    tld_uniq[uni_mask] <- .psl_public_suffix(
      uniq_hosts[uni_mask], tld_source, "unicode", engine
    )
  }

  pos <- match(hosts, uniq_hosts)
  domain[elig] <- dom_uniq[pos]
  tld[elig] <- tld_uniq[pos]
  list(domain = domain, tld = tld)
}

# Phase 9 (vector): re-encode (non-IP) hosts to IDNA/Punycode or Unicode on
# request. The Punycode round-trip semantics are owned by the DO-NOT-ALTER
# helpers .normalize_and_punycode_vec()/.punycode_to_unicode_vec() (domain.R);
# this phase only selects the eligible rows and keeps the pre-encode host when
# the encode returns NA, or when ToUnicode records an error
# (`.host_to_unicode_vec()`). Under `whatwg` the default ("keep") presentation
# is NOT a no-op: it returns the host as the WHATWG host parser records it, the
# UTS-46-mapped ASCII form (RUL-002, RUL-034; see
# .whatwg_host_presentation_vec()).
.apply_host_encoding_vec <- function(final_host, host_encoding, is_ip_host,
                                     url_standard = "whatwg") {
  host_for_clean <- final_host
  if (host_encoding == "keep" && !.is_whatwg(url_standard)) {
    return(host_for_clean)
  }
  elig <- !is.na(final_host) & final_host != "" & !is_ip_host
  if (!any(elig)) {
    return(host_for_clean)
  }

  subset <- final_host[elig]
  if (.is_whatwg(url_standard)) {
    host_for_clean[elig] <- .whatwg_host_presentation_vec(subset, host_encoding)
    return(host_for_clean)
  }
  # Under `rfc3986` the host IDENTITY preserves its source spelling: section
  # 6.2.2.2 lets only unreserved triplets decode, so `a%C2%ADb` stays written
  # that way (`host_pct = "keep"`, R/parse-web.R). IDNA and Unicode are
  # PRESENTATIONS of that identity, and both need real code points -- UTS-46
  # has nothing to say about the characters "%", "C", "2". So decode here,
  # where the rendering is chosen, rather than in the parse, where it would
  # change what the host IS (the ADR 0011 separation).
  #
  # Scoped to `rfc3986` precisely because that is the only profile that leaves
  # a triplet standing; `whatwg` has already decoded the host once, and
  # decoding again would strip a LEVEL of encoding (`a%2560b` -> `a%60b` ->
  # "a`b") rather than reveal one.
  #
  # The decode reveals only what names the same host (RURL-rhwcrezl): see
  # `.rfc_host_decode_for_presentation()`. A host that still holds a triplet
  # after it (a reserved, `%25` or control octet, or a run that is not UTF-8)
  # has no other spelling, so it keeps its source spelling, as "keep" gives;
  # so does a host whose IDNA encode fails, or whose ToUnicode records an error
  # (`.host_to_unicode_vec()`, #83).
  src <- subset
  held <- rep(FALSE, length(subset))
  if (identical(url_standard, "rfc3986")) {
    subset <- .finished_name_vec(subset)
    held <- is.na(subset)
  }
  if (host_encoding == "idna") {
    # A name that was mapped is in its ASCII form.
    todo <- !held & !.bytes_detect(src, "%[89A-Fa-f]") &
      !.bytes_detect(src, .NON_ASCII_BYTE)
    subset[todo] <- .normalize_and_punycode_vec(subset[todo])
    held <- is.na(subset)
  } else {
    todo <- !held
    subset[todo] <- .host_to_unicode_vec(subset[todo], src[todo])
  }
  subset[held] <- src[held]
  host_for_clean[elig] <- subset
  host_for_clean
}

# The one name that an `rfc3986` host with percent-encoded UTF-8 stands for, in
# ASCII, or NA for a host that has no other spelling than its own (RUL-046). UTS
# #46 section 4 maps a name before it encodes it (#118): a capital turns small
# and `U+3002` becomes a dot. Only a decoded host holds anything to map. A name
# that maps to a character no `rfc3986` host may hold, such as `"`, or to an
# address, such as `127.0.0.1`, would be no host or another one.
.finished_name_vec <- function(host) {
  name <- .rfc_host_decode_for_presentation(host)
  mapped <- which(.bytes_detect(name, .NON_ASCII_BYTE))
  ascii <- .whatwg_domain_to_ascii(name[mapped])
  ascii[!.bytes_detect(ascii, .RFC3986_REG_NAME) |
          .host_ends_in_number_vec(ascii)] <- NA_character_
  name[mapped] <- ascii
  name
}

# The name of each host to ask the Public Suffix List about, and to compare with
# another name: the one that every form of the host ends up with, so that
# `domain`, the clean host and its `www.` speak of one site. A host with
# triplets that has no finished name is never spelled in another way, so its
# decoded characters do.
.lookup_name_vec <- function(hosts) {
  at <- which(.bytes_detect(hosts, "%", fixed = TRUE))
  if (length(at) == 0L) {
    return(hosts)
  }
  decoded <- .psl_annotation_host_vec(hosts[at])
  name <- .finished_name_vec(hosts[at])
  # In Unicode, unless the host spells an `xn--` label itself.
  dotted <- .bytes_replace(decoded, .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE)
  text <- which(!is.na(name) & !.host_is_ace_vec(dotted))
  name[text] <- .host_to_unicode_vec(name[text], name[text])
  hosts[at] <- ifelse(is.na(name), decoded, name)
  hosts
}

# A `reg-name` of RFC 3986 section 3.2.2 that is not empty and has no triplet.
.RFC3986_REG_NAME <- "\\A[A-Za-z0-9._~!$&'()*+,;=-]+\\z"

# The `rfc3986` host decode ahead of the IDNA / Unicode presentation
# (RURL-rhwcrezl). A reserved character and its triplet name different URIs
# (RFC 3986 section 2.2) and only an unreserved triplet may decode (section
# 6.2.2.2), so this decodes exactly what `path_encoding = "decode"` does
# (`.path_decode_readable_one()`, RURL-eokizmdi): unreserved triplets and runs
# of well-formed non-ASCII UTF-8. Every other triplet stays as written, and a
# host that still holds one comes back NA, for the caller to keep its source
# spelling. So does one whose decode gives a character that maps to a delimiter
# (`.UTS46_DELIMITER_LOOKALIKES`, #112). It used to decode every triplet with
# `utils::URLdecode()`, so `a%2Fb` presented as `a/b` (host `a`, path `/b/` on
# re-parse), `%25` as a lone `%` and `hello%00` as `hello`.
.rfc_host_decode_for_presentation <- function(host) {
  pct <- !is.na(host) & grepl("%[0-9A-Fa-f]{2}", host, perl = TRUE)
  if (!any(pct)) {
    return(host)
  }
  dec <- vapply(host[pct], .path_decode_readable_one, character(1),
    USE.NAMES = FALSE
  )
  held <- grepl("%[0-9A-Fa-f]{2}", dec, perl = TRUE) |
    .holds_delimiter_lookalike(dec)
  dec[held] <- NA_character_
  host[pct] <- dec
  host
}

# The code points beyond ASCII that UTS #46 maps to a WHATWG forbidden domain
# code point: a space, or one of # % / : < > ? @ [ \ ] ^ | (`U+FF0F`, the
# fullwidth slash; `U+2100`, which maps to "a/c"). NFKC maps the same ones. A
# tool that applies either to a URL before it splits it would read
# `evil.com<U+FF0F>.good.test` as the host `evil.com` (#112).
.UTS46_DELIMITER_LOOKALIKES <- c(
  0x00A0L, 0x00A8L, 0x00AFL, 0x00B4L, 0x00B8L, 0x02D8L:0x02DDL, 0x037AL,
  0x0384L, 0x0385L, 0x1FBDL, 0x1FBFL:0x1FC1L, 0x1FCDL:0x1FCFL,
  0x1FDDL:0x1FDFL, 0x1FEDL, 0x1FEEL, 0x1FFDL, 0x1FFEL, 0x2000L:0x200AL,
  0x2017L, 0x202FL, 0x203EL, 0x2047L:0x2049L, 0x205FL, 0x2100L, 0x2101L,
  0x2105L, 0x2106L, 0x2A74L, 0x3000L, 0x309BL, 0x309CL, 0xFC5EL:0xFC63L,
  0xFDFAL, 0xFDFBL, 0xFE13L, 0xFE16L, 0xFE47L:0xFE4CL, 0xFE55L, 0xFE56L,
  0xFE5FL, 0xFE64L, 0xFE65L, 0xFE68L, 0xFE6AL, 0xFE6BL, 0xFE70L, 0xFE72L,
  0xFE74L, 0xFE76L, 0xFE78L, 0xFE7AL, 0xFE7CL, 0xFE7EL, 0xFF03L, 0xFF05L,
  0xFF0FL, 0xFF1AL, 0xFF1CL, 0xFF1EL:0xFF20L, 0xFF3BL:0xFF3EL, 0xFF5CL,
  0xFFE3L
)

# Whether each string holds one of them. A decoded octet run that is not UTF-8
# never gets here: the decode leaves it as triplets.
.holds_delimiter_lookalike <- function(x) {
  vapply(x, function(one) {
    any(utf8ToInt(one) %in% .UTS46_DELIMITER_LOOKALIKES)
  }, logical(1), USE.NAMES = FALSE)
}

# WHATWG host presentation (RUL-002, RUL-034). The WHATWG host parser runs
# UTS-46 "domain to ASCII" (Transitional_Processing false, CheckHyphens false,
# UseSTD3ASCIIRules false, VerifyDnsLength false) and the URL record stores that
# ASCII host; "domain to Unicode" is UTS-46 ToUnicode of it (UTS #46 section 4,
# 4.2, 4.3). So under `whatwg` every spelling is a rendering of ONE mapped form:
#   idna    -> ToASCII(host)
#   keep    -> ToASCII(host): the host as parsed, whatever spelling the input
#              used (RUL-034, superseding RUL-002's keep clause); Stage B picks
#              the ASCII `domain`/`tld` for it too, so host and domain agree.
#   unicode -> ToUnicode(ToASCII(host)), the display form (ADR 0020 D5), or the
#              ASCII host where ToUnicode records an error (#83).
# The mapped form is computed once via `punycoder::host_normalize()`
# (`.whatwg_domain_to_ascii()`) -- the call the `idna` branch already made,
# never the ADR 0002 helpers, which stay the reversible (unmapped) renderers of
# the `rfc3986` arm. When domain-to-ASCII fails the pre-encode host
# is kept, as before.
.whatwg_host_presentation_vec <- function(subset, host_encoding) {
  mapped <- .whatwg_domain_to_ascii(subset)
  retry <- is.na(mapped)
  if (any(retry)) {
    mapped[retry] <- .normalize_and_punycode_vec(subset[retry])
  }
  keep_orig <- is.na(mapped)
  mapped[keep_orig] <- subset[keep_orig]
  if (host_encoding == "idna" || host_encoding == "keep") {
    return(mapped)
  }
  # Only an ACE label decodes to anything other than itself; skip the
  # Punycode pass (and its cache) for the all-ASCII majority.
  ace_mapped <- .host_is_ace_vec(mapped)
  if (any(ace_mapped)) {
    mapped[ace_mapped] <- .host_to_unicode_vec(mapped[ace_mapped])
  }
  mapped
}

# Unicode case mapping, pinned to .ASCII_SAFE_ICU_LOCALE, that keeps a leading
# U+FEFF. stri_trans_toupper() and stri_trans_tolower() drop a U+FEFF that
# starts their input (see .starts_with_bom()), so `case_handling` lost the mark
# from a host or path led by it (RURL-opwjlnla). A row led by the mark is mapped
# with an ASCII "0" spliced on first and cut off as a byte: "0" maps to itself
# in both directions and is neither cased nor case-ignorable, so it ends a
# Final_Sigma context exactly as the start of the string does. Other rows take
# the plain call, so they cannot move.
.unicode_case_map_vec <- function(x, upper) {
  map <- if (upper) stringi::stri_trans_toupper else stringi::stri_trans_tolower
  out <- map(x, locale = .ASCII_SAFE_ICU_LOCALE)
  bom_led <- .starts_with_bom(x)
  if (any(bom_led)) {
    out[bom_led] <- .bytes_cut(
      map(paste0("0", x[bom_led]), locale = .ASCII_SAFE_ICU_LOCALE), 2L,
      .Machine$integer.max
    )
  }
  out
}

# Hosts in capitals. A letter beyond ASCII takes its capital only where the
# lower case of that capital is the letter again. U+00DF would become "SS" and
# U+017F "S", and both name another host (#110): those stay as they are, and so
# do U+0131, U+03C2 and the ligatures. The mapping goes by code point, so the
# letters around one never decide its case.
.host_upper_vec <- function(host) {
  out <- .ascii_toupper(host)
  asked <- which(.bytes_detect(host, .NON_ASCII_BYTE) & validUTF8(host))
  if (length(asked) == 0L) {
    return(out)
  }
  points <- lapply(out[asked], utf8ToInt)
  distinct <- unique(unlist(points))
  distinct <- distinct[distinct > 127L]
  letter <- intToUtf8(distinct, multiple = TRUE)
  capital <- .unicode_case_map_vec(letter, upper = TRUE)
  same <- nchar(capital, type = "chars") == 1L &
    .unicode_case_map_vec(capital, upper = FALSE) == letter
  capital <- vapply(capital[same], utf8ToInt, 1L, USE.NAMES = FALSE)
  out[asked] <- vapply(points, function(cp) {
    at <- match(cp, distinct[same])
    cp[!is.na(at)] <- capital[at[!is.na(at)]]
    intToUtf8(cp)
  }, "")
  out
}

# Phase 10 (vector): apply the case policy to host, path, and scheme.
.apply_case_policy_vec <- function(host_output, path_output, scheme_output,
                                   case_handling) {
  # The HOST branch splits by DIRECTION (RURL-ugfpuotu).
  #
  # LOWERING a host is protocol syntax: RFC 3986 section 6.2.2.1 and the WHATWG
  # URL Standard both normalize hosts to lowercase, and WHATWG spells it "ASCII
  # lowercase". So `lower` / `lower_host` use the ASCII-only helper, which takes
  # locale, ICU version, and Unicode version out of the path entirely -- a
  # Turkish/Azeri session can no longer map "I" -> "ı" and silently name a
  # DIFFERENT domain. That is the bug being fixed here, and it is a LOWERING
  # bug.
  #
  # UPPERCASING a host is not protocol syntax at all: no standard ever
  # uppercases a host. `case_handling = "upper"` is a user-facing presentation
  # transform rurl offers as a convenience, in the same category as the path
  # branch below -- so the "syntax => ASCII-only" rule does not reach it, and
  # letters beyond ASCII are mapped too, wherever the capital still stands for
  # the same letter (`.host_upper_vec()`, #110). ASCII-only
  # uppercasing would mangle a non-ASCII host into mixed case
  # ("bücher.example" -> "BüCHER.EXAMPLE"), which serves nobody.
  h_mask <- !is.na(host_output) & host_output != ""
  if (any(h_mask)) {
    if (.lowers_host(case_handling)) {
      # Case folding applies to the reg-name, not to the hex digits of a
      # surviving percent-triplet, which RFC 3986 section 6.2.2.1 renders
      # uppercase (RURL-savatsuc).
      host_output[h_mask] <- .pct_hex_upper(
        .ascii_tolower(host_output[h_mask])
      )
    } else if (case_handling == "upper") {
      host_output[h_mask] <- .host_upper_vec(host_output[h_mask])
    }
  }

  # The PATH is the one component where `case_handling` is a USER-REQUESTED
  # transformation of free text that may legitimately be non-ASCII, so full
  # Unicode case mapping is kept here (unlike host LOWERING above and the scheme
  # branch below, which are protocol SYNTAX and use ASCII-only mapping;
  # RURL-ugfpuotu).
  # The locale is pinned explicitly so the result does not vary with the R
  # session's locale; see .ASCII_SAFE_ICU_LOCALE in R/utils.R for why "root" and
  # "und" do NOT work here.
  p_mask <- !is.na(path_output)
  if (any(p_mask)) {
    if (case_handling == "lower") {
      path_output[p_mask] <- .unicode_case_map_vec(
        path_output[p_mask], upper = FALSE
      )
    } else if (case_handling == "upper") {
      path_output[p_mask] <- .unicode_case_map_vec(
        path_output[p_mask], upper = TRUE
      )
    }
  }

  # The SCHEME stays ASCII-only in BOTH directions: a scheme is ASCII by grammar
  # (RFC 3986 `ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )`), so there is no
  # non-ASCII scheme for ASCII-only mapping to mangle, and both directions are
  # syntax.
  s_mask <- !is.na(scheme_output)
  if (any(s_mask)) {
    if (case_handling == "lower" || case_handling == "lower_host") {
      scheme_output[s_mask] <-
        .ascii_tolower(scheme_output[s_mask])
    } else if (case_handling == "upper") {
      scheme_output[s_mask] <-
        .ascii_toupper(scheme_output[s_mask])
    }
  }

  list(host = host_output, path = path_output, scheme = scheme_output)
}

# Whether the case rule writes a host in lower case, its normal form.
.lowers_host <- function(case_handling) {
  case_handling %in% c("lower", "lower_host")
}

# A host as a caller sees it: `host_encoding`, then the case rule. A row whose
# host the options may not touch (`eligible` is FALSE, ADR 0012 D2) keeps `host`
# as given. Under `rfc3986` such a host is still written in lower case: section
# 6.2.2.1 calls the host case-insensitive under every scheme (#160).
.render_host_vec <- function(host, is_ip_host, eligible, case_handling, opts) {
  shown <- .apply_host_encoding_vec(
    host, opts$host_encoding, is_ip_host, opts$url_standard
  )
  shown <- .apply_case_policy_vec(
    shown, NA_character_, NA_character_, case_handling
  )$host
  rest <- host[!eligible]
  if (!.is_whatwg(opts$url_standard) && .lowers_host(case_handling)) {
    rest <- .apply_case_policy_vec(
      rest, NA_character_, NA_character_, case_handling
    )$host
  }
  shown[!eligible] <- rest
  shown
}

# Look up the WHATWG default port for a (possibly mixed-case) scheme vector
# (PRD v2 D1, RURL-qdlvldts). Case-folds before the table lookup since `scheme`
# may carry the caller's original casing (case_handling need not be
# "lower_host"), as the ftp-status fold in .derive_verdict_layers_vec() does.
# Returns NA for a scheme with no WHATWG default (ftps, NA,
# or anything outside .SCHEME_DEFAULT_PORTS).
.scheme_default_port_vec <- function(scheme) {
  unname(.SCHEME_DEFAULT_PORTS[.ascii_tolower(scheme)])
}

# Phase 13 port output: WHATWG parsing nulls a port that equals the special
# scheme's default, so the public parse-result `port` column must use that
# effective value for parity. `port_handling` never reaches this column: it
# shapes `clean_url` only (ADR 0017, ADR 0020 D5; RURL-eglhowqo), so "keep"
# spells the input's port there while the column stays null.
.apply_port_output_policy_vec <- function(scheme, port, url_standard) {
  if (is.null(port) || !.is_whatwg(url_standard)) {
    return(port)
  }

  out <- port
  has_port <- !is.na(out)
  if (!any(has_port)) {
    return(out)
  }

  default_port <- .scheme_default_port_vec(scheme)
  scheme_lc <- .ascii_tolower(scheme)
  elide <- has_port &
    !is.na(default_port) &
    out == default_port &
    scheme_lc %in% .WHATWG_SPECIAL_SCHEMES
  out[elide] <- NA_integer_
  out
}

# The `/.` guard of #concept-url-serializer (ADR 0012 A.1), one element per row:
# "/." where the URL has a null host and a list path that would begin with "//"
# and so be misread as an authority, else "". An opaque path never takes it.
# Both WHATWG serializers write it between the scheme and the path, each on its
# own final path. An RFC 3986 row has no such escape and keeps its source path
# instead.
#
# SEGMENT DERIVATION: rurl holds a list path as its serialized STRING (each
# WHATWG path segment rendered as "/" + segment, so a rooted list path
# always begins with "/"). On that rendering the standard's two path conditions
# (size > 1, first segment empty) collapse into ONE string test: the first
# segment is empty exactly when the string begins with "//", and any such
# string holds at least two segments. "/bar" -> ["bar"]; "//bar" -> ["","bar"];
# "//" -> ["",""]; "/" -> [""].
#
# Do NOT re-derive this by splitting on "/": `strsplit` drops a single
# TRAILING "", so a path of exactly "//" (WHATWG list ["",""], size 2)
# measures as size 1 and the guard misses -- emitting `non-spec://`, which
# re-reads as an empty AUTHORITY rather than a path. That was a real defect
# against WPT rows `non-spec:/.//`, `non-spec:/..//` and `non-spec:/a/..//`.
.whatwg_path_guard_vec <- function(path, is_list, host_kind) {
  # Every parsed record carries a host kind; an NA here would silently skip
  # the guard and emit a `//` path as an authority, so fail loudly instead.
  stopifnot(!anyNA(host_kind))
  guard <- rep("", length(path))
  guard[is_list & host_kind == "absent" & startsWith(path, "//")] <- "/."
  guard
}

# Does the WHATWG serializer emit the `//` authority introducer for this row?
#
# The standard names ONE condition -- "if url's host is non-null, append //"
# (#concept-url-serializer step 2) -- so this is `host_kind != "absent"` and
# nothing else. The `authority_delimiter_present` syntactic fact is NOT
# consulted: it is a property of the SOURCE string, and WHATWG serializes the
# parsed URL, not the source.
#
# THIS REPLACES P1.2 D-C, which keyed the introducer off
# `authority_delimiter_present` because `host_kind` "cannot tell a
# delimiter-present empty authority from a delimiter-absent input". That
# premise was itself the defect (RURL-uhwivndf): the only rows where the two
# collapsed were `file:` rows whose host the parser recorded as NULL where
# WHATWG gives every special scheme a non-null -- here empty -- host. With the
# `file:` host model repaired in `.parse_whatwg_file_urls_vec()`, host_kind
# distinguishes them, and the two conditions agree on every WPT success row
# EXCEPT the ten this fixes. `authority_delimiter_present` stays in the record
# and stays load-bearing for the RFC serializers, where the source spelling IS
# the fact being rendered.
.whatwg_authority_emitted <- function(host_kind) {
  !is.na(host_kind) & host_kind != "absent"
}

# Shared WHATWG query suffix (ADR 0012 D2): present -> "?" + special-ness-keyed
# percent-encode; empty -> bare "?"; absent -> nothing. Fragment excluded.
.whatwg_query_suffix_vec <- function(query, query_kind, scheme) {
  n <- length(query_kind)
  suffix <- rep("", n)
  suffix[!is.na(query_kind) & query_kind == "empty"] <- "?"
  present <- which(query_kind == "present")
  if (length(present) > 0L) {
    encoded <- .whatwg_query_percent_encode(query[present], scheme[present])
    encoded[is.na(encoded)] <- ""
    suffix[present] <- paste0("?", encoded)
  }
  suffix
}

# Normalize unreserved escapes without creating a traversal segment in a
# reference that has yet to be merged with a base (RFC 3986 section 5.2).
.rfc_reference_path_normalize <- function(path) {
  idx <- which(.bytes_detect(path, "%", fixed = TRUE))
  if (length(idx)) {
    parts <- .bytes_split_fixed(path[idx], "/", keep_trailing_empty = TRUE)
    path[idx] <- vapply(parts, function(segments) {
      normalized <- .rfc_pct_normalize(segments)
      dots <- normalized %in% c(".", "..")
      normalized[dots] <- .pct_hex_upper(segments[dots])
      paste(normalized, collapse = "/")
    }, character(1), USE.NAMES = FALSE)
  }
  path
}

# RFC 3986 section 6.2.2.1 + 6.2.2.2 percent-encoding normalization, vectorized
# over the scalar .rfc_unreserved_normalize() (R/path-query.R), which already
# does both halves: it decodes triplets encoding an unreserved octet and
# upper-cases the hex digits of every triplet it leaves encoded.
.rfc_pct_normalize <- function(x) {
  out <- x
  keep <- !is.na(x)
  if (!any(keep)) {
    return(x)
  }
  out[keep] <- vapply(
    x[keep], .rfc_unreserved_normalize, character(1), USE.NAMES = FALSE
  )
  out
}

# RFC 3986 section 2.1 rendering of a raw octet >= 0x80 as its uppercase
# triplet, vectorized over the scalar `.web_escape_high_bytes()`
# (R/parse-web.R). Every other byte -- an existing triplet included -- is left
# as written; the hex-case fold is `.rfc_pct_normalize()`'s job, applied after.
.rfc_pct_encode_high <- function(x) {
  out <- x
  keep <- !is.na(x)
  if (!any(keep)) {
    return(x)
  }
  out[keep] <- vapply(
    x[keep], .web_escape_high_bytes, character(1), USE.NAMES = FALSE
  )
  out
}

# Phase 13 (vector): build the 14 result columns. Coerces the scheme-relative
# "keep" scheme to NA and an empty host to NA.
# The engine applies error-row defaults for NULL-equivalent rows afterward.
.assemble_parse_result_vec <- function(original_url, scheme_output, host_output,
                                       port, path_output, raw_query, fragment,
                                       user, password, domain, tld,
                                       domain_ascii, domain_unicode,
                                       tld_ascii, tld_unicode, is_ip_host,
                                       clean_url, parse_status,
                                       is_scheme_relative,
                                       scheme_relative_handling) {
  scheme_return <- scheme_output
  if (scheme_relative_handling == "keep") {
    scheme_return[is_scheme_relative] <- NA_character_
  }

  host_return <- host_output
  host_return[is.na(host_output) | host_output == ""] <- NA_character_

  list(
    original_url = original_url,
    scheme = scheme_return,
    host = host_return,
    port = port,
    path = path_output,
    query = raw_query,
    # fragment/user/password are never percent-DECODED: with `decode = FALSE`
    # the web parser never decodes them, keeping them
    # consistent with the raw path/query. Under `url_standard = "whatwg"` the
    # caller has already re-encoded these three with their WHATWG percent-encode
    # sets (fragment / userinfo) before they reach this assembler; under
    # `rfc3986` they are the raw source spelling.
    fragment = fragment,
    user = user,
    password = password,
    domain = domain,
    tld = tld,
    domain_ascii = domain_ascii,
    domain_unicode = domain_unicode,
    tld_ascii = tld_ascii,
    tld_unicode = tld_unicode,
    is_ip_host = is_ip_host,
    clean_url = clean_url,
    parse_status = parse_status
  )
}
