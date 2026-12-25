# In-tree parser for the WEB/special-scheme route (RURL-robgajml, step 3).
#
# This file replaces the last remaining libcurl seam. Every other route already
# owns its parser in-tree: `.parse_opaque_urls_vec()` (posture opaque/RFC),
# `.parse_rfc_file_urls_vec()` (RFC 8089 overlay) and
# `.parse_whatwg_file_urls_vec()` (WHATWG `file:` state machine). What was left
# was the http/https/ftp/ftps (+ ws/wss under `whatwg`) slice, which Phase 2
# handed to `curl::curl_parse_url(decode = FALSE, params = FALSE)`.
#
# CONTRACT. `.parse_web_url_one()` is a drop-in for that call: it takes ONE
# fully PREPARED URL string and returns either `NULL` (the row is a parse
# error) or a list of components: `url`, `scheme`, `host`,
# `port`, `path`, `query`, `fragment`, `user`, `password`. Absent components are
# `NULL`, exactly as libcurl reported them, so every
# `.if_null(x, NA_character_)` and `.blank_to_na()` downstream keeps working
# unchanged.
#
# The original engine swap compared the eight consumed fields with libcurl.
# The selected standard now governs their spelling. `url` has always differed:
#
#   input                     libcurl $url             this $url
#   HTTP://example.com/p      http://example.com/p     HTTP://example.com/p
#   http://example.com        http://example.com/      http://example.com
#   http://example.com/a%2fb  http://example.com/a%2Fb http://example.com/a%2fb
#
# libcurl RE-SERIALIZES (ASCII-lowercases the scheme, supplies "/" for an empty
# path, uppercases every %XX); this returns the PREPARED INPUT VERBATIM. Over a
# 53,407-input corpus 10,614 rows (~20%) differ on `url`, against 3 on the eight
# consumed fields. Nothing in rurl reads `url` -- Stage A
# takes scheme/host/port/path/query/fragment/user/
# password and nothing else -- so the divergence is inert. It stops being inert
# the moment someone treats `url` as a re-serialization; the FSSS
# (`serialize_url()`) is what renders a URL, not this field.
#
# The original engine swap reproduced libcurl's acceptance rules to isolate
# changes to `parse_status`. Step 4 moved the profile corrections into the
# parser, with conformance measured against the FSSS/WPT harness.
# The rewrites that once sat in front of the parser are gone: where the
# authority splits, which bytes and triplets a host may hold, and what an
# unwritable byte outside the authority means are parser rules, one complete row
# per standard (`.WEB_READING_RULES` below; ADR 0013).
#
# The original measurements against libcurl covered per-octet acceptance,
# IPv4/IPv6, authority, port and dot segments. The rules below include the
# subsequent standard-specific changes (tests/testthat/test-parse-web.R).
#
#   scheme    ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) ":" -- any scheme is
#             accepted here (the allowed set is gated upstream), and the
#             reported spelling is ASCII-lowercased.
#   slashes   exactly two "/" follow the scheme: `.route_input()` writes them
#             where WHATWG reads another run, and an RFC 3986 URL without an
#             authority goes to the general parser.
#   authority up to the first "/" of what remains (after "#" and "?" are cut).
#             An empty authority is a parse error.
#   userinfo  split from the host at the "@"; `last_at_userinfo` says what a
#             second one means. Split into user/password at the FIRST ":"; bytes
#             restricted
#             to 0x21-0x7E except "@" or well-formed non-ASCII UTF-8. Both
#             standards preserve existing percent escapes on each side.
#   host      `host_charset` governs literal bytes, `host_pct_octets` the
#             admissible escapes, and `host_pct` their rendering. The
#             `host_ipv4` rule selects the IPv4 reading. A bracketed
#             host is an IPv6 literal, validated and re-serialized, or, where
#             `ip_future` accepts one, an IPvFuture literal stored as written.
#   port      ":" then ASCII digits only, up to what `port_range` allows,
#             leading zeros stripped; an EMPTY port (":" then
#             end/"/"/"?"/"#") is no port.
#   path      `empty_path` when absent; `pqf_bytes` for C0/space/DEL; bytes >=
#             0x80 are percent-encoded; the two characters after every "%" are
#             ASCII-uppercased; then dot segments are removed, INCLUDING
#             percent-encoded ones ("/a/%2E%2E/b" -> "/b").
#   query/    absent or empty -> NULL; otherwise the same C0/space/DEL
#   fragment  treatment as the path. Both standards keep existing triplet
#             case. Only `pqf_source = "whatwg"` encodes bytes >= 0x80.

# Bytes libcurl refuses outright in path/query/fragment: C0 controls, SP, DEL.
# (NUL cannot reach here -- R strings cannot hold it.) Under
# `pqf_bytes = "encode"` these are the bytes that get escaped instead.
.WEB_FORBIDDEN_BYTES <- c(seq.int(1L, 32L), 127L)

# Decoded-host allowed ASCII set, as MEASURED: alphanumerics plus "-", ".",
# "_", "~" and "|". Note "|" -- libcurl keeps it although WHATWG forbids it in a
# host; that asymmetry is a fact of the engine being reproduced, not an
# oversight.
.WEB_HOST_ALLOWED_BYTES <- c(
  0x2DL, 0x2EL, seq.int(0x30L, 0x39L), seq.int(0x41L, 0x5AL), 0x5FL,
  seq.int(0x61L, 0x7AL), 0x7CL, 0x7EL
)

# The 15 ASCII code points WHATWG keeps in a host that the set above rejects:
# ! " $ & ' ( ) * + , ; = ` { }. None is a forbidden host code point and none is
# a forbidden domain code point, so WHATWG's host parser keeps every one of them
# whether the scheme is special or not (ADR 0009, ada-confirmed; ADR 0013).
# "%" is DELIBERATELY absent -- it IS a forbidden domain code point.
.WEB_HOST_GAP_BYTES <- c(
  0x21L, 0x22L, 0x24L, 0x26L, 0x27L, 0x28L, 0x29L, 0x2AL, 0x2BL, 0x2CL,
  0x3BL, 0x3DL, 0x60L, 0x7BL, 0x7DL
)

# RFC 3986 section 3.2.2:
# `reg-name = *( unreserved / pct-encoded / sub-delims )`.
# These are the 11 `sub-delims` (section 2.2) the set above rejects:
# ! $ & ' ( ) * + , ; = -- the gap set minus " ` { }, which RFC 3986 admits in a
# reg-name only in their pct-encoded spelling. That asymmetry is the whole
# reason acceptance is a rule of its own and not read off the triplet rules:
# under `rfc3986` a literal "`" rejects while `%60` parses.
.WEB_HOST_SUBDELIM_BYTES <- c(
  0x21L, 0x24L, 0x26L, 0x27L, 0x28L, 0x29L, 0x2AL, 0x2BL, 0x2CL, 0x3BL, 0x3DL
)

# RFC 3986 section 2.3 `unreserved`: ALPHA / DIGIT / "-" / "." / "_" / "~".
# Section 6.2.2.2 permits decoding these and ONLY these.
.WEB_HOST_UNRESERVED_BYTES <- c(
  0x2DL, 0x2EL, seq.int(0x30L, 0x39L), seq.int(0x41L, 0x5AL), 0x5FL,
  seq.int(0x61L, 0x7AL), 0x7EL
)

# Userinfo allowed ASCII set: printable ASCII except "@" (0x40).
.WEB_USERINFO_ALLOWED_BYTES <- setdiff(seq.int(0x21L, 0x7EL), 0x40L)

# A scheme starts with ALPHA; "+", "-", "." and digits may follow.
.WEB_ALPHA_BYTES <- c(seq.int(0x41L, 0x5AL), seq.int(0x61L, 0x7AL))
.WEB_SCHEME_BYTES <- c(
  .WEB_ALPHA_BYTES, seq.int(0x30L, 0x39L), 0x2BL, 0x2DL, 0x2EL
)

# A path holding a dot segment, plain or percent-encoded ("." or "%2e", either
# case, once or twice, between slashes or at an end), in byte mode. Gates the
# dot-segment removal in `.web_read_path()`.
.WEB_DOT_SEGMENT_RE <- "(?:\\A|/)(?:\\.|%2[Ee]){1,2}(?:/|\\z)"

# Host and userinfo accept raw bytes >= 0x80 only as well-formed UTF-8:
# `http://aéb/` parses and a lone 0x80 fails. This boundary comes from
# the R binding, whose
# percent-hex `gsub(perl = TRUE)` pass over the decoded host THROWS on invalid
# UTF-8 in a UTF-8 session while returning raw bytes under `LC_ALL=C`. The old
# seam pinned the UTF-8-session outcome for every locale with an explicit
# `validUTF8()` reject; enforcing it here keeps that pin and makes it
# locale-invariant BY CONSTRUCTION rather than by compensation.
.web_high_bytes_ok <- function(s, allowed) {
  b <- .web_bytes(s)
  high <- b >= 0x80L
  if (!all(b[!high] %in% allowed)) {
    return(FALSE)
  }
  !any(high) || validUTF8(s)
}

# Byte view of one string. `charToRaw()` is deliberate: the prepared URL may be
# DECLARED UTF-8 while holding invalid octets, and `grepl`/`gregexpr` warn on
# exactly that input unless `useBytes = TRUE` (a trap this codebase has hit
# twice). Working in raw sidesteps the question entirely.
.web_bytes <- function(s) as.integer(charToRaw(s))

.web_chr <- function(b) {
  if (length(b) == 0L) {
    return("")
  }
  rawToChar(as.raw(b))
}

# ASCII-uppercase the two characters following each "%". Three measured details
# make this fussier than it looks, and all three are load-bearing:
#
#   1. libcurl uppercases the PAIR, not just valid hex -- "%zz" comes back
#      "%ZZ".
#   2. A "%" with fewer than two bytes after it is left alone -- "a%b" stays
#      "a%b".
#   3. It is a SEQUENTIAL SCAN that consumes three bytes per "%", not an
#      independent rewrite around every "%". In "%%2e" the first "%" claims the
#      pair "%2"; the scan then resumes at "e", which is never a pair member, so
#      the result is "%%2e" -- NOT the "%%2E" an every-"%" rewrite produces.
#
# The caller guarantees `b` is pure ASCII by the time this runs, so no encoding
# mark can diverge by locale here.
.web_uppercase_pct <- function(b) {
  n <- length(b)
  # Each "%" with two bytes after it, in order. A "%" inside the pair an
  # earlier claiming "%" consumed claims nothing, so when no "%" sits within
  # two bytes of the one before it every "%" claims its pair; otherwise the
  # "%" positions, not the bytes, are walked in order (RURL-iyjdljln).
  pct <- which(b == 0x25L)
  pct <- pct[pct + 2L <= n]
  if (length(pct) == 0L) {
    return(b)
  }
  claims <- rep(TRUE, length(pct))
  if (any(diff(pct) < 3L)) {
    free <- 1L
    for (k in seq_along(pct)) {
      claims[k] <- pct[k] >= free
      if (claims[k]) {
        free <- pct[k] + 3L
      }
    }
  }
  pair <- c(pct[claims] + 1L, pct[claims] + 2L)
  lower <- pair[b[pair] >= 0x61L & b[pair] <= 0x7AL]
  b[lower] <- b[lower] - 32L
  b
}

# Percent-encode every "@" in a userinfo byte run. Deliberately NOT expressed as
# a string substitution: `ub` is a raw byte slice that may hold invalid UTF-8,
# which is exactly the input `gsub`/`stringi` mishandle here (the pre-parse
# repair this replaces had to be rewritten onto byte-indexed helpers for
# RURL-kmpnbvdl for the same reason).
.web_encode_at <- function(b) {
  if (!any(b == 0x40L)) {
    return(b)
  }
  .web_escape_selected(b, b == 0x40L, .web_hex_upper)
}

# Percent-escape the selected byte positions, LOWERCASE. The case is
# deliberate and the uppercase pass that runs afterwards is why: that pass is a
# sequential scan, so a "%" already present in the source can swallow the "%"
# introducing a freshly encoded octet and leave that octet's hex lowercase.
# `/foo%2<C3><82>z` really does come back `/foo%2%c3%82z`. Emitting uppercase
# here would hide that interaction rather than reproduce it.
.web_escape_bytes <- function(b, sel) {
  .web_escape_selected(b, sel, .web_hex_lower)
}

# Codes of the hex digits, lowercase and uppercase.
.web_hex_lower <- utf8ToInt("0123456789abcdef")
.web_hex_upper <- utf8ToInt("0123456789ABCDEF")

# Replace each selected byte code of `b` by "%" and its two hex digits from
# `digits`, in one pass over a byte table rather than one call per byte
# (RURL-iyjdljln): each byte's end in the output is a running sum of its
# width, 3 for a selected byte and 1 for any other.
.web_escape_selected <- function(b, sel, digits) {
  if (!any(sel)) {
    return(b)
  }
  ends <- cumsum(1L + 2L * sel)
  out <- integer(ends[length(ends)])
  out[ends[!sel]] <- b[!sel]
  e <- ends[sel]
  v <- b[sel]
  out[e - 2L] <- 0x25L
  out[e - 1L] <- digits[v %/% 16L + 1L]
  out[e] <- digits[v %% 16L + 1L]
  out
}

# Apply the forbidden-byte policy to query and fragment without the path's
# hex-case fold. The path as written (`raw_path`) takes the escaping step too,
# once the parser has accepted the path.
#
# A C0 control, SP or DEL returns NULL under `"reject"` and becomes an
# escape under `"encode"`. Leave high bytes for `path_encoding` on the raw
# path and `pqf_source` on the query and fragment.
#
# Everything ELSE in the slice is left exactly as written -- including an
# existing "%XX", whose hex case is NOT normalized here. That is what keeps the
# raw path source-preserving, and it is also what the deleted fallback did: its
# `.whatwg_component_percent_encode()` re-emitted an existing triplet verbatim.
# Hence uppercase hex directly, rather than the lowercase-then-uppercase-pass
# the component normalizer uses to reproduce libcurl's swallowed-"%" quirk.
.web_escape_pqf_bytes <- function(s, pqf_bytes) {
  if (is.na(s)) {
    return(s)
  }
  b <- .web_bytes(s)
  bad <- b %in% .WEB_FORBIDDEN_BYTES
  if (!any(bad)) {
    return(s)
  }
  if (identical(pqf_bytes, "reject")) {
    return(NULL)
  }
  .web_escaped_string(b, bad)
}

# `.web_escape_pqf_bytes()` under `"encode"` for a vector: only the rows that
# hold such a byte are taken apart.
.escape_unwritable_bytes <- function(x) {
  at <- which(.bytes_detect(x, "[\\x01-\\x20\\x7F]"))
  x[at] <- vapply(x[at], .web_escape_pqf_bytes, character(1),
                  pqf_bytes = "encode", USE.NAMES = FALSE)
  x
}

# The byte codes `b` with the selected bytes written as uppercase triplets, as
# a string with no encoding mark, as the paste() of per-byte strings it
# replaces returned it.
.web_escaped_string <- function(b, sel) {
  .web_chr(.web_escape_selected(b, sel, .web_hex_upper))
}

# The >= 0x80 half of `.web_normalize_component()` on its own: every byte
# >= 0x80 becomes an UPPERCASE "%XX" and every other byte -- an existing "%xx"
# included -- is left exactly as written. Uppercase directly, like
# `.web_escape_pqf_bytes()`, because there is no uppercase pass after it to
# reproduce the swallowed-"%" quirk with.
#
# Two consumers. `serialize_url(standard = "rfc3986", form = "normalized")`
# (`.serialize_rfc_full_vec()`, R/serialize.R) percent-encodes a raw
# non-ASCII byte in the query and fragment there. It was the `pqf_source =
# "preserve"` record's own step from RUL-007 until RUL-015 moved it out of the
# parse: RFC 3986 sec 2.1 makes the triplet a REPRESENTATION of the octet, so
# writing it is a rendering choice like the hex-case fold, not a parse fact.
# Under WHATWG it IS a parse fact -- the query and fragment states encode every
# non-ASCII code point as they read it and copy an existing triplet unchanged
# -- so the `pqf_source = "whatwg"` record applies it in the parse
# (RURL-djvqopjk).
.web_escape_high_bytes <- function(s) {
  if (is.na(s)) {
    return(s)
  }
  b <- .web_bytes(s)
  high <- b >= 0x80L
  if (!any(high)) {
    return(s)
  }
  .web_escaped_string(b, high)
}

# One bytewise regex pass tokenizes a string into well-formed UTF-8 sequences
# (RFC 3629 section 4: no overlong form, no surrogate, nothing above U+10FFFF)
# and single leftover octets; each leftover >= 0x80 is ill-formed. Linear
# time, where octet-by-octet growth was quadratic.
#
# The undecodable-path-octet escape that also used it (RURL-yarkccco,
# RUL-029) was observable only under the frozen `url_standard = NULL`
# profile, and went with it (ADR 0020): `rfc3986` rejects such a row at its
# grammar gate and `whatwg` reads the octet as U+FFFD.
.web_utf8_token_regex <- paste0(
  "(?s)[\\x00-\\x7F]|[\\xC2-\\xDF][\\x80-\\xBF]",
  "|\\xE0[\\xA0-\\xBF][\\x80-\\xBF]|[\\xE1-\\xEC\\xEE\\xEF][\\x80-\\xBF]{2}",
  "|\\xED[\\x80-\\x9F][\\x80-\\xBF]",
  "|\\xF0[\\x90-\\xBF][\\x80-\\xBF]{2}|[\\xF1-\\xF3][\\x80-\\xBF]{3}",
  "|\\xF4[\\x80-\\x8F][\\x80-\\xBF]{2}|."
)
.web_hex_digits <- charToRaw("0123456789ABCDEF")

# Path normalization: deal with the forbidden bytes,
# percent-encode every byte >= 0x80, then uppercase the "%XX" pairs. Returns
# NULL on rejection.
#
# `pqf_bytes` decides what "deal with" means (`.WEB_READING_RULES`). Under
# `"reject"` a C0 control, SP or DEL outside the authority is a parse error,
# which is what libcurl did. Under `"encode"` it is percent-encoded instead.
.web_normalize_component <- function(s, pqf_bytes) {
  b <- .web_bytes(s)
  bad <- b %in% .WEB_FORBIDDEN_BYTES
  if (any(bad)) {
    if (identical(pqf_bytes, "reject")) {
      return(NULL)
    }
    b <- .web_escape_bytes(b, bad)
  }
  high <- b >= 0x80L
  if (any(high)) {
    # LOWERCASE "%xx" here, deliberately. The uppercase pass runs AFTER, and it
    # is a sequential scan -- so a "%" already in the source can swallow the "%"
    # that introduces a freshly encoded octet and leave that octet's hex
    # lowercase. `/foo%2<C3><82>z` really does come back `/foo%2%c3%82z` from
    # libcurl. Encoding uppercase here would hide that interaction.
    b <- .web_escape_bytes(b, high)
  }
  .web_chr(.web_uppercase_pct(b))
}

# Strict percent-decode for the host. Unlike `.pct_unescape()` (which tolerates
# a malformed "%"), libcurl treats a "%" not followed by two hex digits in the
# host as a PARSE ERROR. Returns NULL in that case.
.web_hexdig <- function(x) {
  (x >= 0x30L & x <= 0x39L) | (x >= 0x41L & x <= 0x46L) |
    (x >= 0x61L & x <= 0x66L)
}

# The value of one hex-digit byte; the caller has already checked `.web_hexdig`.
.web_hexval <- function(x) {
  x - 0x30L - 7L * (x >= 0x41L) - 32L * (x >= 0x61L)
}

# The "%" positions of a host's byte vector, or NULL when any "%" is not
# followed by two hex digits (libcurl's parse error). Vectorized on purpose:
# the byte-at-a-time scan this replaces grew its output with `c()` per byte,
# which made a long host holding one "%" quadratic (RURL-adlwbqxn).
#
# Testing EVERY "%" is the same rule as the sequential scan it replaces: a
# well-formed triplet consumes two hex digits, never a "%", so the scan reaches
# every "%" in the host, and the first malformed one it reaches fails it.
.web_host_pct_hits <- function(b) {
  hits <- which(b == 0x25L)
  n <- length(b)
  if (any(hits + 2L > n)) {
    return(NULL)
  }
  if (!all(.web_hexdig(b[hits + 1L]) & .web_hexdig(b[hits + 2L]))) {
    return(NULL)
  }
  hits
}

.web_host_percent_decode <- function(host) {
  b <- .web_bytes(host)
  if (!any(b == 0x25L)) {
    return(host)
  }
  hits <- .web_host_pct_hits(b)
  if (is.null(hits)) {
    return(NULL)
  }
  # Each triplet becomes its octet in the "%" slot; its two hex digits go.
  b[hits] <- .web_hexval(b[hits + 1L]) * 16L + .web_hexval(b[hits + 2L])
  out <- b[-c(hits + 1L, hits + 2L)]
  # A decoded NUL cannot be carried in an R string, and libcurl rejects it in a
  # host anyway (0x00 is outside the allowed set), so reject rather than
  # truncate.
  if (any(out == 0L)) {
    return(NULL)
  }
  .web_chr(out)
}

# --- The reading rules (#52) -------------------------------------------------

# How each standard reads a web URL: one complete row per standard, one column
# per question. `.read_web_rows()` (R/route.R) hands the parser the row of the
# selected standard. The parser has no rules of its own to fall back on, so
# without a complete row it stops.
#
# Only these two rows exist, so no URL can be read by a mix that neither
# standard asks for. The columns stay apart all the same: what a host may hold
# and how it is spelled back are two questions (ADR 0013).
#
# last_at_userinfo: where the authority splits.
#   TRUE   at the LAST "@", each earlier one written "%40" (WHATWG authority
#          state).
#   FALSE  a second raw "@" fails the parse: RFC 3986 admits none in `userinfo`
#          or `reg-name` (P2.1 C-03).
#
# host_charset: which literal ASCII bytes a host may hold beyond
# `.WEB_HOST_ALLOWED_BYTES`.
#   "whatwg"   the 15 of `.WEB_HOST_GAP_BYTES`, literally and percent-encoded:
#              the host parser decodes first, so `%60` parses as "`" does.
#   "rfc3986"  the 11 `sub-delims` (`.WEB_HOST_SUBDELIM_BYTES`).
#
# host_pct_octets: what a well-formed triplet in a host may stand for.
#   "restricted"  only what may be there once decoded: "%2F", "%25", "%40" and
#                 the C0 range fail (WHATWG forbidden domain code points).
#   "any"         any octet. `reg-name` puts no condition on what `pct-encoded`
#                 denotes (RFC 3986 section 3.2.2), and the escape is there to
#                 carry a reserved octet as data (section 2.2). It stays
#                 encoded, so nothing downstream reads it as a delimiter
#                 (RURL-crrgaiel).
#
# host_pct: how a host that parsed is spelled back. Never what it may hold.
#   "decode"  every triplet decoded, which is what WHATWG stores.
#   "keep"    the source spelling, save that unreserved triplets are decoded
#             and the hex of the others is in upper case (RFC 3986 sections
#             6.2.2.2 and 6.2.2.1). `host_pct_octets = "any"` spells it so too.
#
# host_ipv4: which host tokens are an IPv4 ADDRESS; see
# `.web_ipv4_normalize()`.
#   "whatwg"  the standard's IPv4 parser, `raddr::addr_whatwg()`.
#   "narrow"  libcurl's reading: no empty hex digits, no trailing dot, only a
#             lower-case "0x". A strict subset, with the same values.
#
# ip_future: whether a bracketed host may be an IPvFuture literal.
#   "reject"  WHATWG reads a "[" host as an IPv6 address or fails.
#   "accept"  RFC 3986 section 3.2.2. Stored as written: the RFC names no
#             canonical spelling for a future version (RUL-007, RURL-zniwbsdh).
#
# port_range: the largest port.
#   "u16"        65535 (WHATWG port state).
#   "unbounded"  `port = *DIGIT` has no bound (RFC 3986 section 3.2.3); the
#                16-bit one is the transport's, and ADR 0012 keeps lower-layer
#                limits out of the generic syntax (RURL-tzmmjeck). The parser
#                still stops at `.Machine$integer.max`, the most the `port`
#                column can hold (RUL-036).
#
# empty_path: the path of a URL that writes none.
#   "slash"  "/", which the WHATWG path start state gives a special scheme.
#   "keep"   "", a well-formed `path-abempty` (RFC 3986 section 3.3). That
#            `http://x` equals `http://x/` is section 6.2.3's normalization,
#            which the serializer applies under `form = "normalized"`
#            (RURL-epoinamh).
#
# pqf_bytes: a C0 control, SP or DEL in the path, query or fragment. Acceptance
# only.
#   "encode"  percent-encoded in place: WHATWG's states for these parts refuse
#             no code point. The rest of its encode sets ("<", "`", ...) is
#             rendering and belongs to the serializer.
#   "reject"  the parse fails: `pchar`, `query` and `fragment` admit none.
#
# pqf_source: how an accepted query or fragment is stored. Both keep a triplet
# as written, its hex case included.
#   "whatwg"    a byte >= 0x80 becomes an upper-case triplet, as the query and
#               fragment states write it. Doing it here keeps the stored query
#               ASCII for every reader, `get_url_key()` among them, which would
#               otherwise key a raw byte and its triplet apart (RURL-djvqopjk).
#   "preserve"  the byte stays raw. RFC 3986 makes a triplet a representation of
#               its octet (section 2.1) and case folding a normalization
#               (section 6.2.2.1), so both belong to `form = "normalized"`
#               (RUL-007, RUL-015).
.WEB_READING_RULES <- list(
  whatwg = list(
    last_at_userinfo = TRUE,
    host_charset = "whatwg",
    host_pct_octets = "restricted",
    host_pct = "decode",
    host_ipv4 = "whatwg",
    ip_future = "reject",
    port_range = "u16",
    empty_path = "slash",
    pqf_bytes = "encode",
    pqf_source = "whatwg"
  ),
  rfc3986 = list(
    last_at_userinfo = FALSE,
    host_charset = "rfc3986",
    host_pct_octets = "any",
    host_pct = "keep",
    host_ipv4 = "narrow",
    ip_future = "accept",
    port_range = "unbounded",
    empty_path = "keep",
    pqf_bytes = "reject",
    pqf_source = "preserve"
  )
)
.WEB_RULE_NAMES <- names(.WEB_READING_RULES$whatwg)

# Stop unless `rules` is a complete row: every column, in the table's order,
# and one value in each. This runs once per URL, so it does not ask whether a
# value is one of the column's.
.check_web_rules <- function(rules) {
  if (!identical(names(rules), .WEB_RULE_NAMES) || any(lengths(rules) != 1L)) {
    stop(
      "`rules` must be a complete row of .WEB_READING_RULES.",
      call. = FALSE
    )
  }
}

# RFC 3986 host rendering: decode the triplets section 6.2.2.2 permits decoding
# (unreserved only) and leave every other one ENCODED, hex uppercased per
# section 6.2.2.1. Malformed "%" is still a parse error, exactly as in
# `.web_host_percent_decode()`, so the two agree on WHICH hosts parse and
# differ only on how the ones that do are spelled.
#
# This is the byte-level twin of `.rfc_unreserved_normalize()` (R/path-query.R),
# and it is a separate function rather than a call to it on purpose: that one
# runs `gregexpr(perl = TRUE)` over a string that here may be DECLARED UTF-8
# while holding invalid octets, which warns and returns NA on exactly the input
# this seam must judge (RURL-kmpnbvdl).
.web_host_pct_unreserved <- function(host) {
  b <- .web_bytes(host)
  if (!any(b == 0x25L)) {
    return(host)
  }
  hits <- .web_host_pct_hits(b)
  if (is.null(hits)) {
    return(NULL)
  }
  code <- .web_hexval(b[hits + 1L]) * 16L + .web_hexval(b[hits + 2L])
  dec <- code %in% .WEB_HOST_UNRESERVED_BYTES
  # An unreserved triplet becomes its octet and drops its pair; every other
  # one stays encoded with its pair uppercased (only a-f can be lowercase).
  b[hits[dec]] <- code[dec]
  pair <- c(hits[!dec] + 1L, hits[!dec] + 2L)
  lower <- b[pair] >= 0x61L
  b[pair[lower]] <- b[pair[lower]] - 32L
  out <- if (any(dec)) b[-c(hits[dec] + 1L, hits[dec] + 2L)] else b
  .web_chr(out)
}

# IPv4 normalization, in the two flavors rurl ships (`host_ipv4`). They
# disagree not about how an address is SPELLED but about whether a token is an
# address AT ALL. Three forms, and WHATWG reads every one of them as an address
# where the narrow flavor reads a registered name:
#
#   empty hex digits   `0x` is the number 0 to WHATWG (its IPv4-number parser
#                      strips the "0x" and returns 0 for what is left), and the
#                      name "0x" to the narrow flavor
#   trailing dot       WHATWG removes one empty final part before splitting, so
#                      `1.2.3.4.` is the address; narrow keeps it a name
#   uppercase `0X`     WHATWG's prefix test is case-insensitive and narrow's is
#                      not, so `0Xff` is a name and `0xff` the address
#                      0.0.0.255
#
# The narrow flavor is rurl's own: libcurl's URL-host reading, calibrated
# against real libcurl, for `url_standard = "rfc3986"`. The WHATWG
# flavor is NOT read here. It is `raddr::addr_whatwg()`, through
# `.whatwg_ipv4_read()` (ADR 0018, 2026-10-09 amendment: the open question
# closed "no", so the narrow reading stays in tree for good, and the standard's
# own reading has one owner). The narrow success set is a strict SUBSET of the
# WHATWG one and the two agree on every value in it, which is why the whatwg
# profile needs no fallback to the narrow one.
#
# A token that is not an address is returned UNCHANGED -- it is simply a
# registered name -- never rejected. Under `whatwg` a host that "ends in a
# number" and is NOT an address is fatal, but that is the standard's host model
# (`.apply_host_standard_model_vec()`), not the parser's business.
.web_ipv4_number <- function(part) {
  if (!nzchar(part)) {
    return(NA_real_)
  }
  if (grepl("^0x", part, useBytes = TRUE)) {
    digits <- substring(part, 3L, .Machine$integer.max)
    base <- 16
  } else if (grepl("^0[0-9]+$", part, useBytes = TRUE)) {
    digits <- substring(part, 2L, .Machine$integer.max)
    base <- 8
  } else {
    digits <- part
    base <- 10
  }
  if (!nzchar(digits)) {
    # Empty only ever means "the prefix was the whole part" -- a wholly empty
    # `part` returned above -- and a bare `0x` is a name to libcurl.
    return(NA_real_)
  }
  chars <- strsplit(digits, "", fixed = TRUE)[[1L]]
  vals <- match(.ascii_toupper(chars), c(0:9, "A", "B", "C", "D", "E", "F")) - 1
  if (anyNA(vals) || any(vals >= base)) {
    return(NA_real_)
  }
  Reduce(function(acc, d) acc * base + d, vals, 0)
}

.web_ipv4_normalize <- function(host, ipv4) {
  if (identical(ipv4, "whatwg")) {
    .web_ipv4_whatwg(host)
  } else {
    .web_ipv4_narrow(host)
  }
}

# The narrow flavor: one to four numbers, each but the last below 256, the
# last filling the octets that are left.
.web_ipv4_narrow <- function(host) {
  parts <- strsplit(host, ".", fixed = TRUE)[[1L]]
  # `strsplit` drops a trailing empty field, so a trailing dot is detected from
  # the string, not from `parts` -- under `narrow`, `1.2.3.4.` must stay a name.
  if (length(parts) == 0L || length(parts) > 4L ||
      endsWith(host, ".")) {
    return(host)
  }
  numbers <- vapply(parts, .web_ipv4_number, numeric(1), USE.NAMES = FALSE)
  k <- length(numbers)
  if (anyNA(numbers) || any(numbers[-k] > 255) ||
        numbers[k] > 256^(5L - k) - 1) {
    return(host)
  }
  value <- sum(numbers[-k] * 256^(4L - seq_len(k - 1L)), numbers[k])
  paste(floor(value / 256^(3L:0L)) %% 256, collapse = ".")
}

# The WHATWG flavor at the parser seam, with the narrow flavor's contract: the
# dotted quad when the host is an address, the host UNCHANGED otherwise. The
# ends-in-a-number gate runs first, so `.whatwg_ipv4_read()` only sees a host
# the standard's host parser would hand to its IPv4 parser; every token the
# gate passes and the reading rejects stays a name HERE and is fatal in the
# host model (`.apply_host_standard_model_vec()`). The ASCII test comes before
# the gate because the gate is an ICU regex, and ICU refuses a declared-UTF-8
# string holding invalid octets -- which the seam may be judging
# (RURL-kmpnbvdl). No address holds a non-ASCII byte, so nothing is lost.
.web_ipv4_whatwg <- function(host) {
  if (any(.web_bytes(host) >= 0x80L) || !.host_ends_in_number_vec(host)) {
    return(host)
  }
  read <- .whatwg_ipv4_read(host)
  if (is.na(read)) host else read
}

# The WHATWG IPv4 parser (https://url.spec.whatwg.org/#concept-ipv4-parser),
# delegated: the reading is `raddr::addr_whatwg()` (ADR 0018, D3 as replaced
# 2026-10-09). Vectorized; the dotted quad, or NA where the IPv4 parser
# returns failure. Call it only on hosts that passed the ends-in-a-number gate
# (`.host_ends_in_number_vec()`): `raddr` has no reg-name concept, so that gate
# is what keeps `0xg` and `.` names (D2). Two inputs are rejections here
# without asking `raddr`, and one answer is a rejection after it:
#
#   NA             no host, no address.
#   non-ASCII      the standard runs its IPv4 parser on the ASCII domain, no
#                  code point outside ASCII is an IPv4-number digit, and
#                  `raddr` stops on invalid UTF-8 rather than declining it.
#   an IPv6 answer `addr_whatwg()` reads IPv6 literals as well. In the host
#                  position one arrives bracketed and never reaches here, but
#                  an unbracketed `::1.2.3.4` ends in a number, so the family
#                  is checked rather than assumed.
.whatwg_ipv4_read <- function(host) {
  out <- rep(NA_character_, length(host))
  ascii <- vapply(host, function(h) {
    !is.na(h) && all(.web_bytes(h) < 0x80L)
  }, logical(1), USE.NAMES = FALSE)
  if (!any(ascii)) {
    return(out)
  }
  addr <- raddr::addr_whatwg(host[ascii])
  family <- as.character(raddr::addr_family(addr))
  v4 <- !is.na(family) & family == "v4"
  out[which(ascii)[v4]] <- as.character(addr)[v4]
  out
}

# IPv6 literal: validate, then reproduce libcurl's spelling. This is NOT
# `.serialize_whatwg_ipv6_host()` -- that one ALWAYS rewrites, folds a
# dotted-quad tail into two hextets and lowercases, per the WHATWG serializer.
# libcurl instead normalizes through inet_ntop and then keeps the result only
# if it came out SHORTER than the source text; otherwise the source stands
# verbatim, case and dotted quad intact. Returns NULL when the literal is
# invalid.
#
# An embedded dotted-quad tail. Byte mode (ADR 0019); `inner` is ASCII by the
# guard below, so bytes are characters. This was ICU's `\\A(.*:)quad\\z`. A
# quad holds no ":", so that capture always ended at the LAST ":", and ICU's
# `.` (which stops at LF, VT, FF and CR; the other terminators are non-ASCII
# and cannot occur here) required the prefix to hold none of those four. The
# serializer finds the last ":" by index and matches only the tail against
# this anchored quad, so no regex backtracks over a long literal. A constant
# run by `regexpr()` directly and held to `.bytes_check_pattern()` by a test.
.WEB_IPV6_OCTET <- "(?:25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9]?[0-9])"
.WEB_IPV6_QUAD_RE <- paste0(
  "\\A", .WEB_IPV6_OCTET, "\\.", .WEB_IPV6_OCTET,
  "\\.", .WEB_IPV6_OCTET, "\\.", .WEB_IPV6_OCTET, "\\z"
)
.web_ipv6_serialize <- function(inner) {
  # ASCII guard: an IPv6 literal is ASCII by construction. It also keeps the
  # byte-mode capture and cuts below on text where a byte is a character.
  b <- .web_bytes(inner)
  if (any(b >= 0x80L)) {
    return(NULL)
  }
  # A "%" anywhere inside the brackets REJECTS (RURL-ezhzpkhg). This seam used
  # to strip a "%zone" suffix and carry on, which silently ACCEPTED literals
  # every other part of rurl refuses: `ftp://[::1%]/x` parsed here with host
  # `[::1]` though libcurl rejected it outright. Rejecting agrees with both
  # host models rurl actually ships -- WHATWG forbids "%" in an IPv6 address,
  # and `.RFC3986_IPV6_RE` has no zone production either (RFC 9844 restored
  # RFC 3986's zone-less `IP-literal`) -- and it agrees with the downstream
  # host gate, which was already rejecting every one of these rows. That gate
  # is what made the widening invisible; a seam whose acceptance is wider than
  # every gate behind it is one refactor away from becoming user-visible.
  if (any(b == 0x25L)) {
    return(NULL)
  }
  cut <- .web_ipv6_cut_quad(inner)
  words <- .web_ipv6_words(cut$hextets, cut$quad)
  if (is.null(words)) {
    return(NULL)
  }
  norm <- .web_ipv6_ntop(words)
  # THE decisive clause, and the reason libcurl's IPv6 output looks
  # value-dependent when it is not: libcurl adopts the normalized spelling only
  # when it is STRICTLY SHORTER than what was written --
  #   `if(Curl_inet_ntop(...) && (strlen(norm) < hlen)) strcpy(hostname, norm);`
  # -- otherwise the source text stands, case and all. So `[::0001:0002]`
  # becomes `[::0.1.0.2]` (11 chars -> 9) while the SAME ADDRESS written
  # `[::1:2]` is left alone (5 chars; the dotted form would be longer), and
  # `[AB::CD]` keeps its uppercase because `ab::cd` is exactly as long.
  if (nchar(norm) < nchar(inner)) {
    return(paste0("[", norm, "]"))
  }
  paste0("[", inner, "]")
}

# `inner` cut into its hextets and its dotted-quad tail; `quad` is NA, and
# `hextets` the whole text, where it ends in none.
.web_ipv6_cut_quad <- function(inner) {
  none <- list(hextets = inner, quad = NA_character_)
  # The prefix runs through the last ":"; the quad is what follows it.
  plen <- .last_byte_index(inner, ":")
  if (plen == 0L) {
    return(none)
  }
  quad <- .bytes_cut(inner, plen + 1L, .Machine$integer.max)
  prefix <- .bytes_cut(inner, 1L, plen)
  if (!grepl(.WEB_IPV6_QUAD_RE, quad, perl = TRUE, useBytes = TRUE) ||
        grepl("[\\n\\x0b\\x0c\\r]", prefix, perl = TRUE, useBytes = TRUE)) {
    return(none)
  }
  # The prefix always ends in the ":" that separated the quad, and that colon
  # is dropped -- UNLESS it is the second colon of a "::", which belongs to
  # the compression marker and must survive. Without this, `[::127.0.0.1]` had
  # its "::" cut down to a lone ":" and was rejected as malformed.
  if (!endsWith(prefix, "::")) {
    prefix <- .bytes_cut(prefix, 1L, nchar(prefix, type = "bytes") - 1L)
  }
  list(hextets = prefix, quad = quad)
}

# The hextets on each side of the "::", which `compressed` says is there.
# Without one they are all on the left. NULL where a side is malformed.
.web_ipv6_sides <- function(hextets) {
  # `strsplit("::", "::")` yields one empty piece and `strsplit("a::", "::")`
  # only "a". Detect the "::" and the empty sides from the string itself.
  compressed <- grepl("::", hextets, fixed = TRUE, useBytes = TRUE)
  if (compressed) {
    dc <- .bytes_locate(hextets, "::", fixed = TRUE)[1L, 1L]
    left_s <- .bytes_cut(hextets, 1L, dc - 1L)
    right_s <- .bytes_cut(hextets, dc + 2L, .Machine$integer.max)
    if (grepl("::", right_s, fixed = TRUE, useBytes = TRUE)) {
      return(NULL) # more than one "::"
    }
  } else {
    left_s <- hextets
    right_s <- ""
  }
  split_side <- function(x) {
    if (!nzchar(x)) {
      return(character(0))
    }
    if (startsWith(x, ":") || endsWith(x, ":")) {
      return(NULL)
    }
    strsplit(x, ":", fixed = TRUE)[[1L]]
  }
  left <- split_side(left_s)
  right <- split_side(right_s)
  if (is.null(left) || is.null(right)) {
    return(NULL)
  }
  list(left = left, right = right, compressed = compressed)
}

# The eight 16-bit words of an address, or NULL where it is not one.
.web_ipv6_words <- function(hextets, quad) {
  side <- .web_ipv6_sides(hextets)
  if (is.null(side)) {
    return(NULL)
  }
  # A dotted-quad tail contributes the last two words.
  tail <- if (is.na(quad)) {
    integer(0)
  } else {
    o <- as.integer(strsplit(quad, ".", fixed = TRUE)[[1L]])
    c(o[1L] * 256L + o[2L], o[3L] * 256L + o[4L])
  }
  # A "::" stands for at least one word; without one, all eight are written.
  fill <- 8L - length(side$left) - length(side$right) - length(tail)
  fits <- if (side$compressed) fill >= 1L else fill == 0L
  if (!fits) {
    return(NULL)
  }
  pieces <- c(side$left, side$right)
  if (!all(grepl("\\A[0-9A-Fa-f]{1,4}\\z", pieces, perl = TRUE))) {
    return(NULL)
  }
  c(
    strtoi(side$left, base = 16L), rep(0L, fill),
    strtoi(side$right, base = 16L), tail
  )
}

# The leftmost-LONGEST run of zero words, at least two of them (a single zero
# is never compressed): c(start, length), or c(0, 0) without one.
.ipv6_zero_run <- function(words) {
  r <- rle(words == 0L)
  runs <- which(r$values & r$lengths > 1L)
  if (length(runs) == 0L) {
    return(c(0L, 0L))
  }
  best <- runs[which.max(r$lengths[runs])]
  c(sum(r$lengths[seq_len(best - 1L)]) + 1L, r$lengths[best])
}

# The eight words in lower-case hexadecimal, `run` (`.ipv6_zero_run()`)
# written as "::".
#
# sprintf(), not as.character(as.hexmode()): before R 4.2.0 the hexmode method
# zero-padded every element to the widest one, so a vector holding 0x7f00
# rendered 1 as "0001" and broke WHATWG's shortest-hex form.
.ipv6_text <- function(words, run) {
  toks <- sprintf("%x", words)
  if (run[1L] == 0L) {
    return(paste(toks, collapse = ":"))
  }
  after <- run[1L] + run[2L]
  paste0(
    paste(toks[seq_len(run[1L] - 1L)], collapse = ":"), "::",
    paste(toks[seq_len(9L - after) + after - 1L], collapse = ":")
  )
}

# libcurl's inet_ntop. LOWERCASE, and with a dotted-quad rule NARROWER than
# the BSD/glibc original it derives from: only
# `best.base == 0 &&
#  (best.len == 6 || (best.len == 5 && words[5] == 0xffff))`.
# The `best.len == 7` clause is absent, which is why `[::0:2]` comes back
# `[::2]` and not `[::0.0.0.2]`.
.web_ipv6_ntop <- function(words) {
  run <- .ipv6_zero_run(words)
  dotted <- run[1L] == 1L &&
    (run[2L] == 6L || (run[2L] == 5L && words[6L] == 0xffffL))
  if (!dotted) {
    return(.ipv6_text(words, run))
  }
  quad <- paste(
    c(
      words[7L] %/% 256L, words[7L] %% 256L,
      words[8L] %/% 256L, words[8L] %% 256L
    ),
    collapse = "."
  )
  paste0("::", if (run[2L] == 5L) "ffff:", quad)
}

# Host parse: bracketed IPv6 literal, or a percent-decoded registered name /
# IPv4 address. Returns NULL on rejection.
#
# `rules` is a row of `.WEB_READING_RULES`, which `.parse_web_url_one()` has
# checked; its host columns are read here.
.web_parse_host <- function(host, rules) {
  # Byte-based throughout: `nchar()`/`substring()`/`endsWith()` all throw
  # "invalid multibyte string" on a declared-UTF-8 host token holding invalid
  # octets -- and such a token must REJECT, not error.
  hb <- .web_bytes(host)
  if (length(hb) == 0L) {
    return(NULL)
  }
  if (hb[1L] == 0x5BL) {
    .web_parse_bracketed(hb, rules)
  } else if (any(hb == 0x5DL)) {
    NULL
  } else {
    .web_parse_name(host, hb, rules)
  }
}

# A host that starts with "[": an IP literal, from its bytes `hb`.
.web_parse_bracketed <- function(hb, rules) {
  if (hb[length(hb)] != 0x5DL) {
    return(NULL)
  }
  # An IPvFuture literal is stored as written (`ip_future`). No IPv6 address
  # starts with "v", so the two productions cannot both match.
  if (identical(rules$ip_future, "accept") &&
        .state_bytes_test(.web_chr(hb), .RFC3986_BRACKET_IPVFUTURE_RE)) {
    return(.web_chr(hb))
  }
  .web_ipv6_serialize(.web_chr(hb[-c(1L, length(hb))]))
}

# Any other host: a registered name or an IPv4 address. `hb` is its bytes.
.web_parse_name <- function(host, hb, rules) {
  # The RAW token is validated too, not just the decoded result, and the two
  # sets are NOT the same. A literal DEL is rejected, but "%7F" decodes to one
  # and is KEPT. Under `rfc3986` the gap runs the other way: " ` { }" are
  # admissible only ENCODED, because `reg-name` lists them under `pct-encoded`
  # and not under `sub-delims`. Under `host_pct_octets = "restricted"` a byte in
  # neither set fails whichever way it is written ("%2F" -> "/", "%25" -> "%",
  # "%40" -> "@" all reject); under `"any"` the triplet spelling is admissible
  # and only the LITERAL byte is judged here (RURL-crrgaiel).
  #
  # Widening this check is what retired ADR 0009's pre-parse shim, which used to
  # substitute filler for these bytes so the parse could proceed and then put
  # the true host back. Doing it here rather than in front of the parser is not
  # a tidy-up: the shim's eligibility was a REGEX, and a regex-shaped gate
  # silently narrows the set it claims to cover. That one required a literal
  # "//" (so a 1- or 3-slash authority never qualified) and matched the
  # post-authority remainder with an ICU ".", which excludes the Unicode line
  # terminators -- so `http://a!b.com/p<VT>q` rejected while `http://a!b.com/pq`
  # parsed. The parser has no such gate; it reads bytes.
  extra <- if (identical(rules$host_charset, "rfc3986")) {
    .WEB_HOST_SUBDELIM_BYTES
  } else {
    .WEB_HOST_GAP_BYTES
  }
  raw_allowed <- c(.WEB_HOST_ALLOWED_BYTES, 0x25L, extra)
  if (!.web_high_bytes_ok(host, raw_allowed)) {
    return(NULL)
  }
  # `host_pct_octets = "any"`: RFC 3986 judges the RAW token. A well-formed
  # triplet is an admissible `reg-name` character whatever it denotes, so the
  # decoded-octet gate below simply does not apply, and the decoded string is
  # never materialized -- it may hold a NUL, which no R string can carry.
  #
  # `.web_host_pct_unreserved()` is both halves of what is still owed here: it
  # returns NULL on a malformed "%" (the parse error that must survive) and
  # otherwise renders the S6.2.2.2 spelling, decoding only `unreserved`. Since
  # `unreserved` bytes are all in the literal set, that decode can never
  # introduce a byte the raw gate above just rejected, so nothing is skipped.
  # Returning here also matches the `any(hb == 0x25L)` test at the end: a
  # host holding a "%" never takes the IPv4 reading, under any profile.
  #
  # Deliberately NOT reached by widening `.web_host_percent_decode()`: that
  # function's NULL is also `.psl_annotation_host_vec()`'s "not DNS-eligible"
  # signal, so a percent-encoded reg-name still declines a domain/TLD rather
  # than guessing one.
  if (identical(rules$host_pct_octets, "any") && any(hb == 0x25L)) {
    return(.web_host_pct_unreserved(host))
  }
  # Under "restricted" the check runs on the fully decoded host, whatever
  # `host_pct` says: `%2F` is a "/" in a host however it is spelled back. The
  # pre-parse mask this replaces blanked every triplet, so it widened ACCEPTANCE
  # as a side effect of wanting a different SPELLING.
  decoded <- .web_host_percent_decode(host)
  if (is.null(decoded)) {
    return(NULL)
  }
  # Both literal sets admit the full 15 after decoding. RFC 3986's
  # unrestricted triplets have already returned above.
  post_allowed <- c(.WEB_HOST_ALLOWED_BYTES, 0x7FL, .WEB_HOST_GAP_BYTES)
  if (!.web_high_bytes_ok(decoded, post_allowed)) {
    return(NULL)
  }
  # RENDERING then differs. "keep" re-reads the RAW token and decodes only the
  # unreserved triplets; it cannot fail, because the decode above has already
  # proved every triplet well-formed.
  if (identical(rules$host_pct, "keep")) {
    decoded <- .web_host_pct_unreserved(host)
  }
  # IPv4 normalization reads the host AS WRITTEN, before percent-decoding: a
  # host spelled "%30%78%63%30%2e%30%32%35%30.01" decodes to the numeric form
  # "0xc0.0250.01" and yet libcurl leaves it a registered name. Percent-escapes
  # therefore SUPPRESS the numeric reading entirely -- under BOTH flavors, and
  # under `whatwg` for the same reason as before deletion 4: the pre-parse
  # rewrite's own gate (`.host_ends_in_number_vec()`, still the WHATWG host
  # model's trigger) never matched a token holding a "%" either.
  if (any(hb == 0x25L)) {
    decoded
  } else {
    .web_ipv4_normalize(decoded, rules$host_ipv4)
  }
}

# The seam. One prepared URL in; libcurl's field list out, or NULL.
#
# The whole structural scan runs on the BYTE vector and cuts BY POSITION. That
# is not a style choice: the prepared string can be declared UTF-8 while holding
# invalid octets, and `stringi` refuses such input outright (returning NA from
# `stri_match_first_regex`, which would read here as "not a URL" and reject
# every high-byte row libcurl happily parses). Cutting by position also
# sidesteps the ICU line-terminator trap -- `.` not matching VT/FF/NEL/LS/PS,
# and `$`
# matching BEFORE a trailing one -- that this codebase has lost two sessions to.
#
# `rules` is the selected standard's row of `.WEB_READING_RULES`, which explains
# each setting. There is no default: a call without a complete row stops.
#
# Reading rules live here, not in front of the parser. Most were once a rewrite
# of the input string, and each rewrite was gated by a regex whose blind spots
# then decided acceptance, or was retried on failure, so that one part's bytes
# decided another part's spelling (RURL-ezhzpkhg, ADR 0013). Reading the bytes
# the parser has already cut keeps each answer independent of the rest of the
# string.
#
# Both standards keep existing userinfo triplets as written (RURL-jzwshyqb,
# RURL-bxrbpzet). The WHATWG authority state copies "%" unchanged. RFC 3986
# sec 6.2.2.1 leaves hex-case folding to the normalized serializer.
#
# `host` and `path` are normalized. Beside them, and beside `user`, `password`
# and `port`, the result says how the source spelled the part, so that no later
# step has to read the URL again (#44):
#
#   host_token  the host before it was decoded, folded or reformatted
#   port_token  the port's digits, "" behind a bare ":", NULL without one
#   userinfo    the text before the "@", undivided and with every "@" in it.
#               Under `whatwg` the octets the parser refuses are escapes by
#               now (`.encode_userinfo_charset_vec()`)
#   raw_path    the path with its dot segments and triplets as written. Bytes no
#               path may hold are escaped, as in the query. It is `path` where
#               none was written
#
# `observe_presence` is no reading rule. TRUE adds `query_kind` and
# `fragment_kind` to a SUCCESSFUL parse, read from this parser's own slices;
# `$query` and `$fragment` are NULL for an empty component and an absent one
# alike. Stage A passes TRUE and packs both into its cached `parse_state`
# (`.pack_parse_state()`, R/parse-state.R). FALSE returns the plain list.
.parse_web_url_one <- function(url, rules, observe_presence = FALSE) {
  .check_web_rules(rules)
  if (is.na(url)) {
    return(NULL)
  }
  b <- .web_bytes(url)
  colon <- .web_scheme_colon(b)
  if (colon == 0L) {
    return(NULL)
  }
  parts <- .web_cut_parts(b, colon + 3L)
  authority <- .web_read_authority(parts$authority, rules)
  if (is.null(authority)) {
    return(NULL)
  }
  path <- .web_read_path(parts$path, rules)
  if (is.null(path)) {
    return(NULL)
  }
  query <- .web_read_slice(parts$query, rules)
  if (!query$ok) {
    return(NULL)
  }
  fragment <- .web_read_slice(parts$fragment, rules)
  if (!fragment$ok) {
    return(NULL)
  }

  out <- list(
    url = url, scheme = .ascii_tolower(.web_chr(b[seq_len(colon - 1L)])),
    host = authority$host, port = authority$port, path = path$path,
    query = query$value, fragment = fragment$value,
    user = authority$user, password = authority$password,
    host_token = authority$host_token, port_token = authority$port_token,
    userinfo = authority$userinfo, raw_path = path$raw
  )
  if (observe_presence) {
    # The cut slices still tell empty ("") from absent (NULL); the values above
    # are NULL for both.
    out$query_kind <- .web_slice_kind(parts$query)
    out$fragment_kind <- .web_slice_kind(parts$fragment)
  }
  out
}

# The position of the ":" in `scheme "://"`, or 0L where `b` does not start so.
# scheme = ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )
#
# Two slashes, which the router gives every web row. A third one starts the
# path behind an empty authority, which fails later.
.web_scheme_colon <- function(b) {
  colon <- match(0x3AL, b, nomatch = 0L)
  found <- colon > 1L && b[1L] %in% .WEB_ALPHA_BYTES &&
    all(b[seq_len(colon - 1L)] %in% .WEB_SCHEME_BYTES) &&
    identical(b[colon + 1:2], c(0x2FL, 0x2FL))
  if (found) colon else 0L
}

# The bytes from `pos` on, behind the "//", cut into the authority's bytes, the
# path ("" where none is written) and the query and fragment, each NULL where
# it is absent. "#" then "?" trim the range from the right.
.web_cut_parts <- function(b, pos) {
  end <- length(b)
  cut_at <- function(byte) {
    if (pos > end) {
      return(0L)
    }
    hit <- which(b[pos:end] == byte)
    if (length(hit) == 0L) 0L else pos + hit[1L] - 1L
  }
  fragment <- NULL
  query <- NULL
  h <- cut_at(0x23L)
  if (h > 0L) {
    fragment <- .web_chr(b[seq_len(end - h) + h])
    end <- h - 1L
  }
  q <- cut_at(0x3FL)
  if (q > 0L) {
    query <- .web_chr(b[seq_len(end - q) + q])
    end <- q - 1L
  }
  path <- ""
  s <- cut_at(0x2FL)
  if (s > 0L) {
    path <- .web_chr(b[s:end])
    end <- s - 1L
  }
  list(
    authority = b[seq_len(end - pos + 1L) + (pos - 1L)],
    path = path, query = query, fragment = fragment
  )
}

# The authority's bytes read: `user`, `password` and `port`, the `host` as
# `.web_parse_host()` gives it, and the spellings `userinfo`, `host_token` and
# `port_token`. NULL where the parse must fail, as for an empty authority.
.web_read_authority <- function(ab, rules) {
  if (length(ab) == 0L) {
    return(NULL)
  }
  credentials <- .web_cut_userinfo(ab, rules)
  if (is.null(credentials)) {
    return(NULL)
  }
  token <- .web_cut_port(credentials$host_port)
  if (is.null(token)) {
    return(NULL)
  }
  port <- .web_read_port(token$port, rules)
  host <- if (port$ok) .web_parse_host(token$host, rules)
  if (is.null(host)) {
    return(NULL)
  }
  list(
    user = credentials$user, password = credentials$password, host = host,
    port = port$value, userinfo = credentials$userinfo,
    host_token = token$host, port_token = token$port
  )
}

# The authority's bytes cut at the "@": the bytes of the host and port, the
# userinfo as written, and its user and password. The last three are NULL
# without an "@". NULL where the authority is not one.
.web_cut_userinfo <- function(ab, rules) {
  ats <- which(ab == 0x40L)
  if (length(ats) == 0L) {
    return(list(host_port = ab))
  }
  if (length(ats) > 1L && !rules$last_at_userinfo) {
    return(NULL) # no recovery: a repeated raw "@" is not a valid authority
  }
  # The LAST "@" is the delimiter; everything before it is userinfo, and the
  # earlier "@" bytes become "%40" there -- the spelling WHATWG stores, and
  # the same bytes the deleted pre-parse repair used to write.
  at <- ats[length(ats)]
  ub <- ab[seq_len(at - 1L)]
  # Before the allowed-byte check, because "@" is not in the allowed set and
  # before the ":" split, because "%40" can neither create nor destroy a ":".
  userinfo <- .web_chr(ub)
  if (length(ats) > 1L) {
    ub <- .web_encode_at(ub)
  }
  if (length(ub) > 0L &&
        !.web_high_bytes_ok(.web_chr(ub), .WEB_USERINFO_ALLOWED_BYTES)) {
    return(NULL)
  }
  # Keep both slices as written after the earlier "@" escapes.
  colon <- match(0x3AL, ub, nomatch = 0L)
  list(
    host_port = ab[seq_len(length(ab) - at) + at],
    userinfo = userinfo,
    user = .web_chr(if (colon > 0L) ub[seq_len(colon - 1L)] else ub),
    password = if (colon > 0L) {
      .web_chr(ub[seq_len(length(ub) - colon) + colon])
    }
  )
}

# The bytes behind the userinfo cut into the host and the port's digits, both
# as written: `port` is "" behind a bare ":" and NULL without one. NULL where
# a bracketed host does not close or something else than a port follows it.
.web_cut_port <- function(hb) {
  if (length(hb) > 0L && hb[1L] == 0x5BL) {
    end <- match(0x5DL, hb, nomatch = 0L)
    if (end == 0L || (end < length(hb) && hb[end + 1L] != 0x3AL)) {
      return(NULL)
    }
  } else {
    end <- match(0x3AL, hb, nomatch = length(hb) + 1L) - 1L
  }
  list(
    host = .web_chr(hb[seq_len(end)]),
    port = if (end < length(hb)) {
      .web_chr(hb[seq_len(length(hb) - end - 1L) + end + 1L])
    }
  )
}

# The port of `token`, the digits as written: `ok` is FALSE where the parse
# must fail, and `value` NULL where the URL names no port.
.web_read_port <- function(token, rules) {
  if (is.null(token) || !nzchar(token)) {
    return(list(ok = TRUE, value = NULL))
  }
  pbytes <- .web_bytes(token)
  port_ceiling <- if (identical(rules$port_range, "u16")) {
    65535
  } else {
    .Machine$integer.max
  }
  if (!all(pbytes >= 0x30L & pbytes <= 0x39L) ||
        suppressWarnings(as.numeric(token)) > port_ceiling) {
    # The "unbounded" ceiling is `.Machine$integer.max`, NOT another transport
    # bound: the identity record types its port `integer(1)` (see the field
    # registry in R/utils.R), so a longer digit run has no lossless
    # representation in it. Accepting one anyway made the parse `ok` while the
    # port vanished from the round-trip -- measured:
    # `https://example.com:99999999999999999999/p` serialized back as
    # `https://example.com/p`, SILENTLY dropping a component the source wrote.
    # A lossy identity is a worse defect than the strictness this ticket
    # removes, and the conformance sweep cannot see it because it compares no
    # port column.
    #
    # So this is a REPRESENTATION limit, honestly labeled as one, and it is
    # not the u16 gate wearing a bigger number: every port a transport can
    # actually carry, and five more orders of magnitude besides, now parse.
    # Admitting the remainder needs a character-typed syntactic port threaded
    # through the record, which is a change to `raw_port`'s type contract and
    # not this ticket's business.
    return(list(ok = FALSE, value = NULL))
  }
  # Strip leading zeros over the BYTES, not via `as.numeric()`. The numeric
  # round-trip was safe only because the u16 gate above capped the digit
  # run at five: under `port_range = "unbounded"` RFC 3986 admits runs of
  # any length, and `format(as.numeric("99999999999999999999"))` returns
  # "100000000000000000000" -- a silent CORRUPTION of the source digits by
  # double-precision rounding. This is byte-identical to the old expression
  # for every value the u16 range admits ("080" -> "80", "0" -> "0",
  # "00" -> "0") and exact for the ones it does not.
  nz <- match(TRUE, pbytes != 0x30L, nomatch = length(pbytes))
  list(ok = TRUE, value = .web_chr(pbytes[nz:length(pbytes)]))
}

# The path in both spellings: `path` with its dot segments removed and `raw`
# as written, bytes no path may hold escaped in both. `written` is "" where
# the URL writes none. NULL where the parse must fail.
.web_read_path <- function(written, rules) {
  if (!nzchar(written)) {
    # An ABSENT path is the `path-abempty` empty match `empty_path` governs.
    path <- if (identical(rules$empty_path, "slash")) "/" else ""
    return(list(path = path, raw = path))
  }
  path <- .web_normalize_component(written, rules$pqf_bytes)
  if (is.null(path)) {
    return(NULL)
  }
  # `.web_normalize_component()` has percent-encoded every byte >= 0x80, so
  # `path` is pure ASCII. Byte mode (ADR 0019), with the hex digit's case
  # spelled as a class, since byte mode refuses `(?i)`; on ASCII text that
  # is what the caseless match did. `grepl()` directly, not
  # `.bytes_detect()`: this runs once per row, and `.WEB_DOT_SEGMENT_RE` is
  # a constant that test-stringi-bool-state-diag.R checks with
  # `.bytes_check_pattern()`.
  if (grepl(.WEB_DOT_SEGMENT_RE, path, perl = TRUE, useBytes = TRUE)) {
    path <- ._remove_dot_segments_whatwg(path)
  }
  # A path that dot-segment resolution EMPTIED is not an absent one: something
  # was written there, every profile roots the result, and RFC 3986's own sec
  # 5.2.4 does the same (its "/.." rule outputs "/").
  if (!nzchar(path)) {
    path <- "/"
  }
  list(path = path, raw = .web_escape_pqf_bytes(written, rules$pqf_bytes))
}

# A query or fragment slice under the same byte policy, its triplets' case
# kept: `ok` is FALSE where the parse must fail, and `value` NULL where the
# component is empty or absent.
.web_read_slice <- function(x, rules) {
  if (is.null(x) || !nzchar(x)) {
    return(list(ok = TRUE, value = NULL))
  }
  v <- .web_escape_pqf_bytes(x, rules$pqf_bytes)
  if (is.null(v)) {
    return(list(ok = FALSE, value = NULL))
  }
  if (identical(rules$pqf_source, "preserve")) {
    # Declared UTF-8 like the host (`.mark_host_utf8()`): the slice was cut
    # byte-wise, so a raw byte >= 0x80 it now keeps (RUL-015) would otherwise
    # carry the session locale's mark and compare unequal to the same bytes
    # under LC_ALL=C.
    Encoding(v) <- "UTF-8"
  } else {
    # Pure ASCII afterwards, so no encoding mark to declare.
    v <- .web_escape_high_bytes(v)
  }
  list(ok = TRUE, value = v)
}

# `.presence_kind()` for one slice; this runs once per row.
.web_slice_kind <- function(x) {
  if (is.null(x)) "absent" else if (nzchar(x)) "present" else "empty"
}
