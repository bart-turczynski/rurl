# Internal parse STATE-MODEL vocabulary + pure classifiers (ADR 0012 Layer 3a,
# RURL-tzkcbvvt).
#
# This file is the foundation of Layer 3: it defines the internal state-model
# vocabulary and the pure, vectorized classifier functions that later layers
# CONSUME -- L3b (serializers), L3c (the Stage-B eligibility matrix), and L4b
# (host parsers). It is deliberately ADDITIVE: nothing here is wired into the
# live parse pipeline yet, so byte-identity of every existing output is
# trivially preserved. The classifiers are PURE: they take already-decomposed
# pieces (scheme special-ness, the remainder after the scheme, an isolated host,
# a `//` flag, a raw component value) and never parse, never touch the web
# parser, and
# never route through the punycode/domain helpers (ADR 0002).
#
# Why a richer state model at all: ADR 0012 D2 shows a single `opaque` boolean
# CANNOT round-trip the four WHATWG non-special shapes -- `foo:bar` (opaque,
# host absent), `foo:/bar` (list, host absent, no authority), `foo:///bar`
# (list, host EMPTY, authority present), `foo://[::1]/bar` (list, IPv6 host).
# `authority_delimiter_present` records whether a `//` authority delimiter was
# present (distinguishing `foo:/bar` from `foo:///bar`) and
# `authority_payload_kind` whether that delimiter carried anything;
# `host_kind` records empty-vs-absent-vs-present WITHIN an authority. Neither
# derives the other across all four shapes, so both are retained. Public `NA`
# mapping is unchanged: both empty and absent hosts, and both empty and absent
# query/fragment, still surface as `NA` publicly -- this vocabulary is internal
# state only.

# --- enum vocabularies (first value = the natural default) ------------------

# WHATWG path discriminator (ADR 0012 D2): every Stage-B path transform and the
# WHATWG serializer key off this. RFC parsing NEVER inherits it.
.PATH_KIND <- c("list", "opaque")

# RFC 3986 section 3.3 path forms (ADR 0012 D2): the RFC posture carries this
# instead of the WHATWG opaque/list discriminator.
.RFC_PATH_FORM <- c("abempty", "absolute", "rootless", "empty")

# Host emptiness/absence within an authority (ADR 0012 D2). Both `empty` and
# `absent` map to a public NA; only internal state distinguishes them.
.HOST_KIND <- c("absent", "empty", "present")

# Payload state of a PRESENT `//` authority delimiter (P1.2 D-A): `empty` when
# the authority substring between `//` and the path start is zero-length,
# `present` when it carries anything at all (userinfo-only, port-only, or an
# ordinary host). Not applicable -- and projected NA -- when no delimiter was
# present. It is a payload state UNDER a delimiter, never a third sibling of
# absent/present.
.AUTHORITY_PAYLOAD_KIND <- c("empty", "present")

# LEGACY authority vocabulary (retired from the canonical schema by P1.2 D-D).
# Retained only as the value set of the derived, read-only `.authority_kind()`
# compatibility projection below -- never as canonical state, never as a
# serializer input.
.AUTHORITY_KIND <- c("absent", "empty", "present")

# Delimiter-presence state for query and fragment (ADR 0012 D2): `query_kind` /
# `fragment_kind`. The standard serializers retain a trailing `?`/`#` when the
# delimiter was present with an empty value, so `empty` MUST be distinguishable
# from `absent` even though both map to a public NA.
.PRESENCE_KIND <- c("absent", "empty", "present")

# WHATWG host FORM (ADR 0012 D2). Full derivation (domain-vs-opaque needs the
# scheme special-ness and the host parse) is L4b's job; the thin mapper below
# resolves only the unambiguous IP/empty cases and defers the rest.
.WHATWG_HOST_FORM <- c("domain", "opaque", "ipv4", "ipv6", "empty")

# RFC 3986 host FORM (ADR 0012 D2): adds `reg-name` and `ipvfuture` (bracketed
# IPvFuture) which the WHATWG enum lacks. As above, L4b populates the
# reg-name-vs-ipvfuture split; the thin mapper defers it.
.RFC_HOST_FORM <- c("reg-name", "ipv4", "ipv6", "ipvfuture", "empty")

# --- pure, vectorized classifiers -------------------------------------------

# All classifiers below are written as pre-allocate + logical-mask assignment
# (the repo's vectorized idiom) rather than nested `ifelse()`: it avoids
# `ifelse`'s NA-propagation footguns, keeps each branch an explicit mask, and
# stays lint-clean (no nested_ifelse). Scalar/vector args are recycled to a
# common length so mixed scalar-and-vector calls (as the tests use) work.

# WHATWG opaque-path trigger (ADR 0012 D2 / Appendix A.1, WHATWG
# #opaque-path-state). A URL's path is `opaque` iff the scheme is NON-special
# AND the remainder after the scheme `:` does NOT start with `/`; otherwise
# `list`. `remainder_after_scheme` is the input after the scheme `:` (e.g. for
# `foo:bar` it is "bar", for `foo:/bar` it is "/bar", for `foo:///bar` it is
# "///bar"). Special schemes are always `list`. A missing (NA) remainder is
# treated as not starting with `/`.
.whatwg_path_kind <- function(is_special, remainder_after_scheme) {
  n <- max(length(is_special), length(remainder_after_scheme))
  is_special <- rep_len(is_special, n)
  rem <- rep_len(remainder_after_scheme, n)
  starts_slash <- !is.na(rem) & startsWith(rem, "/")
  out <- rep("list", n)
  out[!is_special & !starts_slash] <- "opaque"
  out
}

# host_kind (ADR 0012 D2): NA -> absent; "" -> empty; else present.
.host_kind <- function(host) {
  out <- rep("present", length(host))
  out[is.na(host)] <- "absent"
  out[!is.na(host) & host == ""] <- "empty"
  out
}

# authority_payload_kind (P1.2 D-A.2). `authority` is the substring between the
# `//` delimiter and the path start (`/`, `?`, `#`, or end), or NA when no
# delimiter was present. NA -> NA (not applicable: the payload of a delimiter
# that does not exist is never forced to a substantive value); "" -> empty;
# anything else -> present.
#
# Payload-`present` does NOT assert that a host exists: `foo://@/bar`
# (userinfo-only) and `foo://:80/bar` (port-only) are both payload-present with
# an empty host. Host presence is `host_kind`'s job and is decided
# independently (P1.2 D-B).
.authority_payload_kind <- function(authority) {
  out <- rep("present", length(authority))
  out[is.na(authority)] <- NA_character_
  out[!is.na(authority) & authority == ""] <- "empty"
  out
}

# LEGACY authority_kind -- a DERIVED, READ-ONLY compatibility projection over
# the two canonical fields (P1.2 D-D). It is never canonical state and never a
# serializer input; the serializers consume `authority_delimiter_present`
# directly (P1.2 D-C), because inferring `//` from a derived component cannot
# distinguish a delimiter-present empty authority from a delimiter-absent input.
#
# The projection makes the legacy `empty` value REACHABLE for the first time --
# as a payload state under a present delimiter, which is precisely the
# unreachable-value contradiction S1-F5 recorded:
#   delimiter absent                   -> "absent"
#   delimiter present, payload empty   -> "empty"
#   delimiter present, payload present -> "present"
.authority_kind <- function(delimiter_present, payload_kind) {
  n <- max(length(delimiter_present), length(payload_kind))
  delimiter_present <- rep_len(delimiter_present, n)
  payload_kind <- rep_len(payload_kind, n)
  out <- rep("absent", n)
  present <- !is.na(delimiter_present) & delimiter_present
  out[present & !is.na(payload_kind) & payload_kind == "empty"] <- "empty"
  out[present & !is.na(payload_kind) & payload_kind == "present"] <- "present"
  out
}

# presence_kind (ADR 0012 D2): NA -> absent; "" -> empty; else present. Used for
# query_kind AND fragment_kind. The raw value MUST be captured BEFORE
# `.blank_to_na` collapses ""->NA for this to distinguish empty from absent --
# but that capture is L3b's wiring job, not this pure classifier's.
.presence_kind <- function(value) {
  out <- rep("present", length(value))
  out[is.na(value)] <- "absent"
  out[!is.na(value) & value == ""] <- "empty"
  out
}

# RFC 3986 section 3.3 path form (ADR 0012 D2). With an authority the hier-part
# grammar admits only `path-abempty` (empty or begins `/`). Without an
# authority: `empty` ("" or NA), `absolute` (begins `/`), else `rootless`
# (first segment non-empty, no leading `/`).
#
# RFC section 3.3 disambiguation note: `path-absolute` is "/" [ segment-nz ... ]
# so it can never begin with "//" -- a leading "//" without an authority is not
# a valid hier-part path (it would be read as an authority). A pure classifier
# given (has_authority = FALSE, path = "//x") is therefore fed an input the
# grammar cannot produce; we classify it `absolute` (it begins with a single
# `/`) rather than invent a fifth form. Detecting/handling that malformed case
# is the authority splitter's job upstream, not this classifier's.
.rfc_path_form <- function(has_authority, path) {
  n <- max(length(has_authority), length(path))
  has_authority <- rep_len(has_authority, n)
  path <- rep_len(path, n)
  is_empty <- is.na(path) | path == ""
  begins_slash <- !is.na(path) & startsWith(path, "/")
  out <- rep("rootless", n)
  out[!has_authority & is_empty] <- "empty"
  out[!has_authority & !is_empty & begins_slash] <- "absolute"
  out[has_authority] <- "abempty"
  out
}

# WHATWG host FORM mapper (ADR 0012 D2, L4b POPULATED by RURL-yutinyhb).
# Unambiguous cases: NA host -> NA (no form for an absent host), IPv6 -> "ipv6",
# IPv4 -> "ipv4", "" -> "empty". The domain-vs-opaque split for a present non-IP
# host needs the scheme special-ness, which the L3a signature did not carry; L4b
# threads it through the OPTIONAL `is_special` argument. When `is_special` is
# supplied (the L4b parser passes it), a present non-IP host resolves to
# "domain" (special scheme) or "opaque" (non-special). When it is left at its
# NA default (the L3a call shape) the present non-IP host stays NA -- so the
# L3a representability tests are byte-for-byte unaffected. A "domain" here does
# NOT imply the domain parser ran; the opaque parser (RURL-yutinyhb) only ever
# passes is_special = FALSE, so it always yields "opaque".
.whatwg_host_form <- function(host, is_ip_host_v6, is_ip_host_v4,
                              is_special = NA) {
  n <- max(length(host), length(is_ip_host_v6), length(is_ip_host_v4))
  host <- rep_len(host, n)
  v6 <- rep_len(is_ip_host_v6, n)
  v4 <- rep_len(is_ip_host_v4, n)
  is_special <- rep_len(is_special, n)
  v6 <- !is.na(v6) & v6
  v4 <- !is.na(v4) & v4
  out <- rep(NA_character_, n) # NA host, and unresolved non-IP host, stay NA
  out[!is.na(host) & host == ""] <- "empty"
  present_non_ip <- !is.na(host) & host != "" & !v4 & !v6
  resolvable <- present_non_ip & !is.na(is_special)
  out[resolvable & is_special] <- "domain"
  out[resolvable & !is_special] <- "opaque"
  out[v4] <- "ipv4"
  out[v6] <- "ipv6"
  out
}

# RFC 3986 host FORM mapper (ADR 0012 D2, L4b POPULATED by RURL-yutinyhb).
# Unambiguous cases as above (NA -> NA, IPv6 -> "ipv6", IPv4 -> "ipv4",
# "" -> "empty"). The reg-name-vs-ipvfuture split needs bracketed-IPvFuture
# detection; L4b enables it with the OPTIONAL `resolve` flag. When `resolve` is
# TRUE (the L4b parser passes it) a present non-IP host resolves to "ipvfuture"
# iff it is a bracketed `[v...]` IP-literal, else "reg-name". When it is left at
# its FALSE default (the L3a call shape) a present non-IP host stays NA -- so
# the L3a representability tests are byte-for-byte unaffected. IPvFuture is
# detected structurally from the host string (bracketed), NOT via punycode/UTS
# #46: the RFC host path never routes through those (ADR 0002).
.rfc_host_form <- function(host, is_ip_host_v6, is_ip_host_v4,
                           resolve = FALSE) {
  n <- max(length(host), length(is_ip_host_v6), length(is_ip_host_v4))
  host <- rep_len(host, n)
  v6 <- rep_len(is_ip_host_v6, n)
  v4 <- rep_len(is_ip_host_v4, n)
  v6 <- !is.na(v6) & v6
  v4 <- !is.na(v4) & v4
  out <- rep(NA_character_, n) # NA host, and unresolved non-IP host, stay NA
  out[!is.na(host) & host == ""] <- "empty"
  present_non_ip <- !is.na(host) & host != "" & !v4 & !v6
  if (isTRUE(resolve)) {
    is_ipvf <- present_non_ip &
      .state_bytes_test(host, .RFC3986_BRACKET_IPVFUTURE_RE)
    out[present_non_ip & !is_ipvf] <- "reg-name"
    out[is_ipvf] <- "ipvfuture"
  }
  out[v4] <- "ipv4"
  out[v6] <- "ipv6"
  out
}

# Stage B and query_param_summary() both read the parsed, lowercase scheme.
.query_transform_eligible <- function(scheme) {
  scheme %in% c("http", "https")
}

# --- Stage-B eligibility matrix (ADR 0012 D2 / Layer 3c, RURL-jqlnnaiw) ------
#
# Per-row eligibility masks that gate the Stage-B semantic-transform pipeline
# (._parse_stage_b_vec, R/parse.R). This is a PURE, vectorized classifier: it
# takes already-classified per-row state (scheme string, WHATWG path_kind via
# `.whatwg_path_kind`, host_kind via `.host_kind`, is_ip_host) plus the resolved
# `scheme_acceptance`/`url_standard`, and returns three logical masks. It never
# parses, never touches the web parser, and never routes through the
# punycode/domain
# helpers (ADR 0002).
#
# Explicit web acceptance keeps the historical Stage-B transforms. All
# masks are TRUE there, even for schemes that general admission restricts.
#
# Returns a list of three masks, each length-n:
#   - path_eligible: hierarchical/path transforms (dot-segment normalization,
#     index page, trailing slash, and the path case fold). D2 row "Hierarchical
#     path transforms": never applied to a WHATWG opaque path; TRUE for list
#     paths.
#   - host_transform_eligible: host presentation (host_encoding IDNA/unicode),
#     and the host case fold. D2 rows "Host presentation
#     (host_encoding)" + "DNS/PSL derivation": a WHATWG domain host or
#     an RFC registered name under a built-in web scheme.
#   - semantic_transform_eligible: automatic semantic transforms beyond the
#     standard (query filter/sort and www/subdomain cleaning, which also
#     requires an eligible host). D2 row "Automatic semantic transforms":
#     HTTP(S) only (ftp/file are special but not HTTP(S)). This FALSE case is
#     the `transform-skipped-ineligible-scheme` signal L5 will surface.
.stage_b_eligibility <- function(scheme_acceptance, scheme, url_standard,
                                 path_kind, host_kind, is_ip_host) {
  n <- max(
    length(scheme), length(path_kind), length(host_kind), length(is_ip_host)
  )
  scheme <- rep_len(scheme, n)
  path_kind <- rep_len(path_kind, n)
  host_kind <- rep_len(host_kind, n)
  is_ip_host <- rep_len(is_ip_host, n)

  # The web policy imposes no Stage-B restrictions.
  if (!identical(scheme_acceptance, "general")) {
    all_true <- rep(TRUE, n)
    return(list(
      path_eligible = all_true,
      host_transform_eligible = all_true,
      semantic_transform_eligible = all_true
    ))
  }

  scheme_lc <- .ascii_tolower(scheme)
  dns_schemes <- if (.is_whatwg(url_standard)) {
    .WHATWG_SPECIAL_SCHEMES
  } else {
    .SUPPORTED_SCHEMES
  }
  ip <- !is.na(is_ip_host) & is_ip_host

  # D2 "Hierarchical path transforms": eligible for list paths, never for a
  # WHATWG opaque path.
  path_eligible <- path_kind != "opaque"
  # D2 "Automatic semantic transforms": HTTP(S) only.
  semantic_transform_eligible <- .query_transform_eligible(scheme_lc)
  # RFC FTPS has a DNS host, whereas WHATWG treats it as opaque.
  host_transform_eligible <- scheme_lc %in% dns_schemes &
    host_kind == "present" & !ip

  list(
    path_eligible = path_eligible,
    host_transform_eligible = host_transform_eligible,
    semantic_transform_eligible = semantic_transform_eligible
  )
}

# --- RFC 3986 generic-URI grammar gate (ADR 0012 Layer 4a, RURL-sxssynfu) ----
#
# `.rfc3986_generic_uri_ok()` is the INDEPENDENT normative acceptance contract
# for the new RFC-general branch (ADR 0012 D1, lines 199-226). After scheme +
# component-delimiter recognition it validates that the ASCII portion of the
# input matches RFC 3986's generic `URI` grammar (RFC 3986 section 3). It is a
# PURE, vectorized validator: it NEVER runs the web parser and never delegates
# to its permissiveness (D1: "an INDEPENDENT gate, not a delegation to the
# parser"). It is deliberately ADDITIVE -- nothing here is wired into the live
# parse pipeline (L4b does that), so byte-identity of every existing output is
# trivially preserved.
#
# It is NOT wired to the punycode/domain helpers (ADR 0002) and does NOT touch
# them. It is NOT an RFC 3987 (IRI) validator. A directly-written non-ASCII
# scalar value is a grammar violation (RFC 3986 section 2: a URI is drawn from
# a subset of US-ASCII; section 2.5: non-ASCII data is written only as
# percent-encoded UTF-8 octets). Owner ruling 2026-10-12 (RUL-030, ADR 0012
# amendment 2026-10-25) withdrew the "Unicode-tolerant" extension this gate
# once carried; Unicode input belongs to `url_standard = "whatwg"`.
#
# Return value: list(ok = <logical>, diagnostic = <character>), each length-n.
#   - ok        : TRUE = accepted by the generic URI grammar; FALSE = a generic
#                 grammar violation; NA = NA input.
#   - diagnostic: "unicode-outside-rfc3986-uri" iff the row is decodable and
#                 carries a directly-written non-ASCII scalar value, which is
#                 by itself a reason the strict grammar rejects it; NA
#                 otherwise (an undecodable row is rejected without it).
#
# DELIBERATE ABNF SIMPLIFICATIONS (documented per the task):
#   * Component validation is per-component character-class + pct-encoding regex
#     plus explicit delimiter checks, not a byte-perfect ABNF derivation. Every
#     RURL-wncwfasl false-reject and every adversarial fixture is covered, and
#     the adversarial rejects are rejected.
#   * IPv4address is subsumed by `reg-name` for ACCEPTANCE (a dotted quad is a
#     valid reg-name: digits + "." are unreserved), so a distinct IPv4 grammar
#     is not needed for the gate's verdict.
#   * IPv6 is the nine S3.2.2 `IPv6address` alternatives transcribed one-to-one
#     (`::` compression, and `ls32` in its IPv4address form after any pieces
#     the alternative allows); zone identifiers are unsupported (RFC 9844
#     restored RFC 3986's zone-less `IP-literal`).
#   * Scheme-specific restrictions are NOT generic gates (D1 rule 6): a
#     comma-less `data:` or a `mailto:` with a fragment is an `ok` generic parse
#     here; those are L5 scheme diagnostics, not gate failures.

# character-class fragments (contents for a `[...]`), RFC 3986 section 2.2/2.3.
.RFC3986_UNRESERVED <- "A-Za-z0-9._~\\-"
.RFC3986_SUBDELIMS <- "!$&'()*+,;="
# The class admits directly-written non-ASCII scalar values wherever a data
# character is admitted, so the component walk judges only the ASCII grammar:
# an otherwise-invalid ASCII portion fails even with non-ASCII present. The
# strict rejection of the non-ASCII itself (RUL-030) is a separate whole-string
# test in `.rfc3986_generic_uri_ok()`.
#
# Spelled in bytes (ADR 0019, RURL-oahhlnvf): the class searches run in byte
# mode, where `\x80-\xff` is every byte of a multibyte UTF-8 sequence, so on
# valid UTF-8 it admits exactly what the code-point range `\x{0080}-\x{10FFFF}`
# admitted. On invalid UTF-8 it would also admit a stray octet, so validity
# rests on decodability, checked twice: by the undecodable preflight in
# `.rfc3986_generic_uri_ok()` and by the mask in `.rfc3986_class_ok()`.
.RFC3986_NONASCII <- "\\x80-\\xff"

# Build the search for the FIRST character that cannot appear in a
# "*(data / pct-encoded)" production whose data class is the unreserved +
# sub-delims + non-ASCII set plus the component-specific `extra` characters
# (e.g. ":" for userinfo, ":@/" for a path): any character outside the class and
# not "%", or a "%" not followed by two hex digits. The component is valid iff
# the search finds nothing (`.rfc3986_class_ok()`).
#
# Why a search and not the anchored `\A(?:[class]|%XX)*\z` match it replaces
# (RURL-vewhvxnb): ICU keeps backtrack state for every repetition of that
# group, so a component of about 5e5 characters threw "Regular expression
# backtrack stack overflow" and the throw took the whole vectorized call with
# it. The search has no repetition to backtrack over, so it runs in linear time.
#
# No anchors are needed, so the `$`-before-a-line-terminator trap cannot arise:
# a trailing LF, VT, FF or CR is an ASCII character outside every class, found
# like any other (RURL-dergzwku: a general-scheme userinfo accepted `u\n` when
# the grammar used `^...$`). RFC 3986 has no removal step, so the grammar
# REJECTS these rather than stripping them the way the WHATWG parser does.
.rfc3986_class_bad_re <- function(extra) {
  paste0(
    "[^", .RFC3986_UNRESERVED, .RFC3986_SUBDELIMS, extra,
    .RFC3986_NONASCII, "%]|%(?![0-9A-Fa-f]{2})"
  )
}

# reg-name = *( unreserved / pct-encoded / sub-delims )                (S3.2.2)
.RFC3986_HOST_BAD_RE <- .rfc3986_class_bad_re("")
# userinfo = *( unreserved / pct-encoded / sub-delims / ":" )          (S3.2.1)
.RFC3986_USERINFO_BAD_RE <- .rfc3986_class_bad_re(":")
# path segments: pchar = unreserved / pct-encoded / sub-delims / ":" / "@",
# joined by "/". A raw "@"/":" is a LEGAL pchar (why `mailto:a@b.com` accepts).
.RFC3986_PATH_BAD_RE <- .rfc3986_class_bad_re(":@/")
# query / fragment = *( pchar / "/" / "?" )                        (S3.4/S3.5)
.RFC3986_QF_BAD_RE <- .rfc3986_class_bad_re(":@/?")
# port = *DIGIT (empty port is legal); non-ASCII is NOT tolerated here (S3.2.3).
.RFC3986_PORT_RE <- "\\A[0-9]*\\z"
# A WHATWG non-null port: one or more ASCII digits (`.parse_opaque_url_one()`).
.WHATWG_PORT_RE <- "\\A[0-9]+\\z"

# The forbidden HOST code points of `.WHATWG_FORBIDDEN_HOST_ONLY_CP`
# (R/utils.R) in a byte-mode class: the same ASCII set, with U+0020 written
# as a literal space, because PCRE has no `\u` escape. A test checks the two
# classes agree on every ASCII character.
.WHATWG_FORBIDDEN_HOST_ONLY_BYTES <- "[ #/:<>?@\\[\\]\\\\^|]"

# Byte-mode test for the per-row helpers of the grammar walk and the opaque
# and RFC host parsers (ADR 0019: `perl = TRUE, useBytes = TRUE`). They run
# once per component per row, so they call `grepl()` directly rather than
# `.bytes_detect()`, whose per-call pattern check walks the pattern's bytes in
# R: about 0.9 ms a call for `.RFC3986_IPV6_RE`, against 0.08 ms for the match
# itself. Every pattern passed here is a constant of this file, and
# tests/testthat/test-stringi-bool-state-diag.R runs each through
# `.bytes_check_pattern()`, so none uses a construct that reads the locale.
# Their characters are ASCII apart from the byte range `.RFC3986_NONASCII`,
# so on valid UTF-8 they match the same text in bytes as in code points
# (UTF-8 is self-synchronizing). An NA element gives FALSE.
.state_bytes_test <- function(s, re) {
  grepl(re, s, perl = TRUE, useBytes = TRUE)
}

# IPv4address, and the full dotted quad, for embedded-IPv4 IPv6 forms (S3.2.2).
# dec-octet = DIGIT / %x31-39 DIGIT / "1" 2DIGIT / "2" %x30-34 DIGIT /
# "25" %x30-35: no leading zero, so "01" is not a dec-octet (RURL-escneidz).
.RFC3986_IPV4 <- "(25[0-5]|2[0-4][0-9]|1[0-9][0-9]|[1-9][0-9]|[0-9])"
.RFC3986_IPV4_QUAD <- paste0("(", .RFC3986_IPV4, "\\.){3}", .RFC3986_IPV4)
# The whole host as an IPv4address (`.rfc_host_one()`).
.RFC3986_IPV4_RE <- paste0("\\A", .RFC3986_IPV4_QUAD, "\\z")

# IPv6address, transcribed one-to-one from the nine S3.2.2 alternatives, with
# ls32 = ( h16 ":" h16 ) / IPv4address. The IPv4 form of ls32 may follow any
# number of `h16 ":"` pieces an alternative allows (`fe80::5efe:1.2.3.4`,
# `1:2:3:4:5:6:1.2.3.4`); the earlier hand-expanded alternation admitted a
# dotted tail only after `::`, `::ffff:` or `h16...::` (RURL-escneidz).
# ASCII-only (no non-ASCII tolerance inside brackets); zone identifiers
# unsupported.
.RFC3986_IPV6_RE <- local({
  h16 <- "[0-9A-Fa-f]{1,4}"
  ls32 <- paste0("(", h16, ":", h16, "|", .RFC3986_IPV4_QUAD, ")")
  # [ *k( h16 ":" ) h16 ]
  lead <- function(k) paste0("((", h16, ":){0,", k, "}", h16, ")?")
  paste0("\\A(", paste(
    paste0("(", h16, ":){6}", ls32),
    paste0("::(", h16, ":){5}", ls32),
    paste0("(", h16, ")?::(", h16, ":){4}", ls32),
    paste0(lead(1), "::(", h16, ":){3}", ls32),
    paste0(lead(2), "::(", h16, ":){2}", ls32),
    paste0(lead(3), "::", h16, ":", ls32),
    paste0(lead(4), "::", ls32),
    paste0(lead(5), "::", h16),
    paste0(lead(6), "::"),
    sep = "|"
  ), ")\\z")
})

# IPvFuture = "v" 1*HEXDIG "." 1*( unreserved / sub-delims / ":" )     (S3.2.2)
# The quoted "v" matches either ASCII case (RFC 5234 sec 2.3).
.RFC3986_IPVFUTURE_RE <- paste0(
  "\\A[vV][0-9A-Fa-f]+\\.[", .RFC3986_UNRESERVED, .RFC3986_SUBDELIMS, ":]+\\z"
)

# Bracketed IPvFuture IP-literal `"[" IPvFuture "]"` (RURL-yutinyhb). Used by
# the `.rfc_host_form` mapper to distinguish an `ipvfuture` host FORM from
# `reg-name` once L4b resolves a present non-IP RFC host (the bracket is part of
# the stored host value then). Same inner grammar as `.RFC3986_IPVFUTURE_RE`.
.RFC3986_BRACKET_IPVFUTURE_RE <- paste0(
  "\\A\\[[vV][0-9A-Fa-f]+\\.[", .RFC3986_UNRESERVED, .RFC3986_SUBDELIMS,
  ":]+\\]\\z"
)

# The scheme of each element: `ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )`
# before a ":" at the very start (RFC 3986 S3.1; WHATWG scheme start and scheme
# states), or NA. Byte mode (ADR 0019): a leading U+FEFF is data, so a row it
# leads has no scheme, where stringi's match read past the mark and found one;
# each caller already rejected such a row on its own. The pattern is ASCII, so
# the scheme's byte length is the offset of its colon in the unit
# `.bytes_cut()` cuts in. NA in, NA out.
#
# `.scheme_prefix_len()` runs a constant byte-mode `regexpr()` rather than
# `.bytes_capture()`: the scalar grammar walk and the opaque decomposer call it
# once per row, and the wrapper's interpreted pattern check cost more than the
# match. A test holds the pattern to `.bytes_check_pattern()`, as
# `.TOKEN_OPAQUE_RE` is held (RURL-oahhlnvf review).
.SCHEME_PREFIX_RE <- "\\A[A-Za-z][A-Za-z0-9+.\\-]*+:"
.scheme_prefix_len <- function(x) {
  m <- regexpr(.SCHEME_PREFIX_RE, x, perl = TRUE, useBytes = TRUE)
  len <- attr(m, "match.length") - 1L
  len[is.na(m) | m < 1L] <- NA_integer_
  len
}
.scheme_prefix <- function(x) {
  .bytes_cut(x, 1L, .scheme_prefix_len(x))
}
# A `file:` scheme, ASCII case-insensitive, spelled as letter classes.
.FILE_SCHEME_PREFIX_RE <- "\\A[Ff][Ii][Ll][Ee]:"

# First 1-based BYTE index of the literal `ch` in `s`, or 0L when absent.
# Byte mode (ADR 0019), so every caller cuts at it with `.bytes_cut()`, in the
# same unit: a position in characters cut in bytes, or the reverse, mis-slices
# multibyte text. A U+FEFF that starts `s` is a byte run like any other; the
# stringi fixed locator read past it and placed the port colon a character
# early (RURL-biunpazk). `s` is one string. A fixed byte-mode `regexpr()`, the
# one `.bytes_locate(fixed = TRUE)` runs, called directly because the walk
# calls it several times per row; `ch` is one ASCII byte at every call site.
.rfc3986_first_index <- function(s, ch) {
  pos <- regexpr(ch, s, fixed = TRUE, useBytes = TRUE)
  if (is.na(pos) || pos < 1L) 0L else as.integer(pos)
}

# Whole-string match of the anchored port regex (`.RFC3986_PORT_RE`; an empty
# port is legal). Returns a single TRUE/FALSE. Its single-class repetition
# keeps no per-repetition backtrack state, unlike the component classes, which
# use `.rfc3986_class_ok()`.
.rfc3986_match <- function(s, re) {
  isTRUE(.state_bytes_test(s, re))
}

# Component class check: TRUE iff `s` contains no character the `bad` search
# (built by `.rfc3986_class_bad_re()`) finds. The empty string passes -- an
# empty reg-name/userinfo/path/query/fragment is legal. Vectorized; a missing
# element is FALSE. The search runs in byte mode (ADR 0019), where the
# non-ASCII range `.RFC3986_NONASCII` admits any high byte, so the search
# alone does not judge decodability. This is an acceptance seam, so it keeps
# the decodable mask (ADR 0019, "Acceptance at host seams"): an element that
# is not valid UTF-8 fails, as no RFC 3986 production admits a stray octet.
# A latin1-marked element decodes by definition, as in `.grepl_decodable()`.
# The undecodable preflight in `.rfc3986_generic_uri_ok()`, the only caller
# path, rejects such a row before the walk in any case.
.rfc3986_class_ok <- function(s, bad) {
  decodable <- validUTF8(s) | Encoding(s) == "latin1"
  !is.na(s) & decodable & !.state_bytes_test(s, bad)
}

# IP-literal inner form: IPv6address / IPvFuture (S3.2.2). Empty inner (`[]`) or
# any malformation (non-hex, missing groups) -> FALSE.
.rfc3986_valid_ip_literal <- function(inner) {
  isTRUE(.state_bytes_test(inner, .RFC3986_IPV6_RE)) ||
    isTRUE(.state_bytes_test(inner, .RFC3986_IPVFUTURE_RE))
}

# host [ ":" port ] (S3.2.2/S3.2.3). A bracketed IP-literal owns any ":" inside
# it; only a trailing ":port" after "]" is a port. A non-bracketed host is a
# reg-name (which forbids ":"), so the first ":" is the port delimiter.
.rfc3986_valid_hostport <- function(hp) {
  if (startsWith(hp, "[")) {
    rb <- .rfc3986_first_index(hp, "]")
    if (rb == 0L) {
      return(FALSE) # bracket opened but never closed
    }
    if (!.rfc3986_valid_ip_literal(.bytes_cut(hp, 2L, rb - 1L))) {
      return(FALSE)
    }
    after <- .bytes_cut(hp, rb + 1L, .Machine$integer.max)
    if (!nzchar(after)) {
      return(TRUE)
    }
    if (!startsWith(after, ":")) {
      return(FALSE) # junk after the "]" that is not a port
    }
    return(.rfc3986_match(.bytes_cut(after, 2L, .Machine$integer.max),
                          .RFC3986_PORT_RE))
  }
  cpos <- .rfc3986_first_index(hp, ":")
  if (cpos > 0L) {
    if (!.rfc3986_match(.bytes_cut(hp, cpos + 1L, .Machine$integer.max),
                        .RFC3986_PORT_RE)) {
      return(FALSE)
    }
    return(.rfc3986_class_ok(.bytes_cut(hp, 1L, cpos - 1L),
                             .RFC3986_HOST_BAD_RE))
  }
  .rfc3986_class_ok(hp, .RFC3986_HOST_BAD_RE)
}

# authority = [ userinfo "@" ] host [ ":" port ] (S3.2). userinfo and reg-name
# both FORBID a raw "@" (it must be %40), so a valid authority carries AT MOST
# ONE "@" -- its single userinfo/host separator. D1's headline reject: a
# repeated raw "@" (`scheme://username@@@@example.com`) is a generic-grammar
# FAILURE even though a permissive splitter can recover a host.
.rfc3986_valid_authority <- function(authority) {
  # The number of raw "@" bytes, counted on the raw bytes so a latin1-marked
  # authority (legal on this walk) is read as it is; the byte layer refuses it.
  n_at <- sum(charToRaw(authority) == as.raw(0x40L))
  if (n_at > 1L) {
    return(FALSE)
  }
  if (n_at == 1L) {
    apos <- .rfc3986_first_index(authority, "@")
    userinfo <- .bytes_cut(authority, 1L, apos - 1L)
    if (!.rfc3986_class_ok(userinfo, .RFC3986_USERINFO_BAD_RE)) {
      return(FALSE)
    }
    return(.rfc3986_valid_hostport(
      .bytes_cut(authority, apos + 1L, .Machine$integer.max)
    ))
  }
  .rfc3986_valid_hostport(authority)
}

# hier-part (S3.3). Authority is present IFF the hier-part starts "//"; then the
# rest is path-abempty. Otherwise it is path-absolute / path-rootless /
# path-empty, all validated by the shared path matcher (segment ":" and "@" are
# legal pchar, so a scheme-less rootless path like `example.com/path` is fine).
.rfc3986_valid_hier_part <- function(hp) {
  if (!startsWith(hp, "//")) {
    return(.rfc3986_class_ok(hp, .RFC3986_PATH_BAD_RE))
  }
  ap <- .bytes_cut(hp, 3L, .Machine$integer.max)
  spos <- .rfc3986_first_index(ap, "/")
  if (spos > 0L) {
    authority <- .bytes_cut(ap, 1L, spos - 1L)
    path <- .bytes_cut(ap, spos, .Machine$integer.max)
  } else {
    authority <- ap
    path <- ""
  }
  if (!.rfc3986_valid_authority(authority)) {
    return(FALSE)
  }
  .rfc3986_class_ok(path, .RFC3986_PATH_BAD_RE)
}

# The walk: TRUE / FALSE / NA per input (see the wrapper's contract). The
# scheme, fragment and query are split off for the whole vector at once, and
# only the hier-part is walked per row. Every locate and cut counts bytes
# (ADR 0019). A row that has failed is not read further, as the scalar walk
# returned at its first failure.
.rfc3986_generic_uri_ok_walk <- function(x) {
  out <- rep(NA, length(x))
  # scheme = ALPHA *( ALPHA / DIGIT / "+" / "-" / "." ) ":" (S3.1). A missing
  # scheme means the string is not a generic URI at all -> reject. Non-ASCII in
  # the scheme position fails this ASCII-only match (scheme is never tolerant).
  scheme_len <- .scheme_prefix_len(x)
  out[!is.na(x) & is.na(scheme_len)] <- FALSE
  go <- which(!is.na(scheme_len))
  if (length(go) == 0L) {
    return(out)
  }
  rest <- .bytes_cut(x[go], scheme_len[go] + 2L, .Machine$integer.max)
  ok <- rep(TRUE, length(go))
  # fragment = everything after the FIRST "#" (S3.5), then query = everything
  # after the FIRST "?" in what remains (S3.4).
  for (delim in c("#", "?")) {
    pos <- .bytes_locate(rest, delim, fixed = TRUE)[, "start"]
    hit <- ok & !is.na(pos)
    if (any(hit)) {
      ok[hit] <- .rfc3986_class_ok(
        .bytes_cut(rest[hit], pos[hit] + 1L, .Machine$integer.max),
        .RFC3986_QF_BAD_RE
      )
      rest[hit] <- .bytes_cut(rest[hit], 1L, pos[hit] - 1L)
    }
  }
  if (any(ok)) {
    ok[ok] <- vapply(rest[ok], .rfc3986_valid_hier_part, logical(1L),
                     USE.NAMES = FALSE)
  }
  out[go] <- ok
  out
}

# Pin the byte->code-point reading this grammar walks, so the VERDICT does not
# depend on the session locale (RURL-kmpnbvdl).
#
# The walk used to mix two indexing schemes: `stri_locate_first_regex()`
# counted CODE POINTS (stringi decodes first), while
# `substring()` / `nchar()` count NATIVE characters. For a string marked
# "unknown" -- which is what `rawToChar()` and most user input produce -- native
# means the session encoding, so `<C3><A9>` is ONE character under a UTF-8
# locale and TWO under `LC_ALL=C`. The two schemes then disagree and the
# grammar slices the authority at the wrong offset: `ftp://é:é@example.com/p`
# was admitted (`ok-ftp`) under a UTF-8 session and REJECTED (`error`) under
# `LC_ALL=C`, on byte-identical input. The walk now locates and cuts in bytes
# (ADR 0019), one unit throughout; the declaration still fixes what the
# non-ASCII class and the decodable mask read.
#
# The non-ASCII range in the data class (`.RFC3986_NONASCII`) admits non-ASCII
# SCALAR VALUES, and a scalar value only exists once an encoding is fixed. UTF-8
# is that encoding everywhere else in the package (`.mark_host_utf8()`,
# `.web_high_bytes_ok()`), so declaring it here makes the gate agree with the
# parser it gates instead of with whoever set LC_CTYPE.
#
# `Encoding<-`, never `enc2utf8()`: the bytes must not move, only their reading
# be fixed -- `enc2utf8()` TRANSCODES from the session locale, which is the very
# sensitivity being removed. Only "unknown" (native) elements are touched: an
# explicit "UTF-8"/"latin1"/"bytes" declaration is already locale-invariant and
# is the caller stating what the bytes mean, so it stands. Invalid octets stay
# invalid -- a declared-UTF-8 string holding `<80>` is caught by the
# `undecodable` preflight in `.rfc3986_generic_uri_ok()` and rejected in EVERY
# locale, which is the correct answer: a lone continuation byte is not a scalar
# value and no RFC 3986 production admits it.
.rfc3986_declare_native_utf8 <- function(url) {
  native <- !is.na(url) & Encoding(url) == "unknown"
  if (any(native)) {
    Encoding(url[native]) <- "UTF-8"
  }
  url
}

# Vectorized public-internal gate. A row carrying a directly-written non-ASCII
# scalar value is rejected and flagged with `diagnostic`, whatever its ASCII
# portion does (RUL-030).
.rfc3986_generic_uri_ok <- function(url) {
  n <- length(url)
  url <- .rfc3986_declare_native_utf8(url)
  # Bytes that do not decode are rejected WITHOUT walking the grammar, and that
  # is a shortcut for a proof, not a convenience: the walk covers the whole
  # string (scheme / authority / path / query / fragment leave no byte
  # unclassified), every production is ASCII apart from the
  # `.RFC3986_NONASCII` scalar-value tolerance of the component classes (which
  # never decides a verdict: the whole-string test below rejects any non-ASCII
  # row whatever the walk says), and an octet sequence that is
  # not valid UTF-8 denotes no scalar value. So an undecodable element must
  # fail whichever component it lands in -- FALSE is the answer the walk would
  # have reached had it been able to run.
  #
  # The walk once sliced with `substring()`/`nchar()`, which THROW
  # `invalid multibyte string` on a declared-UTF-8 string holding invalid
  # octets. That throw aborted the entire vectorized call -- `get_host()` over
  # 1000 URLs lost all 1000 because one carried a stray `<80>` (RURL-kmpnbvdl).
  # `safe_parse_urls()` is named for the promise this broke. It now cuts in
  # bytes and would not throw, but the verdict above stands either way.
  #
  # Scoped to elements DECLARED UTF-8 (including the ones just declared above).
  # A "latin1" element decodes by definition -- every octet is a latin1
  # character -- so it walks normally and is never caught here.
  undecodable <- !is.na(url) & Encoding(url) == "UTF-8" & !validUTF8(url)
  # A string led by U+FEFF has no scheme (S3.1: the first character is an
  # ALPHA), and the walk's byte-mode scheme capture finds none there, so it
  # needs no mask (ADR 0005's guard retired by ADR 0019, RURL-dddxutjf).
  walkable <- !undecodable
  ok <- rep(NA, n)
  ok[undecodable] <- FALSE
  if (any(walkable)) {
    # The byte layer refuses a latin1 mark, so a latin1 element walks as its
    # exact UTF-8 spelling (`.latin1_input_to_utf8()`). Every delimiter is
    # ASCII and each latin1 character becomes one non-ASCII scalar value,
    # which the class admits as it admitted the latin1 character, so the
    # verdict is the one the latin1 text earns.
    ok[walkable] <- .rfc3986_generic_uri_ok_walk(
      .latin1_input_to_utf8(url[walkable])
    )
  }
  # A byte outside ASCII. In valid UTF-8 a non-ASCII code point is exactly a
  # run of high bytes, and in latin1 a high byte is one, so this reads the
  # same as `\P{ASCII}` for both marks a decodable row may carry; an
  # undecodable row is already FALSE and is not flagged, since its octets
  # denote no scalar value. `grepl()` directly, not `.bytes_detect()`: a
  # latin1 element is legal here (see above) and the wrapper refuses that
  # mark. An NA element gives FALSE.
  #
  # The strict test reads the whole string, not one component: RFC 3986
  # section 2 bounds every character of a URI to US-ASCII, so no component
  # (scheme, userinfo, host, port, path, query, fragment) is exempt, and a
  # U+FEFF that leads the string is rejected by the same rule.
  has_non_ascii <- grepl("[^\\x00-\\x7f]", url, perl = TRUE, useBytes = TRUE)
  flagged <- !is.na(url) & !undecodable & has_non_ascii
  ok[flagged] <- FALSE
  diagnostic <- rep(NA_character_, n)
  diagnostic[flagged] <- "unicode-outside-rfc3986-uri"
  list(ok = ok, diagnostic = diagnostic)
}

# UNIFORM profile gate (RURL-qrfrvmkg / RURL-pfewxbhb Option (a)).
#
# `.rfc3986_generic_uri_ok()` above is the grammar; this is the one place that
# says WHEN it binds. Until this unit it bound only where rurl happened to own
# the parser -- the RFC 8089 `file:` overlay (Gate 1) and the general-routed
# opaque/RFC rows -- so `file://C|/x` was an error while `http://a|b/` parsed,
# with '|' admitted by no RFC 3986 production either way. That made the profile
# a property of the ROUTE rather than of the selected standard. Under
# `url_standard = "rfc3986"` the gate now binds on EVERY row, whichever route
# it takes (web, path-rootless, `file:`, general): selecting a standard
# selects its grammar, uniformly.
#
# Byte-identity elsewhere is by construction: `whatwg` returns an all-TRUE
# mask, so `parse_ok` is unchanged bit for bit.
#
# NA input yields NA from the grammar; it is folded to FALSE here because such
# rows are already non-parseable, and a mask must be a plain logical.
.rfc3986_uniform_gate_ok <- function(url, url_standard) {
  if (!identical(url_standard, "rfc3986")) {
    return(rep(TRUE, length(url)))
  }
  ok <- .rfc3986_uri_reference_ok(url)
  ok[is.na(ok)] <- FALSE
  ok
}

# --- Posture host/opaque parsers (ADR 0012 Layer 4b, RURL-yutinyhb) ----------
#
# The HOST/OPAQUE decomposition functions `general` acceptance calls through the
# router below (`.general_parse_vec()`). They NEVER route a non-special / opaque
# / reg-name host through the punycode or domain.R helpers (ADR 0002 -- hard):
# the opaque host is UTF-8 percent-encoded, the RFC host is source-preserving,
# and ASCII case is kept in both (case policy is a separate phase).
#
# `.parse_opaque_urls_vec(url, url_standard)` returns a COLUMNAR list (each
# element length-n): decomposed components plus the internal STATE kinds. The
# activation unit reads the posture-appropriate columns:
#   - ok            : logical; FALSE = a host parse failure (forbidden-host cp,
#                     or a malformed bracketed IP literal) OR an un-decomposable
#                     input (missing scheme / NA). The four legal WHATWG shapes
#                     and every legal RFC host are ok = TRUE.
#   - scheme        : the source scheme spelling (case preserved; posture case
#                     policy is applied later).
#   - host          : NA (absent) / "" (empty) / value. WHATWG opaque hosts are
#                     UTF-8 %-encoded; RFC hosts are source-preserving.
#   - port          : NA (absent) / "" / digits (source-preserving string).
#   - path          : the path body (opaque path is the whole remainder string).
#   - query/fragment: NA (absent) / "" (empty-but-present) / value.
#   - path_kind     : WHATWG list/opaque (`.whatwg_path_kind`); NA under RFC.
#   - rfc_path_form : RFC abempty/absolute/rootless/empty (`.rfc_path_form`); NA
#                     under WHATWG.
#   - host_kind     : `.host_kind` (absent/empty/present).
#   - authority_delimiter_present : logical; was a `//` authority delimiter
#                     present after the scheme `:` (P1.2 D-A.1). This is the
#                     fact the L3b serializers consume to decide `//` emission.
#   - authority_payload_kind : empty (the authority substring under a present
#                     `//` is zero-length) / present (it carries anything at
#                     all) / NA when no delimiter was present (P1.2 D-A.2).
#   - host_form     : via the `.whatwg_host_form` / `.rfc_host_form` mappers.

# Split an authority component into userinfo / host / port (ADR 0012 Layer 4b).
# userinfo is everything before the LAST `@` (WHATWG credentials rule; a valid
# RFC authority carries at most one `@`, enforced separately by the L4a gate).
# A bracketed IP-literal owns any `:` inside it -- only a trailing `:port` after
# `]` is the port, and any other text after `]` keeps the whole hostport as the
# host, which the caller then fails (the host parsers on the general route, the
# RFC 3986 grammar gate on the `file:` overlay); a non-bracketed host's first
# `:` is the port delimiter.
# authority == "" yields host == "" (empty), userinfo/port NA. Every locate and
# cut is in bytes (ADR 0019), where a U+FEFF that starts the authority or the
# host is data; the stringi fixed locators read past it (see
# .rfc3986_first_index(), RURL-biunpazk).
.split_authority <- function(authority) {
  userinfo <- NA_character_
  hostport <- authority
  at <- if (is.na(authority)) 0L else .last_byte_index(authority, "@")
  if (at > 0L) {
    userinfo <- .bytes_cut(authority, 1L, at - 1L)
    hostport <- .bytes_cut(authority, at + 1L, .Machine$integer.max)
  }
  host <- hostport
  port <- NA_character_
  if (startsWith(hostport, "[")) {
    rb <- .rfc3986_first_index(hostport, "]")
    after <- if (rb > 0L) {
      .bytes_cut(hostport, rb + 1L, .Machine$integer.max)
    } else {
      ""
    }
    # Only an empty tail or a `:port` ends the literal at its `]`. Any other
    # tail (`[::1]x`, `[::1]]`, `[::1]\x`) stays in the host, where the host
    # parsers fail it ("must end with `]`", or the IPv6 parser): the WHATWG
    # host state hands the whole buffer up to `:` (outside brackets), `/`, `?`
    # or `#` to the host parser, and RFC 3986 sec 3.2.2 lets nothing follow an
    # IP-literal but `:port`. Cutting at the `]` dropped the tail and parsed
    # `[::1]` (RURL-rrqzdahp).
    if (rb > 0L && (!nzchar(after) || startsWith(after, ":"))) {
      host <- .bytes_cut(hostport, 1L, rb)
      if (nzchar(after)) {
        port <- .bytes_cut(after, 2L, .Machine$integer.max)
      }
    }
  } else {
    cpos <- .rfc3986_first_index(hostport, ":")
    if (cpos > 0L) {
      host <- .bytes_cut(hostport, 1L, cpos - 1L)
      port <- .bytes_cut(hostport, cpos + 1L, .Machine$integer.max)
    }
  }
  list(userinfo = userinfo, host = host, port = port)
}

# WHATWG opaque-HOST parse of ONE non-special authority host (ADR 0012 D1 / A.1;
# WHATWG #concept-opaque-host-parser). Preserve ASCII case, NO IDNA, NO IPv4
# coercion, NO punycode/domain routing (ADR 0002). A bracketed host is an IPv6
# literal -- the forbidden-host reject does NOT apply to it, but its inner form
# must be a valid IPv6 address (WHATWG has no IPvFuture) and, once parsed, is
# re-serialized by the scheme-independent WHATWG IPv6 serializer (zero-run
# compression, lowercase hex, no dotted-quad tail) exactly as the special-scheme
# branch does in Phase 5b (RURL-cyxegfjs). A non-bracketed host
# rejects the forbidden-HOST code points (`.WHATWG_FORBIDDEN_HOST_ONLY_CP`, NOT
# the stricter forbidden-DOMAIN set), then is UTF-8 percent-encoded with the
# C0-control set. `%` is NOT forbidden (a malformed `%` is an L5
# validation-error fact, not a failure here). Returns list(ok, host, v6, v4).
.whatwg_opaque_host_one <- function(host) {
  if (startsWith(host, "[")) {
    if (!endsWith(host, "]")) {
      return(list(ok = FALSE, host = host, is_v6 = FALSE, is_v4 = FALSE))
    }
    inner <- substring(host, 2L, nchar(host) - 1L)
    if (!isTRUE(.state_bytes_test(inner, .RFC3986_IPV6_RE))) {
      return(list(ok = FALSE, host = host, is_v6 = FALSE, is_v4 = FALSE))
    }
    return(list(
      ok = TRUE, host = .serialize_whatwg_ipv6_host(host),
      is_v6 = TRUE, is_v4 = FALSE
    ))
  }
  # The class is ASCII, so byte mode finds the same characters in an
  # undecodable host as stringi did (it read each stray octet as U+FFFD, which
  # is outside the class): the reject side is unchanged for every row.
  forbidden <- .state_bytes_test(host, .WHATWG_FORBIDDEN_HOST_ONLY_BYTES)
  if (isTRUE(forbidden)) {
    return(list(ok = FALSE, host = host, is_v6 = FALSE, is_v4 = FALSE))
  }
  encoded <- .whatwg_component_percent_encode(host, integer(0))
  list(ok = TRUE, host = encoded, is_v6 = FALSE, is_v4 = FALSE)
}

# RFC-3986 host parse of ONE authority host (ADR 0012 D1 / A.2). Source
# preserving (the `rfc-syntax` posture disclaims normalization): preserve case,
# NO punycode, NO percent-encoding. A bracketed host is an IP-literal -- inner
# IPv6 or IPvFuture; a malformed inner is a host parse failure. A non-bracketed
# host is `reg-name` or `IPv4address` (both accepted verbatim; the FORM split is
# left to the mapper). Returns list(ok, host, is_v6, is_v4).
.rfc_host_one <- function(host) {
  if (startsWith(host, "[")) {
    if (!endsWith(host, "]")) {
      return(list(ok = FALSE, host = host, is_v6 = FALSE, is_v4 = FALSE))
    }
    inner <- substring(host, 2L, nchar(host) - 1L)
    if (isTRUE(.state_bytes_test(inner, .RFC3986_IPV6_RE))) {
      return(list(ok = TRUE, host = host, is_v6 = TRUE, is_v4 = FALSE))
    }
    if (isTRUE(.state_bytes_test(inner, .RFC3986_IPVFUTURE_RE))) {
      return(list(ok = TRUE, host = host, is_v6 = FALSE, is_v4 = FALSE))
    }
    return(list(ok = FALSE, host = host, is_v6 = FALSE, is_v4 = FALSE))
  }
  is_v4 <- isTRUE(.state_bytes_test(host, .RFC3986_IPV4_RE))
  list(ok = TRUE, host = host, is_v6 = FALSE, is_v4 = is_v4)
}

# Split each element at its FIRST `#`, then at the FIRST `?` in what remains
# (RFC 3986 S3.4/S3.5; WHATWG path, query and fragment states), for the whole
# vector at once. Query and fragment are captured empty-but-present so
# `.presence_kind` can mark "empty", and NA where the delimiter is absent.
# `delimited` says whether either delimiter ended the path. Bytes throughout
# (ADR 0019). An NA element stays NA in `rest`.
.split_query_fragment_vec <- function(rest) {
  n <- length(rest)
  query <- rep(NA_character_, n)
  fragment <- rep(NA_character_, n)
  hpos <- .bytes_locate(rest, "#", fixed = TRUE)[, "start"]
  hhit <- !is.na(hpos)
  if (any(hhit)) {
    fragment[hhit] <- .bytes_cut(rest[hhit], hpos[hhit] + 1L,
                                 .Machine$integer.max)
    rest[hhit] <- .bytes_cut(rest[hhit], 1L, hpos[hhit] - 1L)
  }
  qpos <- .bytes_locate(rest, "?", fixed = TRUE)[, "start"]
  qhit <- !is.na(qpos)
  if (any(qhit)) {
    query[qhit] <- .bytes_cut(rest[qhit], qpos[qhit] + 1L,
                              .Machine$integer.max)
    rest[qhit] <- .bytes_cut(rest[qhit], 1L, qpos[qhit] - 1L)
  }
  list(rest = rest, query = query, fragment = fragment,
       delimited = hhit | qhit)
}

# Decompose ONE scheme-bearing non-special / general input (ADR 0012 D1/D2,
# Appendix A.1). See `.parse_opaque_urls_vec` for the column contract. The
# vectorized caller has already cut the scheme, the remainder after its colon,
# and the query and fragment off the remainder (`rest` is what is left); an NA
# `scheme` means the input had none.
.parse_opaque_url_one <- function(scheme, remainder, rest, query, fragment,
                                  delimited, url_standard) {
  na <- NA_character_
  blank <- list(
    ok = FALSE, scheme = na, host = na, port = na, path = na, query = na,
    fragment = na, path_kind = na, rfc_path_form = na, host_kind = "absent",
    authority_delimiter_present = FALSE, authority_payload_kind = na,
    query_kind = "absent",
    fragment_kind = "absent", host_form = na,
    userinfo = na, userinfo_kind = na
  )
  if (is.na(scheme)) {
    return(blank) # not a scheme-bearing input -> cannot decompose
  }
  is_special <- .ascii_tolower(scheme) %in% .WHATWG_SPECIAL_SCHEMES
  is_whatwg <- identical(url_standard, "whatwg")

  path_kind <- na
  rfc_path_form <- na
  host <- na
  port <- na
  # userinfo stays NA unless an authority actually supplies one. An opaque path
  # and a scheme with no `//` have no authority to carry credentials at all.
  userinfo <- na
  is_v6 <- FALSE
  is_v4 <- FALSE
  ok <- TRUE

  # WHATWG opaque-path trigger: a non-special scheme whose remainder does not
  # begin `/` (checked on the pre-split remainder, per WHATWG). Opaque paths
  # carry no authority and host is absent. RFC has no opaque/list distinction.
  if (is_whatwg) {
    path_kind <- .whatwg_path_kind(is_special, remainder)
  }

  if (is_whatwg && identical(path_kind, "opaque")) {
    # WHATWG stores an opaque path ALREADY percent-encoded (opaque path state
    # encodes each code point with the C0-control set as it is consumed), so
    # this is parse-time identity, not `path_encoding` presentation: the
    # `pathname` getter returns the encoded spelling. `delimiter_follows` is the
    # `?`/`#` that ended the path, which decides the trailing-space rule.
    path <- .whatwg_opaque_path_encode(rest, delimited)
    authority <- na
  } else if (startsWith(rest, "//")) {
    after <- .bytes_cut(rest, 3L, .Machine$integer.max)
    spos <- .rfc3986_first_index(after, "/")
    if (spos > 0L) {
      authority <- .bytes_cut(after, 1L, spos - 1L)
      path <- .bytes_cut(after, spos, .Machine$integer.max)
    } else {
      authority <- after
      path <- ""
    }
    # P1.2 D-A: the delimiter fact is recorded from the source string
    # (`authority` is non-NA exactly when `//` was seen) and the payload kind is
    # classified from the authority substring, NOT from host emptiness.
    # `foo:///bar` is delimiter-present + payload-empty, and so is the RFC
    # `file:` overlay's `file:///bar` -- the two routes can no longer disagree
    # about the same shape (S1-F5).
    parts <- .split_authority(authority)
    host <- parts$host
    port <- parts$port
    # `.split_authority()` has always computed this -- the WHATWG host-missing
    # rule below reads it -- but the opaque parser used to drop it on the floor,
    # so every general-routed row reported NA credentials while the web
    # route reported them exactly (RURL-ovpguvva). Surfaced RAW here; the
    # username/password split and the WHATWG userinfo encode set are applied
    # downstream in R/parse.R, which is where the file:-overlay exception lives.
    userinfo <- parts$userinfo
    if (is_whatwg) {
      # WHATWG authority validation (ADR 0012 D2; #host-parser / #port-state).
      # A non-null port (content after `:`) must be ASCII digits only and
      # <= 65535; an empty port (`:` then end/`/`/`?`/`#`) is null -> legal.
      # A non-digit (`-`, `+`, letters) or an out-of-range integer is failure.
      # `\A`/`\z`, not `^`/`$`, for the reason recorded at the RFC 3986 grammar
      # transcription above: ICU's `$` matches before a trailing line
      # terminator, so `^[0-9]+$` admitted `80\v`, which `as.numeric()` then
      # coerced to 80 -- a silent STRIP of a code point the WHATWG port state
      # requires to be a failure (RURL-dergzwku). Tab/LF/CR never reach here;
      # step 1 removes them.
      has_port <- !is.na(port) && nzchar(port)
      if (has_port &&
        (!isTRUE(.state_bytes_test(port, .WHATWG_PORT_RE)) ||
          suppressWarnings(as.numeric(port)) > 65535)) {
        ok <- FALSE
      }
      # host-missing (RURL-jxvibxqq). A bare empty host is legal for a
      # non-special scheme (`foo:///bar`), but only when the authority holds
      # NOTHING ELSE. Two spec rules make an empty host a failure, and both key
      # off a DELIMITER being present rather than off the port having content:
      #   * authority state -- "if atSignSeen is true and buffer is the empty
      #     string, host-missing validation error, return failure". So `sc://@/`
      #     and `sc://te@s:t@/` fail: `@` was seen and the host after the LAST
      #     `@` is empty.
      #   * host state -- "if c is U+003A (:) and insideBrackets is false: if
      #     buffer is the empty string, host-missing validation error, return
      #     failure". So `sc://:/` fails on the `:` alone, BEFORE the port is
      #     read -- which is why this tests `!is.na(port)` (a `:` was present)
      #     and not `has_port` (the `:` was followed by digits). That
      #     distinction is the bug: an empty port after an empty host passed.
      # RFC 3986 is untouched: its `reg-name` and `port` are both
      # `*`-quantified, so these are well-formed under the generic syntax.
      if (!nzchar(host) && (!is.na(parts$userinfo) || !is.na(port))) {
        ok <- FALSE
      }
    }
    if (ok && nzchar(host)) {
      hp <- if (is_whatwg) {
        .whatwg_opaque_host_one(host)
      } else {
        .rfc_host_one(host)
      }
      ok <- hp$ok
      host <- hp$host
      is_v6 <- hp$is_v6
      is_v4 <- hp$is_v4
    }
    if (!is_whatwg) {
      rfc_path_form <- .rfc_path_form(TRUE, path)
    }
  } else {
    authority <- na
    path <- rest
    if (!is_whatwg) {
      rfc_path_form <- .rfc_path_form(FALSE, path)
    }
  }

  host_form <- if (is_whatwg) {
    .whatwg_host_form(host, is_v6, is_v4, is_special = is_special)
  } else {
    .rfc_host_form(host, is_v6, is_v4, resolve = TRUE)
  }

  list(
    ok = ok, scheme = scheme, host = host, port = port, path = path,
    query = query, fragment = fragment, path_kind = path_kind,
    rfc_path_form = rfc_path_form, host_kind = .host_kind(host),
    authority_delimiter_present = !is.na(authority),
    authority_payload_kind = .authority_payload_kind(authority),
    query_kind = .presence_kind(query),
    fragment_kind = .presence_kind(fragment), host_form = host_form,
    userinfo = userinfo,
    # WHATWG authority userinfo: splittable at the first ":" into
    # username/password. Distinguished from the RFC 8089 overlay's UNDIVIDED
    # `[ userinfo "@" ]` so the consumer never has to re-derive which parser a
    # row came from (RURL-ovpguvva).
    userinfo_kind = if (is.na(userinfo)) na else "authority"
  )
}

# Vectorized posture opaque/host parser (ADR 0012 Layer 4b). See the column
# contract above. Pure: never runs the web parser, never routes through
# punycode /
# domain.R (ADR 0002).
.parse_opaque_urls_vec <- function(url, url_standard) {
  n <- length(url)
  chr_fields <- c(
    "scheme", "host", "port", "path", "query", "fragment", "path_kind",
    "rfc_path_form", "host_kind", "authority_payload_kind", "query_kind",
    "fragment_kind", "host_form", "userinfo", "userinfo_kind"
  )
  # `authority_delimiter_present` is the one LOGICAL state column (P1.2 D-A.1),
  # so it collects alongside `ok` rather than through the character loop.
  lgl_fields <- c("ok", "authority_delimiter_present")
  if (n == 0L) {
    out <- list()
    for (f in lgl_fields) {
      out[[f]] <- logical(0)
    }
    for (f in chr_fields) {
      out[[f]] <- character(0)
    }
    return(out)
  }
  # The remainder is every byte after the scheme's colon, cut by position, not
  # matched: ICU's `.` stops at VT and FF, so a `.`-based capture failed to
  # decompose any input carrying one (`sc://a<VT>b/` was a parse error rather
  # than a host with a percent-encoded control; RURL-qxpgcwie). Tab/LF/CR are
  # stripped upstream, but VT/FF are not -- WHATWG keeps them and the C0
  # encoder handles them. Bytes throughout (ADR 0019); an NA length cuts to
  # NA, so a row with no scheme carries NA down to the scalar parser.
  scheme_len <- .scheme_prefix_len(url)
  scheme <- .bytes_cut(url, 1L, scheme_len)
  remainder <- .bytes_cut(url, scheme_len + 2L, .Machine$integer.max)
  qf <- .split_query_fragment_vec(remainder)
  rows <- lapply(seq_len(n), function(i) {
    .parse_opaque_url_one(scheme[i], remainder[i], qf$rest[i], qf$query[i],
                          qf$fragment[i], qf$delimited[i], url_standard)
  })
  out <- list()
  for (f in lgl_fields) {
    out[[f]] <- vapply(rows, `[[`, logical(1L), f, USE.NAMES = FALSE)
  }
  for (f in chr_fields) {
    out[[f]] <- vapply(rows, `[[`, character(1L), f, USE.NAMES = FALSE)
  }
  out
}

# RFC 8089 `file:` overlay (ADR 0012 D1 / A.2, RURL-yutinyhb; two-gate model
# RURL-obsweger). A THIN overlay used wherever `file:` is routed off the web
# under the RFC model (`url_standard = "rfc3986"`) -- the
# WHATWG `file:` path (`.parse_whatwg_file_urls_vec`) is a SEPARATE state
# machine and is left verbatim.
#
# RFC 8089 is a SPECIALIZATION of RFC 3986, not a parallel model: its normative
# Section 2 grammar is built from RFC 3986's own productions and is a strict
# SUBSET of them. Its Appendix E/F "nonstandard variations" are the opposite --
# they partly escape the generic envelope (App. F's `drive-letter = ALPHA ":" /
# ALPHA "|"` is not valid RFC 3986: `|` is absent from `pchar`). So acceptance
# is decided by TWO gates, in order:
#
#   Gate 1 -- is the string a valid RFC 3986 URI at all? No -> parse failure.
#     Rejects the backslash separator (App. E.4 states it is "forbidden by both
#     [RFC1738] and [RFC3986]" and offers only a repair heuristic, never a
#     production), the `ALPHA "|"` drive letter, and a literal `[example]` host.
#     Verified against independent implementations: Ruby's URI::RFC3986_Parser
#     rejects all three; Node/WHATWG repairs them (which is the `whatwg`
#     profile's job here, not ours).
#
#   Gate 2 -- does RFC 8089 Section 2 narrow it further? Enforce that narrowing,
#     UNLESS an Appendix F production restores the form AND the result is still
#     RFC 3986-valid.
#       port      -- PARSED and surfaced as a fact. Section 2's
#                    `file-auth = "localhost" / host` has no port and NO
#                    appendix supplies one, but the generic syntax does (see
#                    below).
#       userinfo  -- PARSED and surfaced as a fact. App. E.1/F supply
#                    `file-auth = "localhost" / [ userinfo "@" ] host`, and
#                    `userinfo` is an RFC 3986 production, so it stays inside
#                    the envelope. Reported via `file-userinfo-extension`.
#       query /   -- PARSED. RFC 8089 never mentions either (zero occurrences
#       fragment     in the document), so they are inherited generic RFC 3986
#                    components. For the fragment this is not merely silence:
#                    RFC 3986 Section 3.5 states that fragment semantics "are
#                    independent of the URI scheme and thus cannot be redefined
#                    by scheme specifications" -- RFC 8089 could not have
#                    restricted it. Real usage depends on this (RFC 8118
#                    Section 3 defines `page=`/`nameddest=` fragments for
#                    application/pdf, resolved by MEDIA TYPE exactly as 3986
#                    Section 3.5 describes). Reported via
#                    `file-component-outside-rfc8089`.
#
# No drive-letter or backslash rewriting (those are WHATWG-specific).
#
# A `localhost` authority is reported as itself, on the ordinary reg-name
# seam. RFC 3986 S3.2.2 gives `reg-name` no special names, and RFC 8089 S2's
# `file-auth = "localhost" / host` lists empty, `localhost` and `host` as
# three legal authority FORMS -- it never rewrites one into another. App. B
# makes `file://localhost/p` EQUIVALENT to `file:///p`; equivalence is not
# identical decomposition. ADR 0012 D5 scopes the collapse to the empty host
# to WHATWG, whose `file:` state machine is separate (RURL-zyytztdd).
#
# A port parses and is surfaced as a diagnostic: `rfc3986` is the
# scheme-AGNOSTIC generic syntax, where `port = *DIGIT` and the authority is
# well-formed, so an RFC 8089 narrowing may not gate the parse (ADR 0012,
# owner-ruled: "Scheme-specific restrictions are overlays, not generic parse
# gates"; RURL-uhkofhjf). D5 lists userinfo, port, query and fragment
# TOGETHER, and all four are facts.
#
# The frozen `url_standard = NULL` profile also used this overlay, with
# `localhost` emptied, a port rejected and the RUL-030 ASCII gate off. ADR 0020
# retired that profile (RURL-mbhuhwzk), so the overlay is the `rfc3986` arm's
# alone.
.parse_rfc_file_url_one <- function(scheme, rest, query, fragment) {
  na <- NA_character_
  blank <- list(
    ok = FALSE, scheme = na, host = na, port = na, path = na, query = na,
    fragment = na, userinfo = na, userinfo_kind = na, rfc_path_form = na,
    host_kind = "absent",
    authority_delimiter_present = FALSE, authority_payload_kind = na,
    query_kind = "absent",
    fragment_kind = "absent", host_form = na
  )
  if (is.na(scheme)) {
    return(blank)
  }

  host <- na
  port <- na
  userinfo <- na
  is_v6 <- FALSE
  is_v4 <- FALSE
  if (startsWith(rest, "//")) {
    after <- .bytes_cut(rest, 3L, .Machine$integer.max)
    spos <- .rfc3986_first_index(after, "/")
    if (spos > 0L) {
      authority <- .bytes_cut(after, 1L, spos - 1L)
      path <- .bytes_cut(after, spos, .Machine$integer.max)
    } else {
      authority <- after
      path <- ""
    }
    parts <- .split_authority(authority)
    host <- parts$host
    port <- parts$port
    userinfo <- parts$userinfo
    # Gate 2: RFC 8089 Section 2 admits no port, and no appendix supplies a
    # production for one, but that narrowing does not gate the parse: the port
    # is surfaced as a diagnostic instead (see the header above). The
    # GENERIC production still applies, though -- RFC 3986 sec 3.2.3 is
    # `port = *DIGIT`, so a non-digit port is a grammar failure on this route
    # just as it is on every other, and only the SCHEME-specific narrowing is
    # lifted. `\A`/`\z`, not `^`/`$`: ICU's `$` matches before a trailing line
    # terminator, so `^[0-9]*$` would admit `1\v` (RURL-dergzwku).
    if (!is.na(port) && !isTRUE(.state_bytes_test(port, .RFC3986_PORT_RE))) {
      return(blank)
    }
    # localhost is reported as itself, on the reg-name arm (see the header).
    if (nzchar(host)) {
      hp <- .rfc_host_one(host)
      is_v6 <- hp$is_v6
      is_v4 <- hp$is_v4
      host <- hp$host
    }
    rfc_path_form <- .rfc_path_form(TRUE, path)
  } else {
    authority <- na
    path <- rest
    rfc_path_form <- .rfc_path_form(FALSE, path)
  }

  list(
    ok = TRUE, scheme = scheme, host = host, port = port, path = path,
    query = query, fragment = fragment, userinfo = userinfo,
    # RFC 8089 App. E.1/F give `[ userinfo "@" ]` UNDIVIDED, and warn that a
    # password there is "a serious security exposure". rurl does not
    # manufacture a credentials split the RFC never draws (RURL-ovpguvva).
    userinfo_kind = if (is.na(userinfo)) na else "rfc8089",
    rfc_path_form = rfc_path_form,
    host_kind = .host_kind(host),
    # Same classifiers as the opaque parser, on the same substring: this is
    # WHERE the S1-F5 route disagreement is removed. The overlay used to emit
    # its own two-value authority_kind ("present"/"empty" keyed off payload
    # content), so `file:///bar` reported authority-empty while `foo:///bar`
    # reported authority-present for the identical shape.
    authority_delimiter_present = !is.na(authority),
    authority_payload_kind = .authority_payload_kind(authority),
    query_kind = .presence_kind(query),
    fragment_kind = .presence_kind(fragment),
    host_form = .rfc_host_form(host, is_v6, is_v4, resolve = TRUE)
  )
}

# Vectorized RFC 8089 `file:` overlay (ADR 0012 Layer 4b).
#
# Gate 1 lives HERE rather than in the caller so the overlay is self-contained:
# it carries its own RFC 3986 validity contract wherever it is routed (the
# web and the general acceptance), instead of depending on a caller to have
# applied the generic gate first. Where the caller's gate runs too, that is
# idempotent, not a conflict. Only `url_standard = "rfc3986"` routes here;
# WHATWG `file:` has its own state machine.
.parse_rfc_file_urls_vec <- function(url) {
  n <- length(url)
  chr_fields <- c(
    "scheme", "host", "port", "path", "query", "fragment", "userinfo",
    "userinfo_kind", "rfc_path_form",
    "host_kind", "authority_payload_kind", "query_kind", "fragment_kind",
    "host_form"
  )
  lgl_fields <- c("ok", "authority_delimiter_present")
  if (n == 0L) {
    out <- list()
    for (f in lgl_fields) {
      out[[f]] <- logical(0)
    }
    for (f in chr_fields) {
      out[[f]] <- character(0)
    }
    return(out)
  }
  # The rest is cut by position after the colon, not matched with `.` -- the
  # same ICU VT/FF line-terminator trap the opaque decomposer documents.
  # Bytes throughout (ADR 0019); `file:` is five bytes. A constant byte-mode
  # `grepl()`, its pattern held to `.bytes_check_pattern()` by a test (see
  # `.scheme_prefix_len()`).
  is_file <- !is.na(url) &
    grepl(.FILE_SCHEME_PREFIX_RE, url, perl = TRUE, useBytes = TRUE)
  scheme <- rep(NA_character_, n)
  rest <- rep(NA_character_, n)
  if (any(is_file)) {
    scheme[is_file] <- .bytes_cut(url[is_file], 1L, 4L)
    rest[is_file] <- .bytes_cut(url[is_file], 6L, .Machine$integer.max)
  }
  qf <- .split_query_fragment_vec(rest)
  rows <- lapply(seq_len(n), function(i) {
    .parse_rfc_file_url_one(scheme[i], qf$rest[i], qf$query[i],
                            qf$fragment[i])
  })
  out <- list()
  for (f in lgl_fields) {
    out[[f]] <- vapply(rows, `[[`, logical(1L), f, USE.NAMES = FALSE)
  }
  for (f in chr_fields) {
    out[[f]] <- vapply(rows, `[[`, character(1L), f, USE.NAMES = FALSE)
  }
  # Gate 1: a `file:` string that is not a valid RFC 3986 URI is a parse
  # failure, whatever RFC 8089's appendices tolerate in the wild. A raw
  # non-ASCII code point fails it (RUL-030).
  gate <- .rfc3986_generic_uri_ok(url)$ok
  gate[is.na(gate)] <- FALSE
  out$ok <- out$ok & gate
  out
}

# TRUE where the text starts like a scheme-less `host:port`: text without a
# colon or slash, a colon, digits, and then the end or a "/", "?" or "#", the
# three delimiters that end an authority (RFC 3986 section 3.2; WHATWG URL,
# authority state). Phase 1 (`.prepare_urls_for_parse_vec()`) and the router
# (`.general_parsed_mask()`) both ask here, so they cannot drift.
#
# The rule (#61): under scheme inference `?` and `#` after the port read as `/`
# and the end do. So `localhost:3000?x=1` is host `localhost`, port 3000, and
# `tel:1?x` reads as `tel:1/x` does. The shape says nothing about whether the
# caller infers at all; `scheme_policy = "require"` and `rfc3986` general
# admission read the text before the ":" as the scheme (RUL-014, RUL-038).
#
# The first part must be colon-free. `[^/]+` was greedy across colons, so
# `urn:ietf:rfc:2648` matched as "authority `urn:ietf:rfc`, port 2648" and was
# diverted from the opaque parser to the web route, which rejects `urn:`. Any
# opaque payload ending in `:<digits>` was unparseable, `urn:a:1` and `sc:x:80`
# among them (RURL-jnvtttfm, RURL-uafjkaas).
#
# Byte mode (ADR 0019): the end anchor is `\z`, not ICU's `$`, which also
# matched before a final CR, LF, U+0085 or U+2028 and so read
# `example.com:80<U+2028>` as a port of 80. A port is digits only (RFC 3986
# section 3.2.3; WHATWG port state), so that row is a scheme `example.com` with
# an opaque path, as for any other trailing non-digit. The digit run is
# possessive: a shorter run is followed by a digit, which ends nothing, so it
# matches the same rows, and it does not give a long run back byte by byte,
# which hit PCRE's match limit on ~1e7 digits (RURL-rweowcfz, RURL-atlidhyh).
.host_port_shape_vec <- function(url) {
  hit <- .bytes_detect(url, "\\A[^/:]+:[0-9]++(?:\\z|[/?#])")
  !is.na(hit) & hit
}

# --- General-acceptance routing + parse (ADR 0012 Layer 4b-2, RURL-qbnelzku) --
#
# The ACTIVATION seam that wires the L3a/L3b/L3c/L4a/L4b-1 building blocks into
# the live pipeline. `.general_parsed_mask` decides WHICH rows the `general`
# posture routes OFF the web route to the posture opaque/RFC/file parser;
# `.general_parse_vec` performs that parse and reports the components, the parse
# `ok` verdict (including D1's RFC generic-grammar gate), and the internal state
# kinds. Stage A calls `.general_parse_vec` once per batch of cache misses and
# records the routing and the state kinds in its cached `parse_state`
# (`.pack_parse_state()`, at the end of this file). Stage B reads them back
# from there and never parses, so the two stages cannot disagree.
#
# General admission enables the additional scheme routes. The web policy
# retains its own restrictions on supported schemes.
#
# ROUTING RULE (posture-keyed). A row is general-routed iff it is scheme-bearing
# (`^scheme:`), is NOT a host:port form (`example.com:8080`, which Phase 1
# parses as host:port), and its scheme is NOT one the web route and the
# existing machinery already handle for the posture:
#   - whatwg  : keep the six WHATWG special schemes (http/https/ftp/ws/wss/file)
#               on the web route; route every other (non-special) scheme to
#               the opaque parser. ws/wss stay on the web route and parse as
#               special (L1 default
#               ports 80/443); ftps is non-special under WHATWG and routes here.
#   - rfc3986 : keep http/https/ftp/ftps on the web route (existing host model
#               + path-rootless slice); route file to the RFC 8089 overlay and
#               every other scheme to the RFC generic host parser.
.general_parsed_mask <- function(url, url_standard, scheme_acceptance,
                                 scheme_policy = "infer") {
  n <- length(url)
  if (n == 0L) {
    return(rep(FALSE, n))
  }
  scheme_lc <- .ascii_tolower(.scheme_prefix(url))
  # A row led by U+FEFF has no scheme, under every url_standard, and the
  # byte-mode capture finds none there, so it needs no mask (ADR 0005's guard
  # retired by ADR 0019, RURL-dddxutjf).
  has_scheme <- !is.na(scheme_lc)
  # The host:port carve-out exists for the SCHEME-LESS `example.com:8080` form,
  # which the scheme regex above also matches (a dot is a legal scheme char, so
  # `example.com` reads as a scheme).
  host_port <- .host_port_shape_vec(url)
  # ...and the carve-out does not apply under `rfc3986` AT ALL (RURL-kkuirsnz).
  # It encodes rurl's browser-omnibox affordance -- "a bare `example.com:8080`
  # means host `example.com`, port 8080" -- which is a FIX-UP, not a production
  # in the generic syntax. Under the scheme-AGNOSTIC grammar selector the answer
  # is settled by the grammar and there is nothing to infer: `scheme = ALPHA
  # *( ALPHA / DIGIT / "+" / "-" / "." )` admits dots, so `example.com` IS a
  # scheme, and RFC 3986 sec 3.3 makes `8080/x` a `path-rootless`. The
  # Appendix B referee agrees, for `example.com:8080/x` and
  # `www.php.net:80/index.php?test=1` both.
  #
  # This does NOT touch the Stage-A `looks_like_host_port` flag, which is a
  # different question with a different consumer: under `whatwg` the key/join
  # surface reads it to classify `h.com:80/` as "missing scheme `:80`"
  # (`contracts/key-join-contracts.md`, P3.1 ratification Q8), and it overrides
  # the same lexical ambiguity there deliberately. An `rfc3986` key does not
  # read it (#60).
  if (identical(url_standard, "rfc3986")) {
    host_port <- rep(FALSE, n)
  }
  # ...nor under `whatwg` once `scheme_policy = "require"` has switched scheme
  # inference off (RURL-lxdwuacn, RUL-014). The WHATWG scheme start / scheme
  # states read `ALPHA *( ALPHA / DIGIT / "+" / "-" / "." )` followed by `:` as
  # the scheme with NO exception for a dotted token that looks like a host, so
  # `tel:1234567890` is scheme `tel` + opaque path, and `www.php.net:80/x` is
  # scheme `www.php.net` + opaque path `80/x` -- exactly what the `rfc3986` arm
  # already reports above, because RFC 3986 sec 3.1 has the identical scheme
  # production. The carve-out is the omnibox affordance that `scheme_policy =
  # "infer"` names (ADR 0010), so it survives there.
  if (.is_whatwg(url_standard) && identical(scheme_policy, "require")) {
    host_port <- rep(FALSE, n)
  }

  # RFC-model `file:` leaves the web route on EVERY acceptance posture
  # (RURL-obsweger, Tier 1 of the determinism epic). The external engine's
  # `file:` handling was a BUILD
  # property, not a version property: Windows builds enable drive-letter and
  # `file://host` handling that Unix builds reject, so identical input yields
  # `ok` on Windows and `error` on Linux/macOS. That is a DEREFERENCING concern
  # ("can I open this on this machine") leaking into a PARSE, and a parser's
  # output must not depend on the OS it runs on. Routing these rows to the
  # in-tree RFC 8089 overlay -- which already shipped for `general` -- makes the
  # answer platform-invariant by construction. The `whatwg` profile already had
  # its own in-tree `file:` state machine and is untouched here.
  rfc_file <- has_scheme & !host_port & !.is_whatwg(url_standard) &
    !is.na(scheme_lc) & scheme_lc == "file"
  rfc_file[is.na(rfc_file)] <- FALSE

  web_route_scheme <- if (.is_whatwg(url_standard)) {
    .WHATWG_SPECIAL_SCHEMES
  } else {
    c("http", "https", "ftp", "ftps")
  }
  # Keyed on `url_standard`, NOT on the acceptance posture -- like `rfc_file`
  # above, and for the same reason. Which GRAMMAR a string is read under is
  # `url_standard`'s question; which SCHEMES are admitted is
  # `scheme_acceptance`'s. Gating this on the posture made one selector mean two
  # different grammars: `url_standard = "rfc3986"` reported host `evil.com` for
  # `https:///evil.com` under the default posture and the correct empty
  # authority
  # under `general`. ADR 0007 requires one axis per question, so it is answered
  # here once, for every posture.
  odd_slash <- .rfc_odd_slash_run(url, url_standard, scheme_lc, has_scheme,
                                  host_port, web_route_scheme)
  empty_auth <- .rfc_empty_authority_host(url, url_standard, scheme_lc,
                                          has_scheme, host_port,
                                          web_route_scheme)

  if (!identical(scheme_acceptance, "general")) {
    return(rfc_file | odd_slash | empty_auth)
  }
  gp <- has_scheme & !host_port & !(scheme_lc %in% web_route_scheme)
  gp[is.na(gp)] <- FALSE
  # With inference off, RFC 3986 section 4.2 also admits references
  # without an authority. Network paths have their own policy (ADR 0010).
  relative <- identical(url_standard, "rfc3986") &
    identical(scheme_policy, "require") &
    !is.na(url) & !has_scheme & !startsWith(url, "//")
  gp | rfc_file | odd_slash | empty_auth | relative
}

# RURL-ajikcwkh. The companion to `.rfc_odd_slash_run()` below for the one shape
# it cannot cover: a slash run of EXACTLY 2 whose authority holds no host.
#
#   http://                        authority present + EMPTY, path empty
#   http://?                       ditto, query empty
#   http://#                       ditto, fragment empty
#   http://user@/www.example.com   authority `user@`  -> host empty
#   http://a:b@/www.example.com    authority `a:b@`   -> host empty
#
# RFC 3986 sec 3.2: `authority = [ userinfo "@" ] host [ ":" port ]` and
# `host = IP-literal / IPv4address / reg-name`, where `reg-name = *( ... )` --
# `*`-quantified, so the EMPTY host is a well-formed authority. Appendix B reads
# every row above as authority-present with an empty host, and rurl already
# reports exactly that for the non-special twins (`foo://`,
# `foo://user@/www.example.com`) because those route to the general parser.
#
# These did not, so they hit the web route, which rejects an empty authority
# outright -- `.parse_web_url_one()` returns NULL. That is correct for the model
# the web route implements (a special-scheme authority always has a host) and
# wrong for RFC 3986's generic syntax, so it is the same ROUTING defect as the
# slash-run family and takes the same fix: send the row to the parser that is
# already right.
#
# The slash run is checked as EXACTLY 2 and the host-empty test is lexical,
# because a 2-slash run WITH a host is the ordinary web shape and must keep
# going to the web route untouched. `\A`/`\z`, not `^`/`$`, for the ICU
# trailing-line-terminator reason recorded throughout this file.
#
# This deliberately does NOT answer RURL-mugcdtrv, which asks whether the `web`
# POSTURE should admit such a row. That question is about ADR 0004's host-shape
# gate applied to rows that already parse; this is about rows that never reached
# a parser at all. After this change these 7 behave exactly like their
# already-shipped odd-slash siblings -- record `ok`, `general` posture `ok`,
# `web` posture still rejected -- so the posture question is left open, with
# these rows added to the set it governs rather than decided.
.rfc_empty_authority_host <- function(url, url_standard, scheme_lc, has_scheme,
                                      host_port, web_route_scheme) {
  if (!identical(url_standard, "rfc3986")) {
    return(rep(FALSE, length(url)))
  }
  # Authority = what sits between the `//` and the first `/`, `?` or `#`. It has
  # no host when it is empty, or holds only a userinfo (`...@`) and/or an empty
  # `:port`. Byte mode (ADR 0019): `(?s:.)` is the any-byte that `[\s\S]` was.
  hostless <- .bytes_detect(
    url,
    "\\A[A-Za-z][A-Za-z0-9+.\\-]*://([^/?#@]*@)?(:[0-9]*)?([/?#](?s:.)*)?\\z"
  )
  hostless[is.na(hostless)] <- FALSE
  out <- has_scheme & !host_port & scheme_lc %in% web_route_scheme & hostless
  out[is.na(out)] <- FALSE
  out
}

# RURL-xfbzkico. Under `rfc3986`, a web-route scheme whose post-scheme slash run
# is not EXACTLY 2 has no web-route shape at all, and the web route -- which
# models the special-scheme authority, not RFC 3986's generic syntax -- gets
# none of these right:
#
#   run  RFC 3986 sec 3 hier-part          web route reports
#   1    path-absolute, NO authority       host = first segment AND path = /seg
#   3    "//" empty-authority path-abempty host = first path segment (promotion)
#   >=4  "//" empty-authority path-abempty rejected outright
#
# The 1-slash case is the sharpest: the record claims
# `authority_delimiter_present = FALSE` while reporting a host, and leaves the
# same text in the path -- an internally incoherent record, and a decomposition
# no standard and no other engine produces.
#
# The fix is a ROUTING change rather than a second authority parser, because the
# general (RFC generic) parser already produces the exactly correct answer for
# every one of these shapes -- measured on the non-special twins, which differ
# only in scheme:
#
#   foo:/a           -> authority absent, path /a,          form `absolute`
#   foo:///a/b       -> authority EMPTY,  path /a/b,         form `abempty`
#   foo:////evil.com -> authority EMPTY,  path //evil.com,   form `abempty`
#
# So this routes to code that is already right and already covered, instead of
# teaching the web route a grammar it never modeled. It also fixes
# `rfc_path_form` for free (RURL-clgbpwla): the general route already reports
# `absolute` where the web route said `abempty`.
#
# A 0-slash run is INCLUDED as of RURL-kkuirsnz. `eb8ba1a` deliberately left it
# out -- the shape was nominally owned by the `prep$rfc3986_path_rootless` slice
# (`.rfc3986_path_rootless_vec()`, R/parse-phases.R) and widening it was a
# separate acceptance question. It is answered the same way as the rest of the
# family, and for the same reason: with no `//` there is no authority, RFC 3986
# sec 3.3's `hier-part` is `path-rootless`, and `@` and `:` are both `pchar`, so
# the whole remainder is a PATH.
#
# That slice stays, but it only ever claimed a NARROW subset -- a
# `.SPECIAL_AUTHORITY_SCHEMES` scheme whose first path segment is a DOTTED name
# -- so `http:example.com` worked while `http:@www.example.com`, `http:a:b@h`
# and `http::b@h` were rejected. The general parser is already right about all
# of them, and it is installed AFTER the slice in `.parse_urls_vec()`, so
# widening the routing lets ONE parser answer the whole family instead of a
# regex deciding which rootless paths are allowed to exist. Verified: on every
# shape the slice claims, the general parser returns the identical
# scheme/path/query/fragment.
#
# `whatwg` is untouched -- the mask is gated on `url_standard == "rfc3986"`
# and returns all-FALSE for anything else, so it stays byte-identical by
# construction.
#
# It fires on EVERY acceptance posture, deliberately. Restricting it to
# `scheme_acceptance == "general"` (the first attempt) preserved `web`-posture
# bytes but split one selector across two grammars: `serialize_url(standard =
# "rfc3986")` gave the RFC answer while `safe_parse_urls(url_standard =
# "rfc3986")` still promoted the path segment into the host, and which you got
# depended on an unrelated axis. That is the "behavior changes with the
# settings" failure mode, and it is worse than a characterization diff.
.rfc_odd_slash_run <- function(url, url_standard, scheme_lc, has_scheme,
                               host_port, web_route_scheme) {
  if (!identical(url_standard, "rfc3986")) {
    return(rep(FALSE, length(url)))
  }
  # Byte mode (ADR 0019). The run is ASCII, so its byte count is its length;
  # `nchar(NA, "bytes")` is 2, so a row with no scheme is set back to NA.
  run <- .bytes_capture(url, "\\A[A-Za-z][A-Za-z0-9+.\\-]*+:(/*+)")[, 2L]
  n_slash <- nchar(run, type = "bytes")
  n_slash[is.na(run)] <- NA_integer_
  out <- has_scheme & !host_port & scheme_lc %in% web_route_scheme &
    !is.na(n_slash) & n_slash != 2L
  out[is.na(out)] <- FALSE
  out
}

# Vectorized general-acceptance parse. Returns a columnar list, length-n:
#   general_parsed : the routing mask (`.general_parsed_mask`).
#   ok             : TRUE = successfully parsed AND (under rfc3986) accepted by
#                    D1's generic-URI grammar gate; FALSE otherwise. Only
#                    meaningful where `general_parsed` is TRUE.
#   scheme/host/port/path/query/fragment : decomposed components (raw; the
#                    public NA mapping and `.blank_to_na` are applied by the
#                    caller). host is UTF-8 %-encoded (WHATWG opaque host) or
#                    source-preserving (RFC), never routed through punycode /
#                    domain.R (ADR 0002).
#   path_kind/rfc_path_form/host_kind/authority_delimiter_present/
#   authority_payload_kind/query_kind/fragment_kind/host_form : the internal
#                    state kinds the L3b serializers and the parse-status
#                    promotion consume.
.general_parse_vec <- function(url, url_standard, scheme_acceptance,
                               scheme_policy = "infer") {
  n <- length(url)
  na <- rep(NA_character_, n)
  out <- list(
    general_parsed = rep(FALSE, n), ok = rep(FALSE, n),
    scheme = na, host = na, port = na, path = na, query = na, fragment = na,
    userinfo = na, userinfo_kind = na,
    path_kind = na, rfc_path_form = na, host_kind = rep("absent", n),
    authority_delimiter_present = rep(FALSE, n), authority_payload_kind = na,
    query_kind = rep("absent", n),
    fragment_kind = rep("absent", n), host_form = na
  )
  gp <- .general_parsed_mask(url, url_standard, scheme_acceptance,
                             scheme_policy)
  out$general_parsed <- gp
  if (!any(gp)) {
    return(out)
  }
  is_whatwg <- .is_whatwg(url_standard)
  scheme_lc <- .ascii_tolower(.scheme_prefix(url))

  # D1 RFC generic-grammar gate: a general-routed row under rfc3986 must pass or
  # it is a parse error, a raw non-ASCII code point included (RUL-030).
  gate_ok <- rep(TRUE, n)
  if (identical(url_standard, "rfc3986")) {
    gk <- .rfc3986_uri_reference_ok(url[gp])
    gk[is.na(gk)] <- FALSE
    gate_ok[gp] <- gk
  }

  # file under rfc3986 -> RFC 8089 overlay; everything else -> posture parser.
  # (whatwg `file` is a special scheme and never reaches here -- it stays on the
  # existing WHATWG file state machine.)
  is_file <- gp & !is_whatwg & !is.na(scheme_lc) & scheme_lc == "file"
  # A row whose BYTES are not valid UTF-8 is withheld from the opaque parser.
  # `.parse_opaque_urls_vec()` reaches `substring()` (in the host parsers; its
  # own cuts are in bytes since RURL-yqmoztoj), which THROWS "invalid
  # multibyte string" on such input, so the row escaped as an error CONDITION
  # rather than the `error` verdict it is owed -- measured as 8 THROW rows in
  # the octet sweep's conjunction block (`http://<80>@/p` and friends). They
  # reached the general route for the first time only when RURL-ajikcwkh's
  # hostless 2-slash routing started sending them here; previously they went to
  # the web route, which rejects them without ever decoding them.
  #
  # The test is `validUTF8()` and NOT `gate_ok`, though the generic gate does
  # reject every one of these too. Short-circuiting on the gate was the first
  # attempt and is WRONG: `out$ok & gate_ok` (below) masks the VERDICT, but the
  # email/mailto diagnostics read this parser's component fields WITHOUT
  # consulting `ok`, so skipping the parse blanked them -- 6 failures in
  # test-email-diagnostics.R, and only under `LC_ALL=C`, because whether the
  # gate rejects those rows is itself locale-dependent. `validUTF8()` is a byte
  # test: it answers the same way in every locale, and it is exactly the
  # condition that makes the parser throw rather than a proxy for it.
  #
  # Withholding costs nothing that was available: RFC 3986's grammar is ASCII,
  # so a string that is not even valid UTF-8 has no decomposition to report.
  decodable <- validUTF8(url)
  decodable[is.na(decodable)] <- FALSE
  # No scheme and no authority. Split the whole reference without
  # supplying a host or interpreting the first path segment as one.
  relative <- gp & is.na(scheme_lc) & gate_ok
  if (any(relative)) {
    ref <- .split_query_fragment_vec(url[relative])
    out$path[relative] <- ref$rest
    out$rfc_path_form[relative] <- .rfc_path_form(FALSE, ref$rest)
    out$query[relative] <- ref$query
    out$query_kind[relative] <- .presence_kind(ref$query)
    out$fragment[relative] <- ref$fragment
    out$fragment_kind[relative] <- .presence_kind(ref$fragment)
    out$ok[relative] <- TRUE
  }
  reg <- gp & !is.na(scheme_lc) & !is_file & decodable

  opaque_fields <- c(
    "scheme", "host", "port", "path", "query", "fragment", "path_kind",
    "rfc_path_form", "host_kind", "authority_delimiter_present",
    "authority_payload_kind", "query_kind",
    "fragment_kind", "host_form", "userinfo", "userinfo_kind"
  )
  if (any(reg)) {
    p <- .parse_opaque_urls_vec(url[reg], url_standard)
    for (f in opaque_fields) {
      out[[f]][reg] <- p[[f]]
    }
    out$ok[reg] <- p$ok
  }
  # The RFC 8089 overlay throws on such a row too (`substring()` in
  # `.rfc_host_one()`; its own cuts are in bytes since RURL-yqmoztoj), so it is
  # withheld the same way: the row keeps
  # `ok = FALSE` and the rest of the batch parses (RURL-otrpfhmq).
  is_file <- is_file & decodable
  if (any(is_file)) {
    p <- .parse_rfc_file_urls_vec(url[is_file])
    # Both parsers now supply `userinfo`, but they mean different things by it,
    # and the difference is honored downstream in R/parse.R rather than here:
    # the opaque parser's is a WHATWG authority userinfo (split at the first
    # ":" into username/password), while RFC 8089's App. E.1/F production is
    # `[ userinfo "@" ]` UNDIVIDED -- the appendix warns a password there is
    # "a serious security exposure", so rurl does not manufacture a split the
    # RFC never draws.
    for (f in setdiff(opaque_fields, "path_kind")) {
      out[[f]][is_file] <- p[[f]]
    }
    out$ok[is_file] <- p$ok
  }

  out$ok <- out$ok & gate_ok
  # RUL-036: under rfc3986 a port above 2^31 - 1 is a parse error here as on
  # the web route. RFC 3986 sec 3.2.3 allows any `*DIGIT`, but the `port`
  # column is an R integer: accepting the row reported an `NA` port that
  # `serialize_url()` and `clean_url` then dropped, naming a different URL
  # (ADR 0020 D1). A declared representation limit, not a syntax verdict;
  # `port_overflow` lets the diagnostics name it.
  out$port_overflow <- rep(FALSE, n)
  if (identical(url_standard, "rfc3986")) {
    out$port_overflow <- gp & .port_out_of_integer_range(out$port)
    out$ok <- out$ok & !out$port_overflow
  }
  out
}

# TRUE where `port` is a digit run whose value exceeds `.Machine$integer.max`
# (2147483647), the largest port the `integer` `port` column holds (RUL-036).
# Leading zeros go first and a run longer than ten digits is over outright, so
# only a ten-digit run reaches `as.numeric()`, which holds it exactly. NA, ""
# and non-digit runs are FALSE: they are not this limit.
.port_out_of_integer_range <- function(port) {
  digits <- !is.na(port) & grepl("^[0-9]+$", port)
  out <- rep(FALSE, length(port))
  if (!any(digits)) {
    return(out)
  }
  run <- sub("^0+", "", port[digits])
  len <- nchar(run, type = "bytes")
  over <- len > 10L
  ten <- len == 10L
  over[ten] <- as.numeric(run[ten]) > .Machine$integer.max
  out[digits] <- over
  out
}

# --- The recorded parse state (#32) ------------------------------------------
#
# What the parser that owned a row knew about it and the other Stage A columns
# cannot say, as one short ASCII string per row, cached as the Stage A field
# `parse_state`. `.pack_parse_state()` writes it and `.unpack_parse_state()`
# is its only reader. One string, because every cached field costs a gather
# per warm batch and a cell per entry, and because the string holds a handful
# of distinct values, so a batch of cache entries shares its cells.
#
# Six digits, then the port as spelled where `raw_port` cannot give it back:
#
#   1  general_routed: 1 where the general parser owned the row
#   2  query_kind, 3 fragment_kind: place in `.PRESENCE_KIND`
#   4  the path, place in c(.PATH_KIND, .RFC_PATH_FORM). Each standard has its
#      own path model (ADR 0012 D2), so a row has a `path_kind` under
#      `whatwg` or an `rfc_path_form` under `rfc3986`, and the other is NA.
#   5  host_kind: place in `.HOST_KIND`
#   6  authority_delimiter_present: 1 where a `//` introduced the authority
#   7- the general parser's port where it is not the plain decimal `raw_port`
#      holds: `:` and its digits (`:080`, or `:` alone for an empty port)
#
# NA marks a row that did not parse: it has no state to record.
.PATH_STATE <- c(.PATH_KIND, .RFC_PATH_FORM)

.pack_parse_state <- function(parsed, general_routed, query_kind,
                              fragment_kind, path_state, host_kind,
                              authority_delimiter_present, port, raw_port) {
  code <- 100000L * general_routed +
    10000L * match(query_kind, .PRESENCE_KIND) +
    1000L * match(fragment_kind, .PRESENCE_KIND) +
    100L * match(path_state, .PATH_STATE) +
    10L * match(host_kind, .HOST_KIND) +
    authority_delimiter_present
  codes <- unique(code)
  out <- sprintf("%06d", codes)[match(code, codes)]
  spelled <- which(!is.na(port))
  spelled <- spelled[is.na(raw_port[spelled]) |
                       port[spelled] != sprintf("%d", raw_port[spelled])]
  out[spelled] <- paste0(out[spelled], ":", port[spelled])
  out[!parsed] <- NA_character_
  out
}

# The facts back as columns, one element per element of `state`. A row that
# did not parse is not general-routed and its other facts are NA. `port` is the
# general parser's port string (NA where absent), and NA on every other row,
# whose port is `raw_port`: the web route does not record how it was spelled,
# so a reader that needs `:`, `:80` and `:080` apart there takes the port from
# the source.
.unpack_parse_state <- function(state, raw_port) {
  states <- unique(state)
  at <- match(state, states)
  code <- as.integer(substr(states, 1L, 6L))
  digit <- function(unit) (code %/% unit) %% 10L
  # A place outside the vocabulary reads as NA, never as a shorter column.
  kind <- function(vocabulary, unit) {
    vocabulary[match(digit(unit), seq_along(vocabulary))]
  }
  general_routed <- (!is.na(code) & digit(100000L) == 1L)[at]
  path_state <- kind(.PATH_STATE, 100L)
  is_kind <- path_state %in% .PATH_KIND
  port <- rep(NA_character_, length(state))
  plain <- general_routed & !is.na(raw_port)
  port[plain] <- sprintf("%d", raw_port[plain])
  spelled <- (!is.na(states) & nchar(states, type = "bytes") > 6L)[at]
  port[spelled] <- substring(state[spelled], 8L, .Machine$integer.max)
  list(
    general_routed = general_routed,
    query_kind = kind(.PRESENCE_KIND, 10000L)[at],
    fragment_kind = kind(.PRESENCE_KIND, 1000L)[at],
    path_kind = ifelse(is_kind, path_state, NA_character_)[at],
    rfc_path_form = ifelse(is_kind, NA_character_, path_state)[at],
    host_kind = kind(.HOST_KIND, 10L)[at],
    authority_delimiter_present = (digit(1L) == 1L)[at],
    port = port
  )
}

# --- Row facts (#39) ---------------------------------------------------------

# What the parser knew about each row that decides which options may touch it,
# derived once from Stage A's columns `a` and read by everything Stage B
# builds. `web_ok` marks the rows that parsed. Nothing here is a rendered
# value, and no presentation option is read: two calls that differ only in
# those get the same facts. GLOSSARY.md defines the term.
#
# Eligibility is a fact about the PARSED scheme (RURL-uxkksgtu): the scheme
# `protocol_handling` presents only reaches clean_url. Web acceptance restricts
# nothing, so there every mask is TRUE and every path is a list.
#
# Returns a list of length-n columns, plus `state`:
#   - route: which part of the engine renders the row. "web": the web parser's
#     rows, and under web acceptance every row. "general": the rows the general
#     router's own parser read (ADR 0012 Layer 4b-2). "reference": the general
#     rows without a scheme, which are unresolved RFC 3986 relative references
#     (section 4.2); `//h.com/a` is not one, since the web parser reads it. A
#     row that did not parse is "web", where nothing can be built from it.
#   - path_kind: `.PATH_KIND`, the general parser's own for the rows it read,
#     else read off the scheme and the path.
#   - host_kind: `.HOST_KIND`, from the same two sources.
#   - path_eligible, host_transform_eligible, semantic_transform_eligible: the
#     masks of `.stage_b_eligibility()` (ADR 0012 D2). Index-page and
#     trailing-slash handling follow the last one.
#   - rfc_file_bare: an `rfc3986` `file:` row under web acceptance written
#     without `//` (`file:/p`). The host is NA only then: `file:///p` has the
#     empty one (RFC 3986 section 3.2.2).
#   - rfc_file_local: the bare rows whose path is absolute, the only bare shape
#     RFC 8089 section 2 admits (#37).
#   - state: `.unpack_parse_state()` of the rows (#32), or NULL under web
#     acceptance, which has no general rows.
.row_facts_vec <- function(a, web_ok, opts) {
  if (!identical(opts$scheme_acceptance, "general")) {
    return(.row_facts_web(a, web_ok, opts))
  }
  state <- .unpack_parse_state(a$parse_state, a$raw_port)
  general <- state$general_routed & web_ok
  route <- rep("web", length(web_ok))
  route[general] <- ifelse(
    is.na(a$raw_scheme[general]), "reference", "general"
  )

  scheme_lc <- .ascii_tolower(a$raw_scheme)
  is_special <- !is.na(scheme_lc) & scheme_lc %in% .WHATWG_SPECIAL_SCHEMES
  path_kind <- .whatwg_path_kind(is_special, a$raw_path)
  host_kind <- .host_kind(a$final_host)
  if (any(general)) {
    path_kind[general] <- state$path_kind[general]
    # The RFC posture has no opaque path, so the state records no kind there.
    path_kind[general & is.na(path_kind)] <- "list"
    host_kind[general] <- state$host_kind[general]
  }
  none <- rep(FALSE, length(web_ok))
  c(
    list(route = route, path_kind = path_kind, host_kind = host_kind),
    .stage_b_eligibility(
      "general", a$raw_scheme, opts$url_standard,
      path_kind = path_kind, host_kind = host_kind, is_ip_host = a$is_ip_host
    ),
    list(rfc_file_bare = none, rfc_file_local = none, state = state)
  )
}

# The facts under web acceptance; see `.row_facts_vec()`.
.row_facts_web <- function(a, web_ok, opts) {
  n <- length(web_ok)
  bare <- rep(FALSE, n)
  if (identical(opts$url_standard, "rfc3986")) {
    bare <- web_ok & !is.na(a$raw_scheme) & is.na(a$final_host) &
      .ascii_tolower(a$raw_scheme) == "file"
  }
  path_kind <- rep("list", n)
  host_kind <- .host_kind(a$final_host)
  c(
    list(route = rep("web", n), path_kind = path_kind, host_kind = host_kind),
    .stage_b_eligibility(
      "web", a$raw_scheme, opts$url_standard, path_kind, host_kind, a$is_ip_host
    ),
    list(
      rfc_file_bare = bare,
      rfc_file_local = bare & !is.na(a$raw_path) & startsWith(a$raw_path, "/"),
      state = NULL
    )
  )
}
