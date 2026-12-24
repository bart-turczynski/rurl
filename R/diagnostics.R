# Diagnostics + host_type infrastructure for the url_standard selector
# (RURL-csdrxdoj, epic RURL-eqzkkohm; PRD §6.2, §6.3, §7).
#
# This file ships the *plumbing* and the (initially empty) companion-helper
# surface. The host model (RURL-luwvkwhd) and the two path profiles
# (RURL-gjltzwmp / RURL-bbmuehsx) fill the single emit seam
# (.derive_url_metadata_vec) with the actual host_type classification and
# diagnostic tokens; they must emit INTO this accumulator, not invent their own
# shape.
#
# Design decision (PRD §6.3, resolves Open Question 1): metadata is surfaced
# through COMPANION HELPERS -- get_host_type() and get_url_diagnostics() -- and
# is deliberately NOT added as columns on safe_parse_urls() or fields on the
# safe_parse_url() list, so those functions' output shapes stay fixed whatever
# the selector says (ADR 0006). A `url_standard = NULL` is read as "whatwg"
# before it gets here (ADR 0020 D4), so this path always runs under a named
# standard.

# --- Vocabulary (single source of truth) -------------------------------------

# The v1 diagnostics vocabulary (PRD §7). These names are AUTHORITATIVE and
# supersede the provisional research-doc drafts (`non-decimal-ipv4`,
# `ambiguous-octet`, `decoded-reserved`). Downstream consumers (pagerankr,
# sitemapr, semantic) gate on these tokens. The host tickets emit the `ipv4-*`
# and `ipv6-*` tokens; the path tickets emit `encoded-dot-segment` /
# `encoded-reserved-path-byte`. `.diag_add()` rejects any token not listed here.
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
  "explicit-default-port",
  "non-default-port",
  # A failed row's reason, not a fact about a parsed one: under rfc3986 a port
  # above 2147483647, which the `integer` `port` column cannot hold (RUL-036).
  "port-out-of-integer-range",
  "invalid-reverse-solidus",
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
# these per URL once the host model (RURL-luwvkwhd) lands; T2 leaves it NA.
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
  mask[is.na(mask)] <- FALSE
  if (any(mask)) {
    diag[mask] <- lapply(diag[mask], c, token)
  }
  diag
}

# The twin of each URL whose authority port is a digit run above 2147483647,
# with that port written `0`; NA for every other URL (RUL-036). The authority
# follows `//` (or starts the input for a bare host under inference).
# Its userinfo ends at the one "@"
# rfc3986 admits, and its host is a bracketed IP literal or a run with no ":".
# Read in bytes (ADR 0019). `port-out-of-integer-range` fires where the twin
# parses, so the token names the port only when the port alone failed the row.
.port_overflow_twin <- function(url, bare = FALSE) {
  out <- rep(NA_character_, length(url))
  prefix <- if (bare) "" else "(?:[A-Za-z][A-Za-z0-9+.-]*:)?//"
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

# --- Emit seam ---------------------------------------------------------------

# THE seam the host + path tickets fill in. Given the Stage-A parse columns `a`
# (option-independent host/path core), the validated `opts` (carrying the
# selected `opts$url_standard`), and the row count `n`, derive:
#   - host_type: one .HOST_TYPES token per row (or NA).
#   - diagnostics: a .diag_new(n) accumulator, tokens pushed via .diag_add().
#
# T2 ships it empty: NA host_type and no diagnostics for every row. Later
# tickets add their emit rules in the marked blocks below WITHOUT changing the
# return shape.
.derive_url_metadata_vec <- function(a, opts, n, url = NULL) {
  host_type <- rep(NA_character_, n)
  diag <- .diag_new(n)
  null_row <- attr(a, "null_row")
  if (is.null(null_row)) {
    null_row <- rep(FALSE, n)
  }
  live <- !null_row

  # --- authority presence (RURL-cjxdaqym) -------------------------------------
  # The host-shape and credentials facts below describe a URL AUTHORITY, so
  # they fire only on a row whose parse produced one. Read off the general
  # parser's own `host_kind`: "absent" exactly where no authority was parsed,
  # i.e. a WHATWG opaque path (URL Standard, basic URL parser, "opaque path
  # state") or an RFC 3986 path-rootless / path-absolute hier-part (RFC 3986
  # section 3). A web-route row counts as having one here, but a WHATWG
  # special-scheme row such as `file:u@1.2.3.999` can still parse no host, so
  # the host-shape facts below also require a parsed host. The same pure
  # re-parse feeds the Layer 5 block.
  general <- identical(opts$scheme_acceptance, "general")
  gen_b <- NULL
  gp <- rep(FALSE, n)
  if (general && !is.null(url)) {
    # It reads the string Stage A's general route reads
    # (.general_route_input_vec()), not the raw input: under rfc3986 with
    # scheme_relative_handling = "keep" (the only handling these callers
    # pass) that string gives a `//` row the `http:` stand-in (RURL-ozpxupgq),
    # so the raw one disagreed with Stage A about which `//` rows are
    # general-routed (RURL-cwzickqy).
    gen_b <- .general_parse_vec(.general_route_input_vec(url, opts),
                                opts$url_standard, opts$scheme_acceptance,
                                opts$scheme_policy)
    gp <- gen_b$general_parsed & live
  }
  has_authority <- live
  if (any(gp)) {
    has_authority[gp] <- gen_b$host_kind[gp] != "absent"
  }

  # --- host model (RURL-luwvkwhd, PRD §6.2) ----------------------------------
  # host_type is an (host, url_standard) function. Read the POST-model Stage-A
  # host/IP flag (a$final_host / a$is_ip_host: RFC reg-name vs WHATWG-coerced
  # IPv4) and the PSL registrable domain (a$domain_ascii). Null/error rows keep
  # host_type = NA.
  final_host <- a$final_host
  host_missing <- is.na(final_host) | !nzchar(final_host)
  host_type[live & host_missing] <- "missing"

  is_ip <- a$is_ip_host & !is.na(a$is_ip_host)
  # A bracketed IPvFuture literal is an IP host (`.detect_ip_host_vec()`) but
  # neither address family, whatever its tail holds (`[v1.fe80::1]` has
  # colons): classify it first (RURL-zniwbsdh).
  is_ipvf <- is_ip & !host_missing &
    .state_bytes_test(final_host, .RFC3986_BRACKET_IPVFUTURE_RE)
  host_type[live & is_ipvf] <- "ipvfuture"
  is_addr <- is_ip & !is_ipvf
  host_has_colon <- .bytes_detect(final_host, ":", fixed = TRUE)
  host_has_colon[is.na(host_has_colon)] <- FALSE
  host_type[live & !host_missing & is_addr & host_has_colon] <- "ipv6"
  host_type[live & !host_missing & is_addr & !host_has_colon] <- "ipv4"

  has_domain <- !is.na(a$domain_ascii) & nzchar(a$domain_ascii)
  non_ip <- live & !host_missing & !is_ip
  host_type[non_ip & has_domain] <- "domain"
  host_type[non_ip & !has_domain] <- "reg-name"

  # ipv4-* diagnostics keyed to the ORIGINAL host SHAPE, in BOTH modes ("facts
  # not policy"): a numeric-looking reg-name under RFC carries the same tokens
  # it would under WHATWG. Suppressed on null rows (a WHATWG-fatal numeric host
  # is an error, so it reports no diagnostics) and on rows with no authority
  # or no parsed host, where `input_host` is Phase 1's guess at a host inside
  # a path (`file:u@1.2.3.999` under whatwg: the host is NA, the path
  # `/u@1.2.3.999`).
  input_host <- a$input_host
  if (is.null(input_host)) {
    input_host <- rep(NA_character_, n)
  }
  diag <- .add_ipv4_host_diagnostics(
    diag, input_host, has_authority & !host_missing
  )

  # ipv6-* diagnostics (RURL-dxwsksor), keyed to the IPv6 literal AS WRITTEN,
  # identically in both modes like the ipv4-* family above. Only rows the host
  # model classified as IPv6 qualify: a zone ID is a parse failure under both
  # standards, and an IPvFuture literal is never an IPv6 host.
  diag <- .ipv6_host_diagnostics(
    diag, input_host, has_authority & host_type == "ipv6"
  )

  # --- path diagnostics (RURL-gjltzwmp / RURL-bbmuehsx, PRD §6.1, §7) ---------
  # Emit `encoded-dot-segment` when an encoded-dot segment is recognized/removed
  # and `encoded-reserved-path-byte` when the clean path preserves an encoded
  # reserved byte (%2F / %3F / %23). Both v1 profiles ALWAYS resolve dot
  # segments and NEVER decode reserved bytes (PRD §6.1), so -- like the ipv4-*
  # host tokens above -- these are shape facts keyed to the raw path alone,
  # fired identically in RFC and WHATWG mode (PRD "path-diagnostic triggers"
  # note), independent of which profile's transform actually performed the
  # removal.
  raw_path <- a$raw_path
  if (is.null(raw_path)) {
    raw_path <- rep(NA_character_, n)
  }
  has_path <- live & !is.na(raw_path)

  # Byte mode (ADR 0019). The hex digit's case is spelled as a class: the
  # wrappers refuse `(?i)`, and no non-ASCII code point folds to `e` or `f`,
  # so ICU's caseless match found the same rows. The end anchor is `\z`: a
  # segment that ends in U+2028 or CR is not `%2e` (WHATWG URL, "single-dot
  # URL path segment"), where ICU's `$` matched before such a final
  # terminator.
  has_reserved_byte <- has_path &
    .bytes_detect(raw_path, "%(?:2[Ff]|3[Ff]|23)")
  diag <- .diag_add(diag, has_reserved_byte, "encoded-reserved-path-byte")

  has_encoded_dot <- has_path &
    .bytes_detect(
      raw_path,
      "(?:\\A|/)(?:%2[Ee]|\\.%2[Ee]|%2[Ee]\\.|%2[Ee]%2[Ee])(?:/|\\z)"
    )
  diag <- .diag_add(diag, has_encoded_dot, "encoded-dot-segment")

  # --- port diagnostics (RURL-qdlvldts, PRD v2 D1, §5.3) ---------------------
  # `explicit-default-port` / `non-default-port` are facts about the raw
  # (unfiltered) port versus the resolved scheme's WHATWG default port table
  # (.SCHEME_DEFAULT_PORTS) -- fired in BOTH standard modes (facts not policy,
  # the same pattern as the ipv4-* host tokens above), independent of the
  # standalone `port_handling` presentation knob. A scheme with no defined
  # default (ftps, or an absent/rejected scheme) can never match, so any port
  # present on it always registers as `non-default-port`.
  raw_port <- a$raw_port
  if (is.null(raw_port)) {
    raw_port <- rep(NA_integer_, n)
  }
  final_scheme <- a$final_scheme
  if (is.null(final_scheme)) {
    final_scheme <- rep(NA_character_, n)
  }
  has_port <- live & !is.na(raw_port)
  default_port <- .scheme_default_port_vec(final_scheme)
  is_default_port <- has_port & !is.na(default_port) & raw_port == default_port
  diag <- .diag_add(diag, is_default_port, "explicit-default-port")
  diag <- .diag_add(diag, has_port & !is_default_port, "non-default-port")

  # --- backslash diagnostics (RURL-ledntyab, PRD v2 D2, §5.2) ----------------
  # `invalid-reverse-solidus` fires exactly where Phase 1's WHATWG recognizer
  # (.rewrite_whatwg_backslashes_vec) actually reinterpreted a literal "\" as a
  # "/" -- never merely because a backslash is present, and never under
  # rfc3986 / no selector / a non-special scheme (ftps), where backslash stays
  # inert and the flag is always FALSE.
  backslash_rewritten <- a$backslash_rewritten
  if (is.null(backslash_rewritten)) {
    backslash_rewritten <- rep(FALSE, n)
  }
  diag <- .diag_add(
    diag, live & backslash_rewritten, "invalid-reverse-solidus"
  )

  # --- step-1 strip diagnostics (RURL-tyetpjym, RURL-yvxpanix) ---------------
  # Phase 1's WHATWG step-1 stripper (.strip_whatwg_control_chars_vec) performs
  # two distinct mutations, each surfaced as its OWN fact (ADR 0006) rather than
  # silently stripping, and a row can carry both. Both are always FALSE under
  # rfc3986 / no selector (that profile has no strip step -- it rejects control
  # bytes and percent-encodes a trailing space instead).
  #
  # `control-char-stripped` fires exactly where step 1's SECOND half removed an
  # ASCII tab/LF/CR from anywhere in the input. Note a LEADING or TRAILING
  # tab/LF/CR is removed by the first half instead, so it reports as
  # `leading-trailing-stripped`.
  control_char_stripped <- a$control_char_stripped
  if (is.null(control_char_stripped)) {
    control_char_stripped <- rep(FALSE, n)
  }
  diag <- .diag_add(
    diag, live & control_char_stripped, "control-char-stripped"
  )

  # `leading-trailing-stripped` fires exactly where step 1's FIRST half removed
  # a leading and/or trailing run of C0-control-or-SPACE (U+0000..U+0020).
  leading_trailing_stripped <- a$leading_trailing_stripped
  if (is.null(leading_trailing_stripped)) {
    leading_trailing_stripped <- rep(FALSE, n)
  }
  diag <- .diag_add(
    diag, live & leading_trailing_stripped, "leading-trailing-stripped"
  )

  # --- host-charset diagnostic (RURL-dxwxeamq, ADR 0009 -> ADR 0013) ---------
  # `host-charset-shimmed` fires exactly where a WHATWG parse produced a host
  # carrying a code point the web-route parser's own set rejects but WHATWG
  # keeps (! " $ & ' ( ) * + , ; = ` { }) -- surfacing the accepted WHATWG
  # boundary as a FACT (ADR 0006). Always FALSE under rfc3986 / no selector;
  # RFC 3986 sub-delim acceptance is standards conformance, not this WHATWG
  # diagnostic.
  #
  # The Phase-1 shim it is named after is GONE (ADR 0013) and the token is a
  # fossil, kept because renaming a shipped diagnostic is a public-surface
  # change. Nothing else moved: the flag always described the RESULTING HOST
  # rather than the layer that admitted it, so it is now read straight off the
  # parsed host in ._parse_stage_a_vec() and still covers both spellings.
  host_charset_shimmed <- a$host_charset_shimmed
  if (is.null(host_charset_shimmed)) {
    host_charset_shimmed <- rep(FALSE, n)
  }
  diag <- .diag_add(
    diag, live & host_charset_shimmed, "host-charset-shimmed"
  )

  # --- DNS-length / UTS-46 diagnostics (RURL-vowqpmdg, T5 design lock) -------
  # Delegates to punycoder::host_normalize() via the .punycoder_host_probe()
  # seam (domain.R) for 3 of the 6 facts, plus 2 rurl-owned structural
  # detectors (empty-label, length subtyping) and a per-label ACE check (the
  # relaxed call on each `xn--` label alone); see that seam's header comment
  # for the full design. Facts, not policy (same pattern as every other block
  # above): fired identically in BOTH standard modes, keyed to host SHAPE
  # alone. Probed against `final_host` (the resolved, pre-Stage-B host
  # spelling -- host_normalize() accepts either Unicode or ASCII/punycode
  # input and reads the same case-preserving spelling verbatim; confirmed
  # empirically for an IDN host at this point in the pipeline). IP literals
  # are excluded from the probe: `use_std3` flags a bracketed IPv6 literal's
  # "[", "]", ":" as violations (verified empirically), which would
  # misclassify every IPv6 host as a STD3 violation, and DNS-length/UTS-46
  # rules are meaningless for an IP literal in the first place.
  probe_host <- final_host
  probe_host[!(has_authority & !host_missing & !is_ip)] <- NA_character_
  host_probe <- .punycoder_host_probe(probe_host)
  diag <- .diag_add(diag, host_probe$label_too_long, "domain-label-too-long")
  diag <- .diag_add(diag, host_probe$name_too_long, "domain-name-too-long")
  diag <- .diag_add(diag, host_probe$empty_label, "domain-empty-label")
  diag <- .diag_add(
    diag, host_probe$hyphen_violation, "domain-hyphen-violation"
  )
  diag <- .diag_add(diag, host_probe$std3_violation, "domain-std3-violation")
  # Same host-shape keying as its family, so both standards (ruling RUL-023):
  # an invalid ACE label parses under whatwg (the domain parser runs with
  # beStrict = false) exactly as it does as an rfc3986 reg-name.
  diag <- .diag_add(
    diag, host_probe$invalid_ace_label, "domain-invalid-ace-label"
  )

  # --- Layer 5 SELECTED diagnostics (ADR 0012 D5 + Layer 5, RURL-izsouyxs) ---
  # SELECTED facts, never a conformance oracle: absence of any token below does
  # NOT imply the URL conforms to its scheme's RFC or to WHATWG (D5). Reached
  # only through PURE RE-CALLS (.general_parse_vec / .rfc3986_generic_uri_ok /
  # .stage_b_eligibility), the codebase's established Stage-B pattern; Stage A
  # stays cacheable.
  is_whatwg <- .is_whatwg(opts$url_standard)
  is_rfc <- identical(opts$url_standard, "rfc3986")

  # WHATWG-GENERIC validation-error facts (invalid-credentials / invalid-URL-
  # unit) gate on the INTERPRETING standard, not the acceptance axis (ADR 0012
  # D5, RURL-sgjzbqzk). They are route-independent -- credentials in a parsed
  # authority; a malformed `%`-escape or a non-URL code point -- so they fire
  # whenever url_standard is WHATWG under either acceptance. Credentials
  # are an authority's userinfo, so they count only where the parse produced
  # an authority (`has_authority` above): the web route's special schemes and
  # a non-special `//` authority. A row with no authority has no username or
  # password (WHATWG opaque path; RFC 3986 section 3; RURL-cjxdaqym). All
  # OTHER Layer 5 facts stay general-gated below: they are parse-structural or
  # ride the general parser (ws/wss are only admissible under general
  # acceptance at all).
  has_userinfo <- has_authority &
    (!is.na(a$raw_user) | !is.na(a$raw_password))
  if (is_whatwg && !is.null(url)) {
    # `invalid-credentials` (WHATWG, verbatim): raised for ANY credentials in a
    # URL -- not specifically the multiple-`@` case (ADR 0012 D5 / A.1).
    diag <- .diag_add(diag, live & has_userinfo, "invalid-credentials")

    # `invalid-URL-unit` (WHATWG, verbatim): the SINGLE error name covering BOTH
    # a malformed `%`-escape AND a non-URL code point. Deliberately BOUNDED (a
    # selected fact, not a full WHATWG validation engine): a `%` not followed by
    # two hex digits, or a clearly non-URL ASCII code point (space " < > ` { }
    # | ^). Backslash and C0 controls are excluded -- they are surfaced by
    # `invalid-reverse-solidus` / `control-char-stripped` /
    # `leading-trailing-stripped`.
    # Byte mode (ADR 0019); PCRE has no `\u` escape, so U+0060 is a literal.
    malformed_pct <- .bytes_detect(url, "%(?![0-9A-Fa-f]{2})")
    non_url_cp <- .bytes_detect(url, "[ \"<>`{}|^]")
    bad_unit <- malformed_pct | non_url_cp
    bad_unit[is.na(bad_unit)] <- FALSE
    diag <- .diag_add(diag, live & bad_unit, "invalid-URL-unit")
  }

  # `unicode-outside-rfc3986-uri`: REPURPOSED by RUL-030 (owner ruling
  # 2026-10-12) from a tolerance flag on an accepted row into the REJECTION
  # REASON of a failed one. Under `rfc3986` a directly-written non-ASCII code
  # point is a parse error (RFC 3986 sections 2, 2.5, 3.2.2), so the row is
  # null and every other token above is suppressed; this one names why, on
  # both acceptance routes. With `port-out-of-integer-range` below, it is one
  # of the two tokens that fire on a failed row.
  # The name is kept because callers already match on it. The gate returns
  # `$diagnostic` for every decodable row carrying non-ASCII; keyed to the
  # failure so it never contradicts `parse_status`.
  #
  # Its advice is "percent-encode it as UTF-8", so it fires only where that
  # advice holds: the row's twin, each octet >= 0x80 written as its `%XX`
  # triplet (RFC 3986 section 2.5), must parse under the same options. A row
  # that fails for another reason as well -- before the grammar gate (a D1
  # not-host-like input under inference, a scheme the `web`
  # acceptance refuses) or in its ASCII grammar -- has a failing twin and
  # carries no token, since naming the non-ASCII alone would misstate why it
  # failed. The twins are parsed only for those candidate rows.
  if (is_rfc && !is.null(url)) {
    g <- .rfc3986_generic_uri_ok(url)
    cand <- which(!live & !is.na(g$diagnostic))
    if (length(cand) > 0L) {
      twin <- vapply(url[cand], .web_escape_high_bytes, character(1),
                     USE.NAMES = FALSE)
      twin_null <- attr(._parse_stage_a_vec(twin, opts), "null_row")
      if (is.null(twin_null)) {
        twin_null <- rep(FALSE, length(cand))
      }
      rescued <- logical(n)
      rescued[cand[!twin_null]] <- TRUE
      diag <- .diag_add(diag, rescued, "unicode-outside-rfc3986-uri")
    }

    # `port-out-of-integer-range` (RUL-036): the second token on a failed
    # row. RFC 3986 sec 3.2.3 allows any `*DIGIT` port, but the `port` column
    # is an R integer, so a port above 2147483647 is a parse error on every
    # rfc3986 route: a declared representation limit, not a syntax verdict,
    # which is why the row says so. Keyed like the token above: it fires only
    # where the port alone failed the row, i.e. the twin with that port
    # written `0` parses under the same options.
    # Look for the port on the authority the web parser actually saw.
    # A scheme-shaped host:port on the RFC general route is a URI with
    # a rootless path instead (RUL-014).
    twin <- .port_overflow_twin(url)
    if (identical(opts$scheme_policy, "infer")) {
      inferred <- !a$is_scheme_relative &
        (!a$looks_like_protocol | a$looks_like_host_port) & !is.na(url)
      if (general) {
        inferred <- inferred & !gen_b$general_parsed
      }
      # Keep the twin bare so it must pass the same host-shape check.
      twin[inferred] <- .port_overflow_twin(url[inferred], bare = TRUE)
    }
    cand <- which(!live & !is.na(twin))
    if (length(cand) > 0L) {
      twin_null <- attr(._parse_stage_a_vec(twin[cand], opts), "null_row")
      if (is.null(twin_null)) {
        twin_null <- rep(FALSE, length(cand))
      }
      limited <- logical(n)
      limited[cand[!twin_null]] <- TRUE
      diag <- .diag_add(diag, limited, "port-out-of-integer-range")
    }
  }

  if (general && !is.null(url)) {
    scheme_lc <- .ascii_tolower(a$final_scheme)

    # `transform-skipped-ineligible-scheme`: mirror ._parse_stage_b_vec's
    # eligibility computation exactly -- re-run the pure general parser to
    # recover the state kinds, build the path/host-kind proxies the classifier
    # needs, then read `!semantic_transform_eligible` (the non-HTTP(S) rows a
    # global SEO transform would skip under general acceptance, ADR 0012 D2).
    # `gen_b` / `gp` are that re-parse, run once above for `has_authority`.
    is_special_row <- !is.na(scheme_lc) & scheme_lc %in% .WHATWG_SPECIAL_SCHEMES
    pk <- .whatwg_path_kind(is_special_row, a$raw_path)
    hk <- .host_kind(a$final_host)
    if (any(gp)) {
      pk[gp] <- gen_b$path_kind[gp]
      pk[gp & is.na(pk)] <- "list"
      hk[gp] <- gen_b$host_kind[gp]
    }
    elig <- .stage_b_eligibility(
      "general", a$final_scheme, opts$url_standard,
      path_kind = pk, host_kind = hk, is_ip_host = is_ip
    )
    diag <- .diag_add(
      diag, live & !elig$semantic_transform_eligible,
      "transform-skipped-ineligible-scheme"
    )

    if (is_whatwg) {
      # ws/wss (RFC 6455 forbids both a fragment AND userinfo) -- TWO separate
      # facts. ws/wss parse via the SPECIAL-scheme web route under whatwg
      # (they are in .WHATWG_SPECIAL_SCHEMES), NOT via .general_parse_vec, so
      # read fragment/userinfo from the Stage-A columns for that route.
      is_ws <- !is.na(scheme_lc) & scheme_lc %in% c("ws", "wss")
      diag <- .diag_add(
        diag, live & is_ws & !is.na(a$raw_fragment), "ws-fragment-forbidden"
      )
      diag <- .diag_add(
        diag, live & is_ws & has_userinfo, "ws-userinfo-forbidden"
      )
    }

    # Per-scheme facts on the general-routed opaque/RFC rows (`gp`). mailto/tel/
    # data route to the general parser under BOTH postures; `file` routes there
    # only under rfc3986 (whatwg `file` is a special scheme on the web
    # route), so the file facts are rfc-only.
    gs <- .ascii_tolower(gen_b$scheme)
    # `mailto`: fragment present (RFC 6068 section 2 SHOULD NOT).
    diag <- .diag_add(
      diag, gp & gs == "mailto" & !is.na(gen_b$fragment),
      "mailto-fragment-discouraged"
    )
    # `data`: missing the mandatory comma (RFC 2397).
    data_has_comma <- !is.na(gen_b$path) &
      .bytes_detect(gen_b$path, ",", fixed = TRUE)
    diag <- .diag_add(
      diag, gp & gs == "data" & !data_has_comma, "data-missing-comma"
    )
    # `tel`: a LOCAL number (no leading "+") missing the required
    # `;phone-context=` parameter (RFC 3966; parameter name case-insensitive).
    # Byte mode with each letter spelled as an ASCII class (ADR 0019). No
    # non-ASCII code point folds to a letter of the name or to a run of them,
    # so ICU's caseless match found the same rows.
    tel_num <- gen_b$path
    tel_global <- !is.na(tel_num) & startsWith(tel_num, "+")
    tel_ctx <- !is.na(tel_num) & .bytes_detect(
      tel_num, ";[Pp][Hh][Oo][Nn][Ee]-[Cc][Oo][Nn][Tt][Ee][Xx][Tt]="
    )
    diag <- .diag_add(
      diag, gp & gs == "tel" & !tel_global & !tel_ctx,
      "tel-missing-phone-context"
    )
    # `file` under rfc-syntax (RURL-obsweger two-gate model): a non-absolute
    # path; userinfo present via App. E.1/F's non-normative production; or a
    # port/query/fragment, which RFC 8089 never mentions and which are therefore
    # inherited generic RFC 3986 components.
    #
    # `port` joined this set with RURL-uhkofhjf. It used to be a parse failure
    # under Gate 2, so no `ok` row could carry one -- which made it the lone
    # exception among ADR 0012 D5's four items, three of which were already
    # facts. It is grouped with query/fragment rather than given a diagnostic of
    # its own because D5 lists the four together and RFC 8089 mentions a port
    # exactly as often as it mentions a query: never.
    if (is_rfc) {
      is_file <- gp & gs == "file"
      diag <- .diag_add(
        diag,
        is_file & gen_b$rfc_path_form %in% c("rootless", "empty"),
        "file-non-absolute-path"
      )
      diag <- .diag_add(
        diag, is_file & !is.na(gen_b$userinfo), "file-userinfo-extension"
      )
      outside_8089 <- !is.na(gen_b$query) | !is.na(gen_b$fragment) |
        !is.na(gen_b$port)
      diag <- .diag_add(
        diag, is_file & outside_8089, "file-component-outside-rfc8089"
      )
    }
  }

  list(host_type = host_type, diagnostics = diag)
}

# --- IPv4 host shape diagnostics ---------------------------------------------

# ipv4-ish host token: dot-separated groups, each all-decimal or 0x-hex. Matches
# the Phase-1 classifier's own `ipv4ish` test, so the diagnostics are keyed to
# exactly the tokens the host model treats as IPv4 attempts. WHATWG treats a
# bare `0x` prefix as zero after stripping the prefix, so the hex digit run may
# be empty. Read as the inverted search for one part that is not such a
# group (at the start or after a dot, a part not followed by a dot or the true
# end), which is linear in the token; the repeated group
# `^(0[xX][0-9a-fA-F]*|[0-9]+)(\.(0[xX][0-9a-fA-F]*|[0-9]+))*$` is the
# backtracking shape RURL-rrumztrf removed. Byte mode (ADR 0019). `\z`, as the
# base-R `$` it replaces was the true end; the classifier's own test keeps
# ICU's `$` instead.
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

# Diagnostics for one host token, keyed to its SHAPE (PRD §6.2 / §7). Returns
# character(0) for a non-IPv4-attempt host or a canonical dotted-quad. Emits
# every applicable token as an independent fact (the rule adopted for the two
# octal rows of §6.2): a leading-zero octal part is at once octal, leading-zero,
# and non-decimal.
.ipv4_host_diagnostics <- function(token) {
  # Byte mode stated at the call, not `.bytes_detect()`: this runs once per
  # host token, and its pattern is a constant ASCII one.
  if (is.na(token) ||
        grepl(.RE_IPV4ISH_BAD_PART, token, perl = TRUE, useBytes = TRUE)) {
    return(character(0))
  }
  parts <- strsplit(token, ".", fixed = TRUE)[[1]]
  k <- length(parts)

  is_hex <- grepl("^0[xX][0-9a-fA-F]*$", parts)
  # Leading-zero decimal-shaped part (010, 0177, 08): an octal attempt.
  is_lead_zero <- grepl("^0[0-9]+$", parts)
  is_plain_dec <- !is_hex & !is_lead_zero

  tokens <- character(0)
  if (k == 1L) {
    tokens <- c(tokens, "ipv4-number-form")
    if (is_plain_dec[1L]) {
      tokens <- c(tokens, "ipv4-non-dotted")
    }
  } else if (k < 4L) {
    tokens <- c(tokens, "ipv4-short-form")
  }
  if (any(is_hex | is_lead_zero)) {
    tokens <- c(tokens, "ipv4-non-decimal")
  }
  if (any(is_lead_zero)) {
    tokens <- c(tokens, "ipv4-octal", "ipv4-leading-zero")
  }

  # Out-of-range: only meaningful for a dotted host of a valid IPv4 arity (2-4
  # parts) -- a single whole-host number is a valid shorthand (not out of range)
  # and a > 4-part host is a structural non-IPv4 (a numeric reg-name), not a
  # per-part range problem. Each of the first k-1 parts must be <= 255; the last
  # may fill the remaining octets (max 256^(5-k) - 1).
  if (k >= 2L && k <= 4L) {
    values <- vapply(
      parts, .parse_ipv4_part_value, numeric(1), USE.NAMES = FALSE
    )
    head_over <- any(values[-k] > 255, na.rm = TRUE)
    last_max <- 256^(5 - k) - 1
    last_over <- !is.na(values[k]) && values[k] > last_max
    if (head_over || last_over) {
      tokens <- c(tokens, "ipv4-out-of-range")
    }
  }

  tokens
}

# Push the ipv4-* facts onto the `mask` rows of `diag`, one .diag_add() call
# per token, so the cost grows with the rows and not with their square (#50).
# Tokens go on in .URL_DIAGNOSTICS order, which is the order
# .ipv4_host_diagnostics() gives one row's tokens in. A token the vocabulary
# lacks sorts last and is refused by .diag_add().
.add_ipv4_host_diagnostics <- function(diag, input_host, mask) {
  rows <- which(mask)
  tokens <- lapply(input_host[rows], .ipv4_host_diagnostics)
  token_row <- rep(rows, lengths(tokens))
  token <- as.character(unlist(tokens))
  found <- unique(token)
  for (tok in found[order(match(found, .URL_DIAGNOSTICS))]) {
    hit <- rep(FALSE, length(diag))
    hit[token_row[token == tok]] <- TRUE
    diag <- .diag_add(diag, hit, tok)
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

# Compute the (host_type, diagnostics) metadata for a vector of URLs under the
# validated `opts`. Deliberately SEPARATE from the 14-column parse result so it
# widens neither safe_parse_urls() nor safe_parse_url() (AC #1). Returns a list
# with `host_type` (length-n character vector) and `diagnostics` (length-n list
# of character vectors).
#
# Fast path / compatibility contract: with no selector there is no metadata
# surface, so this returns NA host_type + empty diagnostics WITHOUT parsing.
# When a standard is selected it parses the option-independent Stage-A host/path
# core once over the unique inputs (uncached; RURL-luwvkwhd owns the Stage-A
# cache-scope decision) and hands those columns to the emit seam.
._url_metadata_vec <- function(url, opts) {
  # Reads `url` itself, not through safe_parse_urls()'s input seams, so it
  # owns the input boundary for the companion helpers and the host policy
  # (RURL-cwzickqy).
  url <- .prepare_url_input(url)$url
  n <- length(url)
  empty <- list(host_type = rep(NA_character_, n), diagnostics = .diag_new(n))

  # Empty input: nothing to classify or flag.
  if (n == 0L) {
    return(empty)
  }

  # Parse the host/path shape once per unique input, then expand per row.
  uniq <- unique(url)
  a <- ._parse_stage_a_vec(uniq, opts)
  meta_uniq <- .derive_url_metadata_vec(a, opts, length(uniq), url = uniq)

  pos <- match(url, uniq)
  list(
    host_type = meta_uniq$host_type[pos],
    diagnostics = meta_uniq$diagnostics[pos]
  )
}
