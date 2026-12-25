# Output surface (b) -- the full-string standard serializers (FSSS): the build
# of the LOSSLESS SERIALIZER-INPUT RECORD, the two serializers that read it
# (.serialize_whatwg_full_vec / .serialize_rfc_full_vec), and the exported
# wrapper.
#
# Surface discipline (design/work/url-v3/contracts/output-contracts.md):
#
#   * This is NOT `clean_url`. `clean_url` is surface (c), a policy-driven
#     SEO/canonicalization product that is explicitly "not a serializer,
#     identity, redirect target, or conformance oracle" (P2.2 sec 1c/5.1). The
#     two surfaces are separate by contract (C-04), not two versions of one
#     thing, and this file never calls the clean assembly path.
#   * NO PRESENTATION DIAL reaches this surface (C-05, ADR 0011).
#     `serialize_url` takes no `port_handling`, `trailing_slash_handling`,
#     `path_encoding`, `www_handling`, `index_page_handling` or query-filter
#     argument, and the record builder below pins every one of them to its
#     identity value. The
#     only knobs are `standard` and `form`, which select WHICH standard's
#     serialization is being asked for -- not how to dress it up.
#   * The record is built from the PARSE state, never from the 18-field public
#     projection (S3-F2). `.blank_to_na()` collapses "" to NA on the way out of
#     Stage A, which destroys the empty-vs-absent distinction a full-string
#     serializer needs. The record reads Stage A's own cached rows: the kinds
#     from `parse_state`, and each part's spelling from the `source_*` columns.
#     The parser that owned the row recorded both. Nothing here reads the URL's
#     text a second time (#44; test-one-reader.R).

# The lossless serializer-input record for a character vector of URLs, under one
# standard. Returns a columnar list plus `ok`, the mask of rows that parsed.
#
# Every transform applied here is one the SELECTED STANDARD's parser performs;
# none is a cleaning or presentation step:
#
#   * host -- WHATWG's host parser emits the ASCII (punycode) domain, lower-
#     cased, so `host_encoding = "idna"` is the standard's own rendering; under
#     `whatwg` the `clean_url` default (`keep`) gives the same host (RUL-034).
#     Applied only to hosts D2 makes transform-eligible: an opaque general host
#     is not a domain and is never routed through domain.R (ADR 0002).
#   * path -- WHATWG's parser resolves dot segments during parsing. RFC keeps
#     the source path; `form = "normalized"` removes dot segments inside the
#     serializer (sec 6.2.2.3), where it belongs.
#   * port -- WHATWG's parser sets the port to null when it equals the scheme's
#     default, so the record carries no default port. This is a PARSE fact,
#     which is why the serializer emits whatever port it is handed. RFC keeps
#     it; the normalized form elides it per sec 6.2.3.
#
# `opts` lets a caller read under a DIFFERENT parse posture without duplicating
# this builder. Surface (b), serialize_url(), passes the standard's own, plus
# the `missing_scheme` of the call; surface (e), the comparison key, passes its
# bundle because the key interprets bare hosts under explicit inference
# (`contracts/key-join-contracts.md:112-115`).
# Porting the general-parse kind merge into a private copy is the alternative,
# and it is the one that silently narrows.
#
# Fields, one element per element of `url`, plain vectors:
#
#   ok              the row parsed. The other fields of a row that did not are
#                   of no use.
#   scheme          folded to lower case; NA where the URL has none
#   source_scheme   as spelled; read by `form = "source"` alone (RUL-007)
#   scheme_inferred inference supplied the `scheme`. Only the key's posture
#                   and `missing_scheme` infer.
#   scheme_relative the source is a `//host` network-path reference. A posture
#                   with `scheme_relative_handling = "keep"` (`rfc-syntax`)
#                   parses it behind a stand-in `http:`, and `scheme` is NA for
#                   it. Surface (b) reads that NA to refuse the row
#                   (RURL-xjyrhqin), as a relative reference has no absolute
#                   form to serialize.
#   userinfo        undivided, as spelled (section 3.2.1). On a web row under
#                   `whatwg` a space or a control is already its escape
#                   (`.route_input()`).
#   host, host_kind, authority_delimiter_present
#   path, path_kind, rfc_path_form
#   query, query_kind, fragment, fragment_kind
#   port            under `whatwg` NA where it is the scheme's default
#   source_port     as spelled under `rfc3986` (`080`, "" behind a bare ":");
#                   read by `form = "source"` alone (RUL-035)
#   syntactic_port  the parsed port, before the WHATWG elision. Surface (b) must
#                   not use it: nulling a special scheme's default port is a
#                   WHATWG PARSE fact. Surface (e) must: it drops a default port
#                   only under a scheme that the URL itself has, so `h.com:80/`
#                   stays distinct from `h.com/` (P3.1 ratification Q4).
.fsss_record_vec <- function(url, standard, engine = NULL, opts = NULL) {
  # The record owns the input boundary for serialize_url(), format_url() and the
  # key (RURL-cwzickqy): a bytes-marked element is a row that does not parse,
  # where it used to throw out of the whole call.
  url <- .prepare_url_input(url)$url
  if (is.null(opts)) {
    opts <- .standard_parse_options(standard, engine)
  }

  # The Stage A rows the parse surface caches, so a URL parsed under this
  # posture before is not parsed again. Attributes go because the lookup
  # deduplicates, and `unique()` reads a matrix by row.
  attributes(url) <- NULL
  rows <- ._stage_a_rows_cached(url, opts)
  a <- lapply(rows$columns, function(column) column[rows$pos])
  state <- .unpack_parse_state(a$parse_state, a$raw_port)
  kinds <- .record_kinds(a, state)
  parts <- if (identical(standard, "whatwg")) {
    .record_parts_whatwg(a, kinds)
  } else {
    .record_parts_rfc(a, state)
  }

  # Under "keep" a `//` row was parsed behind a stand-in `http:` the source
  # never spelled, and the parse surface already reports its scheme as NA
  # (Phase 13). The record says the same, so the key frames no scheme for a
  # network-path reference, where it framed the stand-in (RURL-ozpxupgq). The
  # path kind above takes the stand-in's special-ness: a reference with an
  # authority has a list path, never an opaque one.
  stand_in <- a$is_scheme_relative &
    identical(opts$scheme_relative_handling, "keep")
  scheme <- .ascii_tolower(a$final_scheme)
  scheme[stand_in] <- NA_character_
  source_scheme <- .as_spelled(a$source_scheme, a$final_scheme)
  source_scheme[stand_in] <- NA_character_

  c(
    list(
      ok = !a$null_row,
      scheme = scheme,
      source_scheme = source_scheme,
      scheme_inferred = a$scheme_inferred,
      scheme_relative = a$is_scheme_relative,
      userinfo = .as_spelled(
        a$source_userinfo,
        .joined_userinfo(a$authority_userinfo, a$raw_user, a$raw_password)
      ),
      query = a$raw_query,
      query_kind = state$query_kind,
      fragment = a$raw_fragment,
      fragment_kind = state$fragment_kind,
      syntactic_port = a$raw_port
    ),
    kinds, parts
  )
}

# The record's path and host kinds and its authority flag, from Stage A's
# columns `a` and their unpacked `state`.
#
# The general parser recorded its rows' own (#32). The other rows are read off
# the scheme, the host and the path here, because the key frames the path in
# both standards' models and a row records its own standard's only.
.record_kinds <- function(a, state) {
  scheme <- .ascii_tolower(a$final_scheme)
  is_special <- !is.na(scheme) & scheme %in% .WHATWG_SPECIAL_SCHEMES
  path_kind <- .whatwg_path_kind(is_special, a$raw_path)
  host_kind <- .host_kind(a$final_host)
  rfc_path_form <- .rfc_path_form(!is.na(a$final_host), a$raw_path)
  gp <- which(state$general_routed)
  path_kind[gp] <- ifelse(
    is.na(state$path_kind[gp]), "list", state$path_kind[gp]
  )
  host_kind[gp] <- state$host_kind[gp]
  rfc_path_form[gp] <- state$rfc_path_form[gp]
  list(
    path_kind = path_kind,
    host_kind = host_kind,
    rfc_path_form = rfc_path_form,
    authority_delimiter_present = state$authority_delimiter_present
  )
}

# The parts whose value depends on the standard, as WHATWG's parser holds them.
.record_parts_whatwg <- function(a, kinds) {
  is_ip_host <- .detect_ip_host_vec(a$final_host)
  elig <- .stage_b_eligibility(
    "general", a$final_scheme, "whatwg",
    path_kind = kinds$path_kind, host_kind = kinds$host_kind,
    is_ip_host = is_ip_host
  )
  host <- a$final_host
  ascii_host <- .apply_host_encoding_vec(host, "idna", is_ip_host, "whatwg")
  keep <- elig$host_transform_eligible & !is.na(ascii_host)
  host[keep] <- .ascii_tolower(ascii_host[keep])

  path <- a$raw_path
  dotted <- .normalize_path_vec(
    path,
    path_encoding = "keep",           # C-05: never consulted by surface (b)
    path_normalization = "dot_segments",
    index_page_handling = "keep",     # cleaning, not parsing
    trailing_slash_handling = "none", # presentation, not parsing
    path_identity = ".whatwg_preserve"
  )
  path[elig$path_eligible] <- dotted[elig$path_eligible]

  port <- a$raw_port
  default_port <- .scheme_default_port_vec(a$final_scheme)
  port[which(port == default_port)] <- NA
  port <- as.character(port)
  list(host = host, path = path, port = port, source_port = port)
}

# The same parts under RFC 3986, all as the source spelled them. It has no
# host-decoding or host-case PARSE step: sections 6.2.2.1 and 6.2.2.2 are
# NORMALIZATION rules, which belong to `form = "normalized"` inside the
# serializer, where the other four components' already are (RURL-xkhbhaje).
.record_parts_rfc <- function(a, state) {
  list(
    host = .as_spelled(a$source_host, a$final_host),
    path = a$raw_path,
    port = a$raw_port,
    source_port = state$port
  )
}

# The record as the selected standard's URL record holds it: the one step that
# percent-encodes the components the URL key shares with the serializer
# (RURL-ommuyaqi). Both read its output -- `serialize_url()` and
# `.url_key_state_vec()` -- so the key frames the path and query as the
# serialization spells them.
#
# Under `whatwg` the parser encodes as it reads: the path state encodes a list
# path with the path percent-encode set, the opaque path state uses the
# C0-control set (and `%20` for a space right before the `?` or `#` that ends
# the path), and the query state uses the query set, or the special-query set
# under a special scheme. `.fsss_record_vec()` keeps a list path and the
# query as written, so this step applies the same encoders
# (R/path-query.R); the record itself stays lossless for `format_url()`, which
# escapes for display instead. An encoder copies `%` and hex digits as written,
# so a triplet keeps its hex case (RUL-026). Each encoder touches only the rows
# holding an octet it would change.
#
# Under `rfc3986` the record is returned as it came: the source spelling is
# the identity there, and section 6.2.2 normalization belongs to `form =
# "normalized"` inside the serializer, never to the key (RUL-007).
#
# NOT encoded here, and why: the fragment and the userinfo are in no key
# (ratification Q5), and the serializer splits the undivided userinfo at its
# first `:` before encoding each half, which a pre-encoded `:` would defeat.
# The serializer encodes both itself.
.fsss_encode_record_vec <- function(rec, standard) {
  if (!identical(standard, "whatwg")) {
    return(rec)
  }
  path <- rec$path
  kind <- rec$path_kind
  has_path <- !is.na(path) & !is.na(kind)
  list_rows <- which(has_path & kind != "opaque")
  rec$path[list_rows] <- .whatwg_path_percent_encode(path[list_rows])
  # An opaque path reaches the record already encoded (the parser's opaque
  # path state), so this pass is a no-op on it today; it stays so the step,
  # not the parser, is what the key and the serializer rely on.
  opaque_rows <- which(has_path & kind == "opaque")
  if (length(opaque_rows) > 0L) {
    # A row that did not parse has no kinds, and nothing follows its path.
    follows <- .is(rec$query_kind[opaque_rows] != "absent", TRUE) |
      .is(rec$fragment_kind[opaque_rows] != "absent", TRUE)
    rec$path[opaque_rows] <- .whatwg_opaque_path_encode(
      path[opaque_rows], follows
    )
  }
  # The row's OWN scheme picks the set, never a collapsed key token; a row
  # whose scheme the key's posture inferred reads as that inferred `http`.
  q_rows <- which(!is.na(rec$query))
  rec$query[q_rows] <- .whatwg_query_percent_encode(
    rec$query[q_rows], rec$scheme[q_rows]
  )
  rec
}

# ---------------------------------------------------------------------------
# FSSS -- the full-string standard serializers (output surface (b)).
#
# These are the STANDARD serializers. The two in R/clean-url.R are
# the CLEAN serializers (surface c): they implement rurl's `clean_url` product
# contract, which excludes the fragment and credentials by design. The two are
# separate surfaces, not versions of one thing (output-contracts.md, C-04).
#
# Three properties distinguish the FSSS, all contractual:
#
#   1. FULL-STRING. Credentials and the fragment are emitted, and a delimiter
#      that was present with an empty value survives as a trailing `?` / `#`
#      (ADR 0012 D2).
#   2. IDENTITY, NOT PRESENTATION. They take NO presentation dial -- no
#      `port_handling`, no `trailing_slash_handling`, no `path_encoding`. The
#      path is rendered by the selected standard's own percent-encode set and
#      `path_encoding` is never consulted (output-contracts.md, C-05; ADR 0011).
#      Passing one would be a category error, so there is no argument to pass.
#   3. LOSSLESS RECORD IN. They consume the lossless serializer-input record
#      (`.fsss_record_vec()`) as `.fsss_encode_record_vec()` left it, never the
#      18-field public projection and never a cleaned or formatted component
#      (S3-F2).
#
# `port` is the identity port and is emitted whenever it is non-NA. The
# public projection's default-port nulling is a projection policy applied
# downstream; it is not this surface's business.

# WHATWG full-string serializer (#concept-url-serializer, ADR 0012 A.1 + D2).
#
# CREDENTIALS ARE SPEC-EXACT, WHICH MEANS LOSSY, AND THAT IS CORRECT HERE.
# WHATWG appends credentials iff the URL "includes credentials" -- username or
# password non-empty -- so a bare `http://@h/` serializes as `http://h/` and
# `http://u:@h/` as `http://u@h/`, both pinned by WPT. The undivided source
# userinfo is NOT used: this serializer emits the standard's own serialization
# of the parsed state, and WHATWG's state is the username/password split. The
# LOSSLESSNESS the contract requires lives in the RECORD (which keeps the
# undivided slice), not in this serializer's output; the RFC source-preserving
# form below is where the undivided spelling is rendered verbatim.
#
# Round-tripping is unaffected: the identity oracle is idempotence of
# parse -> serialize -- serialize(parse(serialize(parse(x)))) equals
# serialize(parse(x)) -- not recovery of the input bytes, which is surface (a).
#
# The path and the query arrive percent-encoded, the fragment and the userinfo
# do not; see `.fsss_encode_record_vec()`. The `//` follows the parsed host,
# which is what #concept-url-serializer names, not the record's
# `authority_delimiter_present`.
.serialize_whatwg_full_vec <- function(rec) {
  is_list <- rec$path_kind != "opaque"
  authority <- is_list & .whatwg_authority_emitted(rec$host_kind)
  hier <- ifelse(
    authority,
    .authority_string(.whatwg_credentials(rec$userinfo), rec$host, rec$port),
    .whatwg_path_guard_vec(
      .na_to_empty(rec$path), is_list, rec$host_kind
    )
  )
  paste0(
    rec$scheme, ":", hier, .na_to_empty(rec$path),
    .delimited_part("?", rec$query, rec$query_kind),
    .delimited_part(
      "#", .whatwg_fragment_percent_encode(rec$fragment), rec$fragment_kind
    ),
    recycle0 = TRUE
  )
}

# The credentials as #concept-url-serializer writes them, with their "@": the
# undivided `userinfo` split at its FIRST ":" into the WHATWG username and
# password, each encoded. "" where both halves are empty ("includes
# credentials" is false then, and the standard drops the delimiter too). The
# split is on bytes: `:` is ASCII, so it never sits inside a multi-byte
# sequence and the first `:` octet is the first `:` code point.
.whatwg_credentials <- function(userinfo) {
  out <- rep("", length(userinfo))
  has <- which(!is.na(userinfo))
  ui <- userinfo[has]
  username <- sub("(?s):.*", "", ui, perl = TRUE, useBytes = TRUE)
  password <- rep("", length(ui))
  has_colon <- grepl(":", ui, fixed = TRUE, useBytes = TRUE)
  password[has_colon] <- sub(
    "(?s)^[^:]*:", "", ui[has_colon], perl = TRUE, useBytes = TRUE
  )
  with_pw <- nzchar(password)
  cred <- .whatwg_userinfo_percent_encode(username)
  cred[with_pw] <- paste0(
    cred[with_pw], ":", .whatwg_userinfo_percent_encode(password[with_pw])
  )
  includes <- nzchar(username) | with_pw
  out[has[includes]] <- paste0(cred[includes], "@")
  out
}

# `//`, the credentials (with their "@", or ""), the host and the port. The port
# is emitted whenever there is one: the serializers have no `port_handling`.
.authority_string <- function(credentials, host, port) {
  paste0(
    "//", credentials, .na_to_empty(host),
    ifelse(is.na(port), "", paste0(":", port))
  )
}

# A query or a fragment with the delimiter that introduces it (ADR 0012 D2):
# nothing where it is absent, and the bare delimiter where it is empty, so that
# `http://h/#` does not collapse to `http://h/`.
.delimited_part <- function(delimiter, value, kind) {
  ifelse(
    kind == "absent", "",
    paste0(delimiter, ifelse(kind == "present", .na_to_empty(value), ""))
  )
}

.na_to_empty <- function(x) {
  x[is.na(x)] <- ""
  x
}

# RFC 3986 full-string serializer (section 5.3 component recomposition), in
# BOTH postures the contract leaves open (OUT-O3):
#
#   form = "source"     -- rfc-syntax. No normalization of any kind: source
#                          bytes are preserved, the undivided userinfo slice is
#                          emitted verbatim (RFC 3986 has no credential concept
#                          to be spec-exact about, so nothing is dropped), and
#                          the query/fragment are appended without an encoder.
#                          This is the posture round-trip fidelity needs.
#   form = "normalized" -- section 6.2.2 syntax-based normalization plus the
#                          section 6.2.3 default-port removal: case
#                          normalization of scheme and host, percent-encoding
#                          normalization (triplets upper-cased, unreserved
#                          octets decoded), and path segment normalization.
#                          This is the posture a conformance claim needs.
#
# Both are exposed rather than one being chosen, because choosing forfeits
# either the round-trip oracle or the claim substrate.
.serialize_rfc_full_vec <- function(rec, form = "source") {
  if (identical(form, "normalized")) {
    rec <- .rfc_normalize_record(rec)
  } else {
    # Section 5.3 appends what was written: scheme case folding (section
    # 6.2.2.1) belongs to `normalized` (RUL-007), and so does the port's number
    # (RUL-035).
    rec$scheme <- rec$source_scheme
    rec$port <- rec$source_port
  }
  # RFC has no username/password split: the undivided slice is the component,
  # so every delimiter state (`u@`, `u:@`, `:p@`, `@`) survives verbatim.
  credentials <- ifelse(is.na(rec$userinfo), "", paste0(rec$userinfo, "@"))
  paste0(
    rec$scheme, ":",
    ifelse(
      rec$authority_delimiter_present,
      .authority_string(credentials, rec$host, rec$port), ""
    ),
    .na_to_empty(rec$path),
    .delimited_part("?", rec$query, rec$query_kind),
    .delimited_part("#", rec$fragment, rec$fragment_kind),
    recycle0 = TRUE
  )
}

# RFC 3986 section 6.2.2 syntax-based normalization of the record, and the
# section 6.2.3 rules for an empty path and a default port.
.rfc_normalize_record <- function(rec) {
  # The host takes all three rules, in the order the section states them:
  # 6.2.2.2 decodes the triplets encoding an unreserved octet, 6.2.2.1
  # case-folds the reg-name (including any octet that decoding just
  # revealed), and the hex digits of every triplet that survived are rendered
  # uppercase. The last step is separate because case folding lowercases the
  # triplet too, so the host was the one component whose triplets escaped the
  # hex normalization the path/query/fragment below already get
  # (RURL-savatsuc); the first is here rather than in the parse because
  # 6.2.2.2 is normalization, and applying it during the parse made the
  # decoding depend on the SCHEME instead of the requested form
  # (RURL-xkhbhaje).
  rec$host <- .pct_hex_upper(.ascii_tolower(.rfc_pct_normalize(rec$host)))
  # A raw byte >= 0x80 in the query or fragment is percent-encoded HERE, not
  # on the parse record (RUL-015): section 2.1 makes the triplet a
  # representation of the octet, so the `source` form hands the octet back
  # as written and the `normalized` form renders it as the ASCII grammar
  # requires. Before RUL-015 the web-route record already carried the
  # encoding, so for that route this is byte-identical; the general route
  # (`foo://h/p?q=<C3><BC>`) never encoded, and now agrees with it. The path
  # is deliberately not touched: its raw byte has always been rendered raw
  # in both forms, and moving it is not this ruling's question.
  rec$query <- .rfc_pct_normalize(.rfc_pct_encode_high(rec$query))
  rec$fragment <- .rfc_pct_normalize(.rfc_pct_encode_high(rec$fragment))
  rec$userinfo <- .rfc_pct_normalize(rec$userinfo)
  rec$path <- .rfc_normalize_path(
    .rfc_pct_normalize(rec$path), rec$authority_delimiter_present
  )
  # Section 6.2.3: a port equal to the scheme's default is elided.
  default_port <- .scheme_default_port_vec(rec$scheme)
  rec$port[which(rec$port == default_port)] <- NA
  rec
}

# Path segment normalization (section 6.2.2.3) applies to every non-empty
# path, rootless included (RUL-028): section 5.2.2 runs remove_dot_segments
# on any reference that has a scheme, and Appendix D.2 applies it "to all
# URI reference paths". So `foo:a/../b` -> `foo:/b`, as resolve_url() and
# the rfc3986 bundle's general-route clean_url (RUL-027) render it. That is
# generic equivalence only; a scheme may disagree (section 6.1).
#
# Only a path holding a dot segment is handed to the remover: on any other
# path it is the identity, and it splits the path into segments, which a
# large rootless `data:` URI would otherwise pay. A `%2E` spelling was
# decoded to "." by the 6.2.2.2 step above.
.rfc_normalize_path <- function(path, authority) {
  dotted <- grep("(^|/)\\.\\.?(/|$)", path)
  dotless <- ._remove_dot_segments(path[dotted])
  # Section 3.3: "When authority is not present, the path cannot begin
  # with two slash characters". Removing dots can produce one
  # (`foo:/a/..//p` -> "//p"), and RFC 3986 has no escape for it, so
  # `foo://p` came out, naming a host the URI never had (RURL-dsjqseap).
  # Such a path keeps its dot segments, as the clean_url does
  # (RURL-rwlrcvnh).
  names_a_host <- !authority[dotted] & startsWith(dotless, "//")
  path[dotted[!names_a_host]] <- dotless[!names_a_host]

  # Section 6.2.3, verbatim: "a URI that uses the generic syntax for
  # authority with an empty path should be normalized to a path of '/'".
  # This is the ONLY home for that "/" -- the parse leaves `path-abempty`'s
  # empty match empty (RURL-epoinamh), so without this step the normalized
  # form would lose a normalization the RFC states.
  #
  # Keyed on the AUTHORITY delimiter rather than on the scheme, because that
  # is what the sentence is keyed on: it fires on a non-special scheme too,
  # and not at all on a URI with no authority, which has no `path-abempty`
  # and so no sentence to apply. `urn://:443` therefore normalizes to
  # `urn://:443/`, and that is deliberate -- ADR 0012 rules that
  # scheme-specific restrictions are overlays, not generic parse gates, so a
  # string being an invalid URN (RFC 8141) does not change its RFC 3986
  # generic-normalization spelling. Reporting that violation is the
  # RURL-eqrpggvz reader's job, not this dial's.
  empty <- authority & (is.na(path) | !nzchar(path))
  path[empty] <- "/"
  path
}

#' Write a URL the way a standard does
#'
#' Gives each URL as one full string, spelled the way a browser (WHATWG) or
#' RFC 3986 spells it. Nothing is cleaned away: the user name, password, query
#' and fragment all stay.
#'
#' Use it to store, open or download a URL, and to compare rurl with another
#' parser. JavaScript's `new URL(x).href` gives the same string. For a tidy
#' address in a report use [get_clean_url()], and to show a URL to a person use
#' [format_url()], which hides the password.
#'
#' There are no options for cleaning. `serialise_url()` is the same function.
#'
#' @section The spellings:
#' * `standard = "whatwg"` writes what a browser shows: lower case in the scheme
#'   and in the host of a web address, `.` and `..` steps resolved, no port if
#'   it is the scheme's own, and characters such as a space or `é` escaped where
#'   the standard asks for it.
#' * `standard = "rfc3986"` leaves the string as it is. RFC 3986 doesn't rewrite
#'   a valid URL, so this only tells you whether it is one.
#' * `standard = "rfc3986", form = "normalized"` applies the changes that RFC
#'   3986 calls equivalent. From section 6.2.2: lower case in the scheme and
#'   host, capital letters in escapes, no escape for a character that needs none
#'   (`%7E` becomes `~`), and resolved `.` and `..` steps. From section 6.2.3:
#'   no default port, and `/` for an empty path after a host, so
#'   `http://example.com` becomes `http://example.com/`.
#'
#' @section URLs without a scheme:
#' `example.com/x` and `//example.com/x` give `NA`: alone, neither is a full
#' address. Use [resolve_url()] if you know the page they were found on, and
#' `missing_scheme` if somebody just left out the `https://`.
#'
#' @param url A character vector of URLs.
#' @param standard `"whatwg"` (default) or `"rfc3986"`. `NULL` is an error.
#' @param form For RFC 3986 only: `"source"` (default) or `"normalized"`, as
#'   "The spellings" describes. It is ignored for WHATWG, which has one
#'   spelling.
#' @param engine A `psl_engine` object from `pslr::psl_engine()`, to use another
#'   copy of the Public Suffix List. It doesn't change the result.
#' @param missing_scheme `"https"` or `"http"` reads `example.com/x` and
#'   `//example.com/x` as if that scheme stood in front of them. `NULL`
#'   (default) gives `NA` for them. Use it for a list of web addresses only:
#'   `tel:123` would become the host `tel` with the port 123.
#'
#' @return A character vector. `NA` for a string the standard rejects, and for a
#'   URL without a scheme unless `missing_scheme` supplies one.
#'
#' @seealso [url_readings()] for both standards side by side,
#'   [safe_parse_urls()] for the parts of a URL, [get_url_key()] to compare
#'   URLs.
#'
#' @examples
#' serialize_url("HTTPS://user:pw@Example.COM:443/a/../caf\u00e9?q=1#top")
#'
#' # A clean URL is something else.
#' get_clean_url("HTTPS://user:pw@Example.COM:443/a/../caf\u00e9?q=1#top")
#'
#' # RFC 3986, as written and normalized.
#' u <- "HTTP://Example.COM:80/a/../%7Euser"
#' serialize_url(u, standard = "rfc3986")
#' serialize_url(u, standard = "rfc3986", form = "normalized")
#'
#' # Any scheme will do, but there must be one.
#' serialize_url(c("urn:ietf:rfc:2648", "mailto:a@b.com", "example.com/x"))
#' serialize_url("example.com/x", missing_scheme = "https")
#'
#' @export
serialize_url <- function(url,
                          standard = c("whatwg", "rfc3986"),
                          form = c("source", "normalized"),
                          engine = NULL,
                          missing_scheme = NULL) {
  # `NULL` is rejected rather than absorbed, exactly as `url_key_policy()` does
  # (R/url-key.R). `match.arg(NULL, choices)` quietly returns `choices[[1]]`,
  # which would make `standard = NULL` a silent "whatwg". A serialization is
  # written in a named standard, so the argument must name it (RURL-ouorolhb);
  # the parse surface's `url_standard = NULL`, which reads as "whatwg"
  # (ADR 0020 D4), is a parameter of a different function.
  if (is.null(standard)) {
    stop(
      "`standard` must be named; NULL is not accepted. ",
      "Pass standard = \"whatwg\" or \"rfc3986\".",
      call. = FALSE
    )
  }
  standard <- match.arg(standard)
  form <- match.arg(form)
  opts <- .standard_parse_options(
    standard, .validate_engine(engine),
    missing_scheme = .validate_missing_scheme(missing_scheme)
  )

  # Input coercion matches `safe_parse_urls()`: factors parse as their labels,
  # names are not data (RURL-vhdsqaln), and a non-character (or non-scalar
  # list) element is simply not parseable and becomes NA.
  if (is.factor(url)) {
    url <- as.character(url)
  }
  if (!is.null(names(url))) {
    url <- unname(url)
  }
  n <- length(url)
  if (n == 0L) {
    return(character(0))
  }
  if (!is.character(url)) {
    url <- vapply(
      as.list(url),
      function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
      character(1)
    )
  }

  # Serialize each distinct input once and gather by row. Prepared first: a
  # prepared element is NA, ASCII or marked UTF-8, so two that compare equal
  # are the same bytes under the same mark. Raw input has no such guarantee:
  # R compares an unmarked string as the session locale reads it, so under
  # `LC_ALL=C` the octet 0xE9 can equal the text "<e9>". The record prepares
  # `url` again, which is a no-op. Attributes go because `anyDuplicated()`
  # compares a matrix by row and dispatches on a class.
  url <- .prepare_url_input(url)$url
  attributes(url) <- NULL
  rows <- NULL
  if (anyDuplicated(url) > 0L) {
    distinct <- unique(url)
    rows <- match(url, distinct)
    url <- distinct
  }

  rec <- .fsss_encode_record_vec(
    .fsss_record_vec(url, standard, opts = opts), standard
  )
  # The record says how the source spelled the authority. Behind a scheme that
  # `missing_scheme` supplied, the string that was read has its `//`.
  rec$authority_delimiter_present <-
    rec$authority_delimiter_present | rec$scheme_inferred
  # Only serialize absolute URLs. The RFC parser accepts references without a
  # scheme, including network paths (RFC 3986 section 4.2). `missing_scheme`
  # makes a URL of the ones that start with a host.
  keep <- which(rec$ok & !is.na(rec$scheme))
  if (length(keep) == 0L) {
    return(rep(NA_character_, n))
  }
  out <- rep(NA_character_, length(url))

  rec <- lapply(rec, `[`, keep)
  out[keep] <- if (identical(standard, "whatwg")) {
    .serialize_whatwg_full_vec(rec)
  } else {
    .serialize_rfc_full_vec(rec, form)
  }
  if (is.null(rows)) out else out[rows]
}

#' @rdname serialize_url
#' @export
serialise_url <- serialize_url
