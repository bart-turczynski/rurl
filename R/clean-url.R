# The clean URL (GLOSSARY.md): the lossy projection of ADR 0017, and what only
# it uses: the host-cleaning policies, the query filter, and the three builders
# that write a row. Stage B's parsed columns are built apart from it
# (R/parse.R), and nothing here can change one.

# --- Host cleaning -----------------------------------------------------------

# The host the www and subdomain policies read (RURL-fobwctml). Under
# `whatwg` that is the host the WHATWG host parser defines: its domain to
# ASCII step runs UTS #46 processing, whose first step maps the input (UTS #46
# section 4, step 1), and the mapping removes the code points UTS-46 ignores,
# U+200B, U+00AD and U+FEFF among them. Phase 9 renders that same mapped form
# (`.whatwg_host_presentation_vec()`, RUL-002), so a policy reading the source
# spelling policed `<U+200B>www.com` as a host whose first label is not
# `www`, a different host from the `www.com` WHATWG records. The policies now
# run after the mapping instead: they read the `keep` rendering, which Phase 9
# maps to itself under every `host_encoding`. `rfc3986` has no mapping step
# and reads the host as written.
.policy_host_vec <- function(host, elig, url_standard) {
  if (.is_whatwg(url_standard) && any(elig)) {
    host[elig] <- .whatwg_host_presentation_vec(host[elig], "keep")
  }
  host
}

# The host after its www prefix: the ICU caseless capture
# `^(www[0-9]*\.)(.*)`, group 2, in bytes (RURL-yqmoztoj). For rows that
# start with the prefix (the callers test it first). The prefix is spelled
# as ASCII letter classes (ADR 0019); ICU folds no other code point to "w".
# ICU's `.*` stops at the first line terminator, so the capture is cut there.
# Both steps are single scans, linear in the host.
.www_bare_host <- function(x) {
  pre_end <- .bytes_locate(x, "^[Ww][Ww][Ww][0-9]*\\.")[, "end"]
  rest <- .bytes_cut(x, pre_end + 1L, .Machine$integer.max)
  stop <- .bytes_locate(rest, .ICU_TERMINATOR)[, "start"]
  cut <- !is.na(stop)
  rest[cut] <- .bytes_cut(rest[cut], 1L, stop[cut] - 1L)
  rest
}

# Both engines apply www first. Trimming tests for a registrable domain
# on that intermediate host, which may have lost or gained one (www.com).
# Keep that lookup local to the projection and off the default path.
.clean_host_vec <- function(host, domain, is_ip_host, www_handling,
                            subdomain_levels_to_keep, tld_source, engine,
                            url_standard) {
  clean <- .apply_www_policy_vec(
    host, www_handling, is_ip_host, engine, url_standard
  )
  if (!is.null(subdomain_levels_to_keep) && www_handling != "none") {
    changed <- which(clean != host)
    domain[changed] <- .derive_domain_tld_vec(
      clean[changed], is_ip_host[changed], tld_source, "idna", engine
    )$domain
  }
  .apply_subdomain_policy_vec(
    clean, domain, subdomain_levels_to_keep, is_ip_host, engine, url_standard
  )
}

# Phase 6 (vector): apply the www-prefix policy to (non-IP) hosts.
# Under `whatwg` every policy but "none" reads the UTS-46-mapped host
# (`.policy_host_vec()`, RURL-fobwctml).
.apply_www_policy_vec <- function(raw_host, www_handling, is_ip_host,
                                  engine = NULL, url_standard = "whatwg") {
  final_host <- raw_host
  elig <- !is_ip_host & !is.na(raw_host) & raw_host != ""
  if (!any(elig) || www_handling == "none") {
    return(final_host)
  }
  raw_host <- .policy_host_vec(raw_host, elig, url_standard)
  final_host <- raw_host

  if (www_handling == "strip") {
    # Was the ICU caseless `^(www[0-9]*\.)(.*)` -> `$2`, which drops the
    # prefix and keeps the rest whatever ICU's `.` stopped at. Byte mode
    # spells the case (ADR 0019); ICU folds no non-ASCII code point to "w".
    final_host[elig] <- .bytes_replace(
      raw_host[elig], "^[Ww][Ww][Ww][0-9]*\\.", ""
    )
  } else if (www_handling == "keep") {
    lower <- .ascii_tolower(raw_host)
    has_www <- .bytes_detect(lower, "^www[0-9]*\\.")
    has_www[is.na(has_www)] <- FALSE
    hw <- elig & has_www
    no_www <- elig & !has_www
    if (any(hw)) {
      final_host[hw] <- paste0("www.", .www_bare_host(raw_host[hw]))
    }
    if (any(no_www)) {
      final_host[no_www] <- paste0("www.", raw_host[no_www])
    }
  } else if (www_handling == "if_no_subdomain") {
    final_host[elig] <- .apply_www_if_no_subdomain_vec(raw_host[elig], engine)
  }
  final_host
}

# Phase 6 (www_handling = "if_no_subdomain", vector): add a leading "www." only
# when the host is itself an apex (registrable domain with no subdomain labels).
# The STRUCTURAL decision uses pslr's canonical decomposition (batched over the
# eligible hosts) so an A-label host and its Unicode equivalent take the same
# branch; the emitted host keeps the input spelling (candidate_host). Under
# `whatwg` that input is already the UTS-46-mapped host (`.policy_host_vec()`,
# applied by the caller, RURL-fobwctml), so this helper takes no selector.
.apply_www_if_no_subdomain_vec <- function(raw_host, engine = NULL) {
  lower <- .ascii_tolower(raw_host)

  candidate_host <- raw_host
  has_www <- .bytes_detect(lower, "^www[0-9]*\\.")
  has_www[is.na(has_www)] <- FALSE
  if (any(has_www)) {
    candidate_host[has_www] <- paste0(
      "www.", .www_bare_host(raw_host[has_www])
    )
  }

  # `startsWith()`, not stri_startswith_fixed(), which reads past a U+FEFF
  # that starts its input (see .starts_with_bom()): the mark-led apex
  # "<U+FEFF>www.com" is not www-prefixed, so it gets "www." like its U+200B
  # twin (RURL-opwjlnla). Under `whatwg` the caller hands over the
  # UTS-46-mapped host, which no longer holds the mark (RURL-fobwctml).
  host_for_domain_check <- candidate_host
  cand_lower <- .ascii_tolower(candidate_host)
  cw <- startsWith(cand_lower, "www.")
  cw[is.na(cw)] <- FALSE
  if (any(cw)) {
    host_for_domain_check[cw] <- .www_bare_host(candidate_host[cw])
  }

  decomp <- .psl_suffix_extract(host_for_domain_check, "all", engine)
  derived_domain <- decomp$registrable_domain
  derived_subdomain <- decomp$subdomain

  no_derived_domain <- is.na(derived_domain) | derived_domain == ""
  # Apex iff the canonical decomposition has no subdomain labels.
  host_equals_domain <- !is.na(derived_subdomain) & derived_subdomain == ""

  cand_has_www <- cw

  result <- candidate_host
  add_www <- !no_derived_domain & host_equals_domain & !cand_has_www
  result[add_www] <- paste0("www.", candidate_host[add_www])
  result
}

# Phase 8 (vector): keep only the requested number of subdomain levels. Only
# runs when subdomain_levels_to_keep is non-NULL. The STRUCTURAL decomposition
# is batched over the eligible hosts; the (variable-length) label reconstruction
# runs via vapply on the affected hosts only.
.apply_subdomain_policy_vec <- function(final_host, domain,
                                        subdomain_levels_to_keep, is_ip_host,
                                        engine = NULL,
                                        url_standard = "whatwg") {
  if (is.null(subdomain_levels_to_keep)) {
    return(final_host)
  }
  can_trim <- !is_ip_host & !is.na(domain) & domain != "" &
    !is.na(final_host) & final_host != ""
  if (!any(can_trim)) {
    return(final_host)
  }

  idx <- which(can_trim)
  # Under `whatwg` the trim reads the UTS-46-mapped host (RURL-fobwctml).
  fh <- .policy_host_vec(final_host[idx], rep(TRUE, length(idx)), url_standard)
  lower <- .ascii_tolower(fh)
  # `startsWith()`, not stri_startswith_fixed(), which reads past a U+FEFF
  # that starts its input (see .starts_with_bom()): "<U+FEFF>www." read as the
  # www prefix, and stri_sub() then cut the mark off with it. The mark-led
  # label is a subdomain label like its U+200B twin's (RURL-opwjlnla). A row
  # that passes starts with "www.", four bytes, which the byte cut drops.
  has_www_prefix <- startsWith(lower, "www.")
  has_www_prefix[is.na(has_www_prefix)] <- FALSE
  # The rows the stringi reading took for www-prefixed: one mark, then "www.".
  # When the policy trims none of their labels they stay as written, rather
  # than take the rebuild below, which lowercases the registrable labels; the
  # stringi reading left "<U+FEFF>WWW.Example.com" as written too. A mapped
  # `whatwg` host holds no mark, so this only reaches `rfc3986`.
  bom_www <- .starts_with_bom(fh)
  if (any(bom_www)) {
    bom_www[bom_www] <- startsWith(
      .bytes_cut(lower[bom_www], 4L, .Machine$integer.max), "www."
    )
  }

  host_part <- fh
  if (any(has_www_prefix)) {
    host_part[has_www_prefix] <- .bytes_cut(
      fh[has_www_prefix], 5L, .Machine$integer.max
    )
  }

  decomp <- .psl_suffix_extract(host_part, "all", engine)
  derived_subdomain <- decomp$subdomain
  has_subdomain <- !is.na(derived_subdomain) & nzchar(derived_subdomain)

  # base strsplit keeps the documented trailing-empty behavior (see ADR 0005).
  sub_split <- strsplit(derived_subdomain, ".", fixed = TRUE)
  raw_split <- strsplit(host_part, ".", fixed = TRUE)
  num_sub_labels <- lengths(sub_split)
  num_raw_labels <- lengths(raw_split)

  act <- has_subdomain & (num_raw_labels > num_sub_labels) &
    !(bom_www & subdomain_levels_to_keep >= num_sub_labels)
  act_pos <- which(act)
  if (length(act_pos) > 0L) {
    slk <- subdomain_levels_to_keep
    recon <- vapply(act_pos, function(j) {
      raw_labels <- raw_split[[j]]
      ns <- num_sub_labels[j]
      # The registrable-domain portion is lowercased (matching the historical
      # reconstruction); the kept subdomain labels preserve the input spelling.
      registrable_labels <- .ascii_tolower(
        utils::tail(raw_labels, length(raw_labels) - ns)
      )
      sub_labels <- utils::head(raw_labels, ns)

      kept_sub_labels <- character(0)
      if (slk > 0) {
        num_keep <- min(length(sub_labels), slk)
        if (num_keep > 0) {
          kept_sub_labels <- utils::tail(sub_labels, num_keep)
        }
      }
      reconstructed <- paste(
        c(kept_sub_labels, registrable_labels), collapse = "."
      )
      if (has_www_prefix[j]) {
        paste0("www.", reconstructed)
      } else {
        reconstructed
      }
    }, character(1), USE.NAMES = FALSE)
    fh[act_pos] <- recon
  }

  final_host[idx] <- fh
  final_host
}

# --- Query filter -------------------------------------------------------------

# Query-filter (vector): map the scalar query engine (._filter_query_params,
# path-query.R) over each row's raw query, returning the canonical, re-encoded
# query WITHOUT a leading "?" per row -- or "" where nothing survives or the
# query is absent. "drop" (the default) short-circuits to "" for every row,
# preserving the historical query-free clean_url. Only non-NA/non-empty raw
# queries reach the scalar engine, so the common (query-less) URL pays nothing.
#
# This is a Stage B (presentation) transform: it depends only on the raw query
# (a Stage A column) and the query options, never on the expensive parse core.
# Like clean_url itself it is recomputed on every call and never cached, which
# is exactly why the query options are excluded from the full_parse cache key
# (see .parse_cache_keys, parse.R).
.filter_query_vec <- function(raw_query, opts) {
  n <- length(raw_query)
  out <- rep("", n)
  if (identical(opts$query_handling, "drop")) {
    return(out)
  }
  idx <- which(!is.na(raw_query) & nzchar(raw_query))
  if (length(idx) == 0L) {
    return(out)
  }
  # vapply passes the query options straight through to ._filter_query_params()
  # as trailing named args (the raw query is its first positional argument).
  out[idx] <- vapply(
    raw_query[idx], ._filter_query_params, character(1),
    query_handling = opts$query_handling,
    params_keep = opts$params_keep,
    params_drop = opts$params_drop,
    params_case_sensitive = opts$params_case_sensitive,
    sort_params = opts$sort_params,
    empty_param_handling = opts$empty_param_handling,
    decode_plus = opts$decode_plus,
    USE.NAMES = FALSE
  )
  out
}

# --- Builders ----------------------------------------------------------------
#
# `.build_clean_url_vec()` writes the web route's rows. The two serializers
# write the general route's (ADR 0012 D2), one per standard. The fragment is
# always left out, and a query that is present but empty keeps its "?". The
# serializers take the recorded state as arguments, in the vocabulary of
# R/parse-state.R.

# Phase 11 port component (PRD v2 D1, RURL-qdlvldts): "" (excluded) or
# ":<port>" per the standalone `port_handling` knob. `strip_default` is the
# WHATWG/RFC-style default-port elision renderer. `keep` is literal, including
# under `url_standard = "whatwg"`; callers use it as an explicit non-parity
# override when they need to retain a syntactic default port. `scheme` keys the
# default-port table only -- it is never rendered here (the caller already
# embeds the cased scheme in `scheme_part`). Callers pass the PARSED scheme
# (RUL-016): under `protocol_handling = "https"` the rendered scheme is not
# the one whose default port the input carried (RFC 3986 sec 6.2.3; WHATWG
# port state), and judging on it folded `http://host:443` into
# `https://host` while resurrecting `http://host:80` as `https://host:80`.
.build_port_part_vec <- function(scheme, port, port_handling, url_standard) {
  # Retained for call-site stability; port rendering is selected entirely by
  # `port_handling` now that `keep` is the literal override in every profile.
  force(url_standard)
  n <- length(scheme)
  port_part <- rep("", n)
  if (is.null(port) ||
        port_handling %in% c("exclude", "strip_all")) {
    return(port_part)
  }
  has_port <- !is.na(port)
  if (!any(has_port)) {
    return(port_part)
  }

  default_port <- .scheme_default_port_vec(scheme)
  is_default <- has_port & !is.na(default_port) & port == default_port

  if (identical(port_handling, "strip_default")) {
    keep <- has_port & !is_default
  } else {
    keep <- has_port
  }
  port_part[keep] <- paste0(":", port[keep])
  port_part
}

# Phase 11 (vector): reconstruct the canonical "clean" URL from cased
# components, then append the filtered query. NA/empty host yields NA.
# `query` is a per-row canonical query WITHOUT a leading "?" (from
# .filter_query_vec); "" means no query for that row. It is appended AFTER the
# cased scheme/host/path because query values are case-exempt (see
# ._parse_stage_b_vec). NULL `query` (the phase unit tests) appends nothing, so
# clean_url stays scheme+host+path only. `port` is the raw (unfiltered) port
# column; NULL (the phase unit tests) or `port_handling = "exclude"` (the
# default) keeps clean_url port-free, exactly as before. `port_scheme` is the
# scheme whose default-port table `strip_default` consults (RUL-016): the
# PARSED scheme, which differs from `scheme_output` once `protocol_handling`
# has rewritten it. It defaults to `scheme_output` for the phase unit tests,
# which never upgrade the scheme. `no_authority` marks a `file:` row written
# without `//` under `rfc3986` (`file:/p`): it is rendered without one too, and
# its root "/" is never stripped, because the path must stay absolute (RFC 8089
# section 2, `local-path`).
.build_clean_url_vec <- function(scheme_output, host_output, path_output,
                                 trailing_slash_handling, query = NULL,
                                 port = NULL, port_handling = "exclude",
                                 url_standard = "whatwg",
                                 port_scheme = scheme_output,
                                 strip_root = TRUE,
                                 no_authority = FALSE) {
  n <- length(host_output)
  clean_url <- rep(NA_character_, n)
  has_host <- !is.na(host_output) & host_output != ""
  scheme_lc <- .ascii_tolower(scheme_output)
  is_file <- !is.na(scheme_lc) & scheme_lc == "file"
  buildable <- has_host | is_file
  if (!any(buildable)) {
    return(clean_url)
  }

  scheme_part <- ifelse(
    !is.na(scheme_output),
    paste0(scheme_output, ifelse(no_authority, ":", "://")), ""
  )
  port_part <- .build_port_part_vec(
    port_scheme, port, port_handling, url_standard
  )
  path_part <- ifelse(!is.na(path_output), path_output, "")
  # RUL-005 (ADR 0017 D1): the strip must not leave an output whose authority
  # is only dots. "http://./" would otherwise clean to "http://." -- a string
  # that is structurally valid but not display-oriented, so D2 row 5 does not
  # apply to a dots-only host. The separator is kept for `.`, `..`, `...` and
  # any run of dots; root-dot FQDNs ("a.", "example.com.") strip as before,
  # and a dots-only host with a non-empty path ("http://./x/") still strips.
  dots_only_host <- has_host & grepl("^\\.+$", host_output)
  if (trailing_slash_handling == "strip") {
    path_part[strip_root & path_part == "/" & !dots_only_host &
                !no_authority] <- ""
  }
  host_part <- ifelse(has_host, host_output, "")

  # A hostless row renders as `scheme://` + path (`scheme:` + an absolute path
  # where `no_authority` is set), so a non-empty path that does
  # not begin with "/" lands in the AUTHORITY position and fabricates a host:
  # "file:C:/W" measured as clean_url "file://C:/W" (authority "C:" -- an SMB
  # fetch on Windows), "file:etc/passwd" as "file://etc/passwd", "file:." as
  # "file://.". Only `file:` reaches here hostless (`buildable` above), and
  # such row is `parse_status = "error"`, so there is no canonical spelling to
  # emit: rurl does not fabricate one (RURL-hnddjptl). Same defect class the
  # WHATWG serializer already guards with `/.` for an absent host and a
  # "//"-leading path (see .serialize_whatwg_vec below) -- but that guard
  # rewrites a path it can still spell; an error row has no spelling at all.
  fabricates_authority <- !has_host & nzchar(path_part) &
    !startsWith(path_part, "/")
  buildable <- buildable & !fabricates_authority
  if (!any(buildable)) {
    return(clean_url)
  }

  clean_url[buildable] <- paste0(
    scheme_part[buildable], host_part[buildable], port_part[buildable],
    path_part[buildable]
  )
  if (!is.null(query)) {
    q_present <- buildable & !is.na(query) & nzchar(query)
    clean_url[q_present] <- paste0(clean_url[q_present], "?", query[q_present])
  }
  clean_url
}

# WHATWG serializer (ADR 0012 A.1 #concept-url-serializer + D2). Emits the `//`
# authority introducer per `.whatwg_authority_emitted()` -- the standard's own
# condition, a NON-NULL host. The CONTENT of the authority (host, port) is
# driven by the respective component states, and the four-condition `/.` guard
# keys off a null HOST, which is what the WHATWG serializer's own condition
# names.
#
# Reuses the existing byte-level encoders
# (R/path-query.R): opaque paths take the C0-control set only
# (`.whatwg_component_percent_encode(path, integer(0))`), list paths take the
# path percent-encode set (`.whatwg_path_percent_encode`), and both already
# preserve existing `%xx` spellings. `port` may be NULL (no port) or a vector.
.serialize_whatwg_vec <- function(scheme, host, host_kind,
                                  authority_delimiter_present, path, path_kind,
                                  query, query_kind, port, port_handling,
                                  trailing_slash_handling,
                                  port_scheme = scheme) {
  # Part of the state the caller hands the serializer, but not consulted: the
  # `//` introducer follows the host, not the source spelling. force() marks it
  # deliberately consumed, as .serialize_rfc_generic_vec() does for host_kind.
  force(authority_delimiter_present)
  n <- max(
    length(scheme), length(host), length(host_kind),
    length(authority_delimiter_present), length(path),
    length(path_kind), length(query), length(query_kind)
  )
  scheme <- rep_len(scheme, n)
  host <- rep_len(host, n)
  host_kind <- rep_len(host_kind, n)
  authority_delimiter_present <- rep_len(authority_delimiter_present, n)
  path <- rep_len(path, n)
  path_kind <- rep_len(path_kind, n)
  query <- rep_len(query, n)
  query_kind <- rep_len(query_kind, n)
  if (!is.null(port)) {
    port <- rep_len(port, n)
  }
  port_scheme <- rep_len(port_scheme, n)

  scheme_prefix <- paste0(scheme, ":")
  # `port_scheme` (RUL-016): the parsed scheme keys the default-port table.
  port_part <- .build_port_part_vec(port_scheme, port, port_handling, "whatwg")
  is_opaque <- path_kind == "opaque"

  # Body encoding + the `/.` guard, by mask: the byte encoders are vectorized
  # (R/path-query.R), so each path kind is one encoder call.
  path_body <- character(n)
  guard <- rep("", n)
  # Opaque path: WHATWG C0-control percent-encode set (empty extra set ->
  # encodes only C0/DEL/non-ASCII). No `/.` guard for opaque paths.
  opaque_rows <- !is.na(path) & !is.na(is_opaque) & is_opaque
  path_body[opaque_rows] <- .whatwg_component_percent_encode(
    path[opaque_rows], integer(0)
  )
  # List path. Optional trailing-slash strip mirrors .build_clean_url_vec
  # (a lone "/" -> ""); it only ever touches a size-1 path, never the guard.
  # It also mirrors the RUL-005 exception: a dots-only host ("foo://./",
  # host ".") keeps its separator, so the output never reads "foo://.".
  list_rows <- !is.na(path) & !is.na(is_opaque) & !is_opaque
  p_render <- path[list_rows]
  if (identical(trailing_slash_handling, "strip")) {
    host_list <- host[list_rows]
    dots_only_host <- !is.na(host_list) &
      grepl("^\\.+$", host_list, useBytes = TRUE)
    p_render[p_render == "/" & !dots_only_host] <- ""
  }
  path_body[list_rows] <- .whatwg_path_percent_encode(p_render)

  # Four-condition `/.` guard (ADR 0012 A.1 #concept-url-serializer): fires
  # when host is null (host_kind "absent"), the path is a list (not opaque),
  # its size is > 1, and its FIRST segment is empty -- i.e. the serialized
  # path would begin with "//" and be misread as an authority.
  #
  # SEGMENT DERIVATION: rurl holds a list path as its serialized STRING (each
  # WHATWG path segment rendered as "/" + segment, so a rooted list path
  # always begins with "/"). On that rendering the two path conditions
  # collapse into ONE string test: the first segment is empty exactly when
  # the string begins with "//", and any such string carries at least two
  # "/" -- hence at least two segments -- so `size > 1` is implied and need
  # not be tested separately. "/bar" -> ["bar"]; "//bar" -> ["","bar"];
  # "//" -> ["",""]; "/" -> [""].
  #
  # Do NOT re-derive this by splitting on "/": `strsplit` drops a single
  # TRAILING "", so a path of exactly "//" (WHATWG list ["",""], size 2)
  # measures as size 1 and the guard misses -- emitting `non-spec://`, which
  # re-reads as an empty AUTHORITY rather than a path. That was a real defect
  # against WPT rows `non-spec:/.//`, `non-spec:/..//` and `non-spec:/a/..//`.
  # Every parsed record carries a host kind; an NA here would silently skip
  # the guard and emit a `//` path as an authority, so fail loudly instead.
  stopifnot(!anyNA(host_kind))
  null_host <- host_kind == "absent"
  guard[list_rows & null_host & startsWith(path, "//")] <- "/."

  query_suffix <- .whatwg_query_suffix_vec(query, query_kind, scheme)

  out <- character(n)
  out[is_opaque] <- paste0(scheme_prefix[is_opaque], path_body[is_opaque])

  # List path under a NON-NULL host: emit `//` + host (host may be "") + port.
  # `foo:///bar` = "foo://" + "" + "/bar".
  delim <- .whatwg_authority_emitted(host_kind)
  auth <- !is_opaque & delim
  host_str <- ifelse(is.na(host), "", host)
  out[auth] <- paste0(
    scheme_prefix[auth], "//", host_str[auth], port_part[auth], path_body[auth]
  )

  # List path with no delimiter: NO `//`; the `/.` guard, if it fired, sits
  # between the scheme and the path. `foo:/bar` -> "foo:/bar".
  noauth <- !is_opaque & !delim
  out[noauth] <- paste0(
    scheme_prefix[noauth], guard[noauth], path_body[noauth]
  )

  paste0(out, query_suffix)
}

# RFC 3986 generic serializer (ADR 0012 D1/D2). NO normalization, NO
# opaque/list distinction, NO `/.` guard, NO dot-segment removal, NO case
# folding: it is a faithful generic serialization of the path it is handed.
# Under rfc-syntax that is the source path; under the `rfc3986` bundle the
# caller hands it the normalized one (RUL-027). `//` is emitted iff
# `authority_delimiter_present` (P1.2 D-C), so `host_kind` -- like
# `rfc_path_form` -- is now informational under this posture: the path string
# is already in its final source-preserving shape and host presence no longer
# decides the authority introducer, so nothing structural keys off either here
# (force() marks them deliberately consumed, mirroring .build_port_part_vec's
# force(url_standard)). Both stay in the signature because they are part of the
# state the caller hands the serializer. The query is
# preserved verbatim (no percent-encoder) under rfc-syntax's "preserve source"
# disclaimer. `port` may be NULL or a vector.
.serialize_rfc_generic_vec <- function(scheme, host, host_kind,
                                       authority_delimiter_present, path,
                                       rfc_path_form, query, query_kind,
                                       port, port_handling,
                                       port_scheme = scheme) {
  force(rfc_path_form)
  force(host_kind)
  n <- max(
    length(scheme), length(host), length(host_kind),
    length(authority_delimiter_present), length(path),
    length(query), length(query_kind)
  )
  scheme <- rep_len(scheme, n)
  host <- rep_len(host, n)
  host_kind <- rep_len(host_kind, n)
  authority_delimiter_present <- rep_len(authority_delimiter_present, n)
  path <- rep_len(path, n)
  query <- rep_len(query, n)
  query_kind <- rep_len(query_kind, n)
  if (!is.null(port)) {
    port <- rep_len(port, n)
  }
  port_scheme <- rep_len(port_scheme, n)

  scheme_prefix <- ifelse(is.na(scheme), "", paste0(scheme, ":"))
  # `port_scheme` (RUL-016): the parsed scheme keys the default-port table.
  port_part <- .build_port_part_vec(
    port_scheme, port, port_handling, "rfc3986"
  )
  path_body <- ifelse(is.na(path), "", path) # source-preserving; no encoding

  out <- character(n)
  auth <- !is.na(authority_delimiter_present) & authority_delimiter_present
  host_str <- ifelse(is.na(host), "", host)
  out[auth] <- paste0(
    scheme_prefix[auth], "//", host_str[auth], port_part[auth], path_body[auth]
  )
  out[!auth] <- paste0(scheme_prefix[!auth], path_body[!auth])

  # rfc-syntax preserves source bytes: append the query delimiter/value
  # verbatim rather than through a WHATWG percent-encoder. present -> "?query";
  # empty -> bare "?"; absent -> nothing. Fragment always excluded.
  query_suffix <- rep("", n)
  is_present <- query_kind == "present"
  query_suffix[is_present] <- paste0("?", ifelse(
    is.na(query[is_present]), "", query[is_present]
  ))
  query_suffix[query_kind == "empty"] <- "?"

  paste0(out, query_suffix)
}
