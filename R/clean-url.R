# The clean URL (GLOSSARY.md): the lossy projection of ADR 0017, and what only
# it uses: the host-cleaning policies, the query filter, and the three builders
# that write a row. Stage B's parsed columns are built apart from it
# (R/parse.R), and nothing here can change one.

# --- Building a row ----------------------------------------------------------

# What the clean URL reads of a row: Stage A's columns and the two renderings
# made from them for both sides (`.rendered_parts_vec()`, R/parse.R). The two
# userinfo flags of Stage A are read apart, to decide which rows are written at
# all. With the row facts, the `domain` column and the parse status, that is
# all it knows.
.CLEAN_URL_COLUMNS <- c(
  "raw_scheme", "final_scheme", "final_host", "is_ip_host", "raw_path",
  "raw_query", "raw_port", "rendered_host", "rendered_path"
)

# The rows `at` of a list of columns, the row facts' nested state included.
.take_rows <- function(cols, at) {
  lapply(cols, function(col) {
    if (is.list(col)) .take_rows(col, at) else col[at]
  })
}

# The `clean_url` column. `a` holds the columns described above, `facts` the row
# facts (`.row_facts_vec()`), `domain` the column of that name and
# `parse_status` the finished status, since a failed row has no canonical
# spelling to emit (RURL-pjqchuqs).
#
# Each row is written once, by the route that owns it: the web builder, the
# selected standard's serializer, or neither, which leaves NA. Besides a failed
# row, that is one whose userinfo came without a scheme (`user@example.com`):
# rurl does not make up a canonical URL for an ambiguous, email-shaped string.
# Under `credential_handling = "reject"` it is also one whose authority held
# any userinfo delimiter (`user@`, `:@`, a bare `@`), instead of a URL that
# silently lost it (RUL-001; RFC 3986 sections 3.2.1, 7.5 and 7.6).
.clean_url_vec <- function(a, facts, domain, parse_status, opts) {
  out <- rep(NA_character_, length(parse_status))
  build <- parse_status != "error" & !a$scheme_less_userinfo
  if (identical(opts$credential_handling, "reject")) {
    build <- build & !a$authority_userinfo
  }
  hidden <- .drop_opaque_logins(a, facts, opts)
  build <- build & !hidden$refuse
  a$raw_path <- hidden$path
  # The filter reads every row's query, whether or not the row is written with
  # it, so a pattern that cannot be compiled stops the call on any of them.
  cols <- c(a[.CLEAN_URL_COLUMNS], list(
    domain = domain, filtered_query = .filter_query_vec(a$raw_query, opts)
  ))
  is_web <- facts$route == "web"
  web <- which(build & is_web)
  if (length(web) > 0L) {
    all_web <- length(web) == length(out)
    out[web] <- .clean_url_web_vec(
      if (all_web) cols else .take_rows(cols, web),
      if (all_web) facts else .take_rows(facts, web), opts
    )
  }
  general <- which(build & !is_web)
  if (length(general) > 0L) {
    out[general] <- .clean_url_general_vec(
      .take_rows(cols, general), .take_rows(facts, general), opts
    )
  }
  out
}

# The paths without the login of an address inside an opaque path (ADR 0017 row
# 12, R/inner-login.R), and the rows that have no clean URL: under `"reject"`
# every one with such a login, and always one that starts with it. The "scheme"
# of `u:p@h/x` is the user name, so no address is left to write. The login of an
# address in a path or query of its own stays: without it, the clean URL would
# name another page. So does the text of a `data:` or `javascript:` URL, which
# is the content itself and no address.
.drop_opaque_logins <- function(a, facts, opts) {
  path <- a$raw_path
  refuse <- rep(FALSE, length(path))
  at <- which(facts$route == "general")
  if (length(at) > 0L) {
    state <- facts$state[c("path_kind", "rfc_path_form")]
    at <- at[.is_opaque_path(a$raw_scheme, state)[at]]
    at <- at[!(.ascii_tolower(a$raw_scheme[at]) %in% .TEXT_SCHEMES)]
  }
  if (length(at) > 0L) {
    refuse[at] <- .has_front_login(a$raw_scheme[at], path[at])
    if (identical(opts$credential_handling, "reject")) {
      refuse[at] <- refuse[at] | .detects(path[at], .INNER_LOGIN)
    }
    path[at] <- .bytes_replace(path[at], .INNER_LOGIN, "", all = TRUE)
  }
  list(path = path, refuse = refuse)
}

# The case rule the clean URL follows: under `whatwg`, a value the caller set
# that the standard does not allow for the columns (ADR 0020 D4a).
.clean_case_handling <- function(opts) {
  .if_null(opts$clean_only$case_handling, opts$case_handling)
}

# The web route's rows. `port_scheme`: `strip_default` judges a port by the
# parsed scheme, not by the one the string is written with (RUL-016). The query
# is never case-folded, since its values are case-sensitive.
.clean_url_web_vec <- function(a, facts, opts) {
  fold <- .clean_case_handling(opts)
  semantic <- facts$semantic_transform_eligible
  out <- .build_clean_url_vec(
    .clean_scheme_vec(a, fold, opts),
    .clean_rendered_host_vec(a, facts, fold, opts),
    .clean_web_path_vec(a, facts, fold, opts),
    opts$trailing_slash_handling,
    query = .clean_query_vec(a, semantic, opts),
    port = a$raw_port, port_handling = opts$port_handling,
    url_standard = opts$url_standard, port_scheme = a$raw_scheme,
    strip_root = semantic, no_authority = facts$rfc_file_local
  )
  # Stage A's column is NA for an empty query too. A row the query options do
  # not touch keeps the "?" the parser recorded.
  empty <- which(!semantic & !is.na(out) & facts$state$query_kind == "empty")
  out[empty] <- paste0(out[empty], "?")
  out
}

# The scheme a row is written with: the one `protocol_handling` asks for, but
# http where the URL was http and shows a port, if https is only what the
# profile says (`http_with_port`, #107).
.clean_scheme_vec <- function(a, case_handling, opts) {
  scheme <- a$final_scheme
  if (opts$http_with_port) {
    port <- .build_port_part_vec(
      a$raw_scheme, a$raw_port, opts$port_handling, opts$url_standard
    )
    scheme[nzchar(port) & .is(.ascii_tolower(a$raw_scheme), "http")] <- "http"
  }
  .apply_case_policy_vec(
    NA_character_, NA_character_, scheme, case_handling
  )$scheme
}

# The host a web row is written with: the shared rendering, folded again where
# the clean URL has its own case rule. Only a row that cleaning changed is
# rendered anew.
.clean_rendered_host_vec <- function(a, facts, case_handling, opts) {
  host <- a$rendered_host
  if (!identical(case_handling, opts$case_handling)) {
    eligible <- facts$host_transform_eligible
    host[eligible] <- .apply_case_policy_vec(
      host[eligible], NA_character_, NA_character_, case_handling
    )$host
  }
  cleaned <- .cleaned_host_vec(a, facts, opts)
  at <- which(!is.na(cleaned) & cleaned != a$final_host)
  if (length(at) > 0L) {
    host[at] <- .render_host_vec(
      cleaned[at], a$is_ip_host[at], facts$host_transform_eligible[at],
      case_handling, opts
    )
  }
  host
}

# Query options are semantic transforms: under `general` acceptance they apply
# to HTTP(S) rows only (ADR 0012 D2), and any other row keeps its whole query.
# Under `web` acceptance the options apply to every row.
#
# Under `whatwg` the query state percent-encodes what is left (URL Standard
# section 4.4). Stage A's column has a `file:` or `ftp:` query as typed, where a
# space at the end would be gone when the clean URL is parsed again, and the
# options write a token with a stray "%" as it stands (#86). A web row without a
# scheme reads as `http`. An `rfc3986` query that parsed holds nothing to
# encode.
.clean_query_vec <- function(a, semantic, opts) {
  query <- a$raw_query
  query[is.na(query)] <- ""
  query[semantic] <- a$filtered_query[semantic]
  if (.is_whatwg(opts$url_standard)) {
    at <- which(nzchar(query))
    scheme <- a$raw_scheme[at]
    scheme[is.na(scheme)] <- "http"
    query[at] <- .whatwg_query_percent_encode(query[at], scheme)
  }
  query
}

# The path a web row is written with. Under `whatwg`, `path_normalization =
# "both"` collapses slashes here only, on the path whose dot segments are gone
# and before index-page and trailing-slash handling (ADR 0020 D4a). An opaque
# path takes no hierarchical transform.
#
# The web parser has escaped the bytes no path may hold, but a `file:` or
# `ftps:` row has its path as written. A space left at the end, where the query
# was dropped, would be gone when the clean URL is parsed again (#70).
.clean_web_path_vec <- function(a, facts, case_handling, opts) {
  as_is <- !facts$path_eligible
  collapse <- identical(opts$clean_only$path_normalization, "both")
  a$raw_path <- .escape_unwritable_bytes(a$raw_path)
  path <- .escape_unwritable_bytes(a$rendered_path)
  # Dot removal makes no "//" that the source did not have, so only a source
  # with one has a slash to collapse.
  redo <- collapse & grepl("//", a$raw_path, fixed = TRUE, useBytes = TRUE)
  folds <- case_handling %in% c("lower", "upper")
  if (opts$index_page_handling != "keep" ||
        opts$trailing_slash_handling != "none" || folds) {
    redo[] <- TRUE
  }
  if (any(redo)) {
    path[redo] <- .normalize_path_vec(
      a$raw_path[redo], opts$path_encoding, opts$path_normalization,
      opts$index_page_handling, opts$trailing_slash_handling,
      path_identity = opts$path_identity, collapse_after_dots = collapse,
      index_slash_eligible = facts$semantic_transform_eligible[redo],
      case_handling = case_handling
    )
  }
  path[as_is] <- a$raw_path[as_is]
  # RFC 3986 section 3.3: without an authority the path cannot start with
  # "//". Dot removal can leave one (`file:/..//p`), so the source path stays.
  names_a_host <- facts$rfc_file_local & !is.na(path) & startsWith(path, "//")
  path[names_a_host] <- a$raw_path[names_a_host]
  path
}

# The general route's rows, written by the selected standard's serializer. A
# hostless `http:` row may have its scheme stripped; the serializers cannot
# take an absent one there, so they get the parsed scheme, and it comes off
# again afterwards (RURL-uxkksgtu).
.clean_url_general_vec <- function(a, facts, opts) {
  scheme <- .clean_scheme_vec(a, .clean_case_handling(opts), opts)
  stripped <- is.na(scheme) & !is.na(a$raw_scheme)
  scheme[stripped] <- a$raw_scheme[stripped]
  # Stage A's column is NA for an empty query too.
  a$raw_query[facts$state$query_kind == "empty"] <- ""
  out <- if (.is_whatwg(opts$url_standard)) {
    .clean_url_whatwg_vec(scheme, a, facts$state, opts)
  } else {
    .clean_url_rfc_vec(scheme, a, facts, opts)
  }
  out[stripped] <- .without_scheme(out[stripped], scheme[stripped])
  out
}

# `url` without its `scheme:`. RFC 3986 section 4.2: a relative reference whose
# first segment holds a ":" would read as a scheme (`http:javascript:alert(1)`
# as `javascript:alert(1)`), so it takes the section's "./" prefix.
.without_scheme <- function(url, scheme) {
  url <- substring(
    url, nchar(scheme, type = "bytes") + 2L, .Machine$integer.max
  )
  reads_as_scheme <- .bytes_detect(url, "^[^/?#]*:")
  url[reads_as_scheme] <- sprintf("./%s", url[reads_as_scheme])
  url
}

# The WHATWG path state removes dot segments from every list path while
# parsing, whatever `path_normalization` says, and `raw_path` is the source.
# No other path option reaches a non-special path (ADR 0012 D2).
.clean_url_whatwg_vec <- function(scheme, a, state, opts) {
  path <- a$raw_path
  is_list <- !is.na(state$path_kind) & state$path_kind != "opaque"
  path[is_list] <- .normalize_path_vec(
    path[is_list], "keep", "dot_segments", "keep", "none",
    path_identity = ".whatwg_preserve"
  )
  .serialize_whatwg_vec(
    scheme = scheme, host = a$final_host, host_kind = state$host_kind,
    authority_delimiter_present = state$authority_delimiter_present,
    path = path, path_kind = state$path_kind, query = a$raw_query,
    query_kind = state$query_kind, port = state$port,
    port_handling = opts$port_handling, port_scheme = a$raw_scheme,
    trailing_slash_handling = "none"
  )
}

# The query options still apply to a hostless HTTP(S) row. A bare "?" survives
# them unless the query is dropped; filtering out the last parameter takes the
# "?" with it.
.clean_url_rfc_vec <- function(scheme, a, facts, opts) {
  state <- facts$state
  semantic <- facts$semantic_transform_eligible
  query <- a$raw_query
  query_kind <- state$query_kind
  query[semantic] <- a$filtered_query[semantic]
  removed <- semantic & !nzchar(query) &
    (query_kind == "present" | opts$query_handling == "drop")
  query_kind[removed] <- "absent"
  # An IP literal is written as the `host` column has it, in the clean URL's
  # letter case (#88). A name stays as parsed, percent-encoding included.
  host <- a$final_host
  literal <- which(startsWith(host, "["))
  host[literal] <- .clean_rendered_host_vec(
    a, facts, .clean_case_handling(opts), opts
  )[literal]
  .serialize_rfc_generic_vec(
    scheme = scheme, host = host, host_kind = state$host_kind,
    authority_delimiter_present = state$authority_delimiter_present,
    path = .clean_rfc_path_vec(a$raw_path, facts, opts),
    rfc_path_form = state$rfc_path_form, query = query,
    query_kind = query_kind, port = state$port,
    port_handling = opts$port_handling, port_scheme = a$raw_scheme
  )
}

# `path_normalization` governs this path (RURL-rwlrcvnh): the `rfc3986` bundle
# decodes the section 6.2.2.2 triplets and then removes dot segments, a
# rootless path's included (`foo:a/../b` is `foo:/b`), and `rfc-syntax` keeps
# the source. Slash collapsing and the other path options stay off (ADR 0012
# D2). An unresolved reference keeps its dot segments.
.clean_rfc_path_vec <- function(path, facts, opts) {
  reference <- facts$route == "reference"
  if (opts$path_identity == ".rfc3986_unreserved" && any(reference)) {
    path[reference] <- .rfc_reference_path_normalize(path[reference])
  }
  if (!opts$path_normalization %in% c("dot_segments", "both")) {
    return(path)
  }
  at <- which(!reference & !is.na(path) & nzchar(path))
  dotless <- .normalize_path_vec(
    path[at], "keep", "dot_segments", "keep", "none",
    path_identity = opts$path_identity
  )
  # Where the result would start with "//" on a row with no authority, the
  # source path stays: section 3.3 forbids that path, RFC 3986 has no `/.`
  # escape for it, and `foo://p` would name a host.
  delimited <- facts$state$authority_delimiter_present[at]
  hostless <- is.na(delimited) | !delimited
  names_a_host <- hostless & startsWith(dotless, "//")
  dotless[names_a_host] <- path[at][names_a_host]
  path[at] <- dotless
  path
}

# --- Host cleaning -----------------------------------------------------------

# The host after `subdomain_levels_to_keep` and then `www_handling`, before it
# is rendered. Only the web route has one to clean: the HTTP(S) rows with a DNS
# host under `general` acceptance, and those of every accepted scheme under
# `web`, but for an opaque `ftps:` host (ADR 0012 D2; ADR 0017 D2 row 4; #70).
.cleaned_host_vec <- function(a, facts, opts) {
  host <- a$final_host
  at <- facts$route == "web" & facts$host_transform_eligible &
    facts$semantic_transform_eligible
  host[at] <- .clean_host_vec(
    host[at], a$domain[at], a$is_ip_host[at],
    opts$www_handling, opts$subdomain_levels_to_keep, opts$tld_source,
    opts$engine, opts$url_standard, opts$host_encoding
  )
  # The host `localhost` of a `file:` URL is this machine (WHATWG URL section
  # 4.4, file host state; RFC 8089 section 2), so another host never becomes it,
  # nor it another host.
  changed <- which(
    host != a$final_host & .is(.ascii_tolower(a$raw_scheme), "file")
  )
  is_local <- function(x) {
    .is(.ascii_tolower(.lookup_name_vec(x[changed])), "localhost")
  }
  undo <- changed[is_local(host) | is_local(a$final_host)]
  host[undo] <- a$final_host[undo]
  host
}

# The host with its unreserved triplets decoded, to compare it with a name: the
# host of an `rfc3986` `file:` URL holds them as written, and `%64e` is `de`
# (RFC 3986 section 6.2.2.2).
.unreserved_host_vec <- function(host) {
  at <- which(.bytes_detect(host, "%", fixed = TRUE))
  host[at] <- vapply(host[at], .web_host_pct_unreserved, "", USE.NAMES = FALSE)
  host
}

# The host the www and subdomain policies read (RURL-fobwctml). Under
# `whatwg` that is the host the WHATWG host parser defines: its domain to
# ASCII step runs UTS #46 processing, whose first step maps the input (UTS #46
# section 4, step 1), and the mapping removes the code points UTS-46 ignores,
# U+200B, U+00AD and U+FEFF among them. Phase 9 renders that same mapped form
# (`.whatwg_host_presentation_vec()`, RUL-002), so a policy reading the source
# spelling policed `<U+200B>www.com` as a host whose first label is not
# `www`, a different host from the `www.com` WHATWG records. The policies now
# run after the mapping instead: they read the `keep` rendering, which Phase 9
# maps to itself under every `host_encoding`. `rfc3986` maps a host with
# percent-encoded UTF-8 where `host_encoding` asks for its ASCII or Unicode
# form, so there the policies read that form too (RUL-046). "keep" shows the
# host as written, and so do they.
.policy_host_vec <- function(host, elig, url_standard, host_encoding) {
  if (.is_whatwg(url_standard) && any(elig)) {
    host[elig] <- .whatwg_host_presentation_vec(host[elig], "keep")
  } else {
    at <- which(elig & .bytes_detect(host, "%", fixed = TRUE))
    host[at] <- .apply_host_encoding_vec(
      host[at], host_encoding, rep(FALSE, length(at)), url_standard
    )
  }
  host
}

# Which hosts have a "www." or "www2." that only their finished name shows:
# `%EF%BC%B7ww.example.com`, whose first character is a fullwidth W. It can't be
# cut off or added to without a change of the host's spelling, so such a host
# stays as written (RUL-046).
.www_is_encoded_vec <- function(host) {
  out <- rep(FALSE, length(host))
  at <- which(.bytes_detect(host, "%", fixed = TRUE))
  at <- at[!.bytes_detect(host[at], .WWW_PREFIX)]
  out[at] <- .detects(.lookup_name_vec(host[at]), .WWW_PREFIX)
  out
}

# The host after its www prefix: the ICU caseless capture
# `^(www[0-9]*\.)(.*)`, group 2, in bytes (RURL-yqmoztoj). For rows that
# start with the prefix (the callers test it first). The prefix is spelled
# as ASCII letter classes (ADR 0019); ICU folds no other code point to "w".
# ICU's `.*` stops at the first line terminator, so the capture is cut there.
# Both steps are single scans, linear in the host.
.WWW_PREFIX <- "^[Ww][Ww][Ww][0-9]*\\."
.www_bare_host <- function(x) {
  pre_end <- .bytes_locate(x, .WWW_PREFIX)[, "end"]
  rest <- .bytes_cut(x, pre_end + 1L, .Machine$integer.max)
  stop <- .bytes_locate(rest, .ICU_TERMINATOR)[, "start"]
  cut <- !is.na(stop)
  rest[cut] <- .bytes_cut(rest[cut], 1L, stop[cut] - 1L)
  rest
}

# Whether the "www." or "www2." that starts a host is the first label of its
# registrable domain (`www.de`, `www2.com`, `www.github.io`), and so no prefix:
# without it the host is a public suffix or somebody else's name (#90). So is
# the one of a host that is a public suffix itself: the rule `*.kobe.jp` makes
# `www.kobe.jp` one, and `kobe.jp` is another site (#136). The whole suffix list
# decides, whatever `tld_source` says. Nor is it a prefix where the
# rest is no name: nothing at all, which makes `file://www./a` the local
# `file:///a`, or an IPv4 address.
.www_is_registered_vec <- function(host, elig, engine) {
  own <- rep(FALSE, length(host))
  at <- which(elig & .bytes_detect(host, .WWW_PREFIX))
  if (length(at) > 0L) {
    name <- .lookup_name_vec(host[at])
    none <- is.na(name)
    rest <- .www_bare_host(ifelse(none, .unreserved_host_vec(host[at]), name))
    decomp <- .psl_suffix_extract(
      name, "all", engine
    )
    own[at] <- .bytes_detect(rest, .NO_NAME_LEFT) |
      ifelse(is.na(decomp$registrable_domain), !is.na(decomp$suffix),
             .is(decomp$subdomain, ""))
  }
  own
}
.NO_NAME_LEFT <- "^(?:\\.*|[0-9]+(?:\\.[0-9]+){3}\\.?)\\z"

# Subdomains go first, so that the rule for `www.` sees the host that is left:
# `blog.www.example.com` can become `www.example.com`, and `blog.example.com` a
# bare domain (#136).
.clean_host_vec <- function(host, domain, is_ip_host, www_handling,
                            subdomain_levels_to_keep, tld_source, engine,
                            url_standard, host_encoding = "keep") {
  trimmed <- .apply_subdomain_policy_vec(
    host, domain, subdomain_levels_to_keep, is_ip_host, engine, url_standard,
    tld_source, host_encoding
  )
  .apply_www_policy_vec(
    trimmed, www_handling, is_ip_host, engine, url_standard, tld_source,
    host_encoding
  )
}

# Phase 6 (vector): apply the www-prefix policy to (non-IP) hosts. A host whose
# registrable domain starts with the prefix stays (`.www_is_registered_vec()`).
# Under `whatwg` every policy but "none" reads the UTS-46-mapped host
# (`.policy_host_vec()`, RURL-fobwctml).
.apply_www_policy_vec <- function(raw_host, www_handling, is_ip_host,
                                  engine = NULL, url_standard = "whatwg",
                                  tld_source = "all", host_encoding = "keep") {
  final_host <- raw_host
  elig <- !is_ip_host & !is.na(raw_host) & raw_host != ""
  if (!any(elig) || www_handling == "none") {
    return(final_host)
  }
  raw_host <- .policy_host_vec(raw_host, elig, url_standard, host_encoding)
  final_host <- raw_host
  elig <- elig & !.www_is_registered_vec(raw_host, elig, engine) &
    !.www_is_encoded_vec(raw_host)

  if (www_handling == "strip") {
    final_host[elig] <- .strip_www_vec(raw_host[elig], engine)
  } else if (www_handling == "keep") {
    lower <- .ascii_tolower(raw_host)
    has_www <- .bytes_detect(lower, "^www[0-9]*\\.")
    has_www[is.na(has_www)] <- FALSE
    hw <- elig & has_www
    no_www <- elig & !has_www
    if (any(hw)) {
      final_host[hw] <- paste0("www.", .www_bare_host(raw_host[hw]))
    }
    final_host[no_www] <- .add_www_vec(raw_host[no_www], engine, tld_source)
  } else if (www_handling == "if_no_subdomain") {
    final_host[elig] <- .apply_www_if_no_subdomain_vec(
      raw_host[elig], engine, tld_source
    )
  }
  final_host
}

# Hosts with a "www." in front, where it names no other site: a host stays as it
# is where its registrable domain would change or the result would be a public
# suffix. The rules `*.kobe.jp` and `*.mm` make suffixes of `www.kobe.jp` and
# `www.mm`, and `www.co.uk` is a domain of its own, not a part of `co.uk`
# (#143). `tld_source` decides, so that "icann" gives
# `github.io` its `www.` (#93). "private" knows no `co.uk`, so the whole list
# decides there.
.add_www_vec <- function(host, engine, tld_source) {
  if (length(host) == 0L) {
    return(host)
  }
  with_www <- paste0("www.", host)
  domain <- function(x) {
    parts <- .psl_suffix_extract(
      .lookup_name_vec(x),
      if (identical(tld_source, "icann")) "icann" else "all", engine
    )
    out <- parts$registrable_domain
    # No domain: "" without a suffix that the list knows, else the suffix.
    bare <- is.na(out)
    out[bare] <- parts$suffix[bare]
    out[is.na(out)] <- ""
    out
  }
  same <- domain(host) == domain(with_www)
  host[same] <- with_www[same]
  host
}

# Hosts without any `www.` in front, but for the one that belongs to the
# registrable domain or the suffix (`www.www.de` is `www.de`). Those hold two
# such labels at most (`www.www.kobe.jp`), so of a longer row all but two go at
# once, and the suffix list is asked twice at most.
.strip_www_vec <- function(host, engine) {
  prefix <- "[Ww][Ww][Ww][0-9]*\\."
  host <- .bytes_replace(
    host, sprintf("^(?:%1$s(?=%1$s%1$s))++", prefix), ""
  )
  at <- which(.bytes_detect(host, .WWW_PREFIX))
  while (length(at) > 0L) {
    host[at] <- .bytes_replace(host[at], .WWW_PREFIX, "")
    at <- at[.bytes_detect(host[at], .WWW_PREFIX)]
    at <- at[!.www_is_registered_vec(host[at], rep(TRUE, length(at)), engine)]
  }
  host
}

# Phase 6 (www_handling = "if_no_subdomain", vector): add a leading "www." only
# when the host is itself an apex (registrable domain with no subdomain labels)
# by the suffixes that `tld_source` counts (#93).
# The STRUCTURAL decision uses pslr's canonical decomposition (batched over the
# eligible hosts) so an A-label host and its Unicode equivalent take the same
# branch, and so does a percent-encoded one, which is decoded for the question
# (#109); the emitted host keeps the input spelling (candidate_host). Under
# `whatwg` that input is already the UTS-46-mapped host (`.policy_host_vec()`,
# applied by the caller, RURL-fobwctml), so this helper takes no selector.
.apply_www_if_no_subdomain_vec <- function(raw_host, engine = NULL,
                                           tld_source = "all") {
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

  decomp <- .psl_suffix_extract(
    .lookup_name_vec(host_for_domain_check), tld_source, engine
  )
  derived_domain <- decomp$registrable_domain
  derived_subdomain <- decomp$subdomain

  no_derived_domain <- is.na(derived_domain) | derived_domain == ""
  # Apex iff the canonical decomposition has no subdomain labels.
  host_equals_domain <- !is.na(derived_subdomain) & derived_subdomain == ""

  cand_has_www <- cw

  result <- candidate_host
  add_www <- !no_derived_domain & host_equals_domain & !cand_has_www
  result[add_www] <- .add_www_vec(candidate_host[add_www], engine, tld_source)
  result
}

# Phase 8 (vector): keep only the requested number of subdomain levels, counted
# from the domain that `tld_source` gives, as in `domain` (#93). Only
# runs when subdomain_levels_to_keep is non-NULL. The STRUCTURAL decomposition
# is batched over the eligible hosts, percent-encoded ones decoded for it
# (#109); the (variable-length) label reconstruction (`.trim_subdomain()`) runs
# via vapply on the affected hosts only.
.apply_subdomain_policy_vec <- function(final_host, domain,
                                        subdomain_levels_to_keep, is_ip_host,
                                        engine = NULL,
                                        url_standard = "whatwg",
                                        tld_source = "all",
                                        host_encoding = "keep") {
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
  fh <- .policy_host_vec(
    final_host[idx], rep(TRUE, length(idx)), url_standard, host_encoding
  )
  lower <- .ascii_tolower(fh)
  # `startsWith()`, not stri_startswith_fixed(), which reads past a U+FEFF
  # that starts its input (see .starts_with_bom()): "<U+FEFF>www." read as the
  # www prefix, and stri_sub() then cut the mark off with it. The mark-led
  # label is a subdomain label like its U+200B twin's (RURL-opwjlnla). A row
  # that passes starts with "www.", four bytes, which the byte cut drops.
  # A numbered one such as "www2." is no level either, and becomes "www." where
  # a label behind it goes (#136), unless it belongs to the registrable domain.
  has_www_prefix <- startsWith(lower, "www.")
  has_www_prefix[is.na(has_www_prefix)] <- FALSE
  numbered <- .has_numbered_www(fh, engine)
  has_www_prefix <- has_www_prefix | numbered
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
    host_part[has_www_prefix] <- .bytes_replace(
      fh[has_www_prefix], .WWW_PREFIX, ""
    )
  }

  subdomain <- .psl_suffix_extract(
    .lookup_name_vec(host_part), tld_source, engine
  )$subdomain
  # base strsplit keeps the documented trailing-empty behavior (see ADR 0005).
  levels <- lengths(strsplit(subdomain, ".", fixed = TRUE))
  act <- which(!is.na(subdomain) & nzchar(subdomain) &
                 !(bom_www & subdomain_levels_to_keep >= levels) &
                 !.www_is_encoded_vec(fh))
  if (length(act) > 0L) {
    trimmed <- vapply(act, function(j) {
      .trim_subdomain(host_part[j], levels[j], subdomain_levels_to_keep)
    }, "", USE.NAMES = FALSE)
    whole <- .ascii_tolower(trimmed) == .ascii_tolower(host_part[act])
    # Where the levels that are left start with a "www." of their own, that one
    # is the prefix (#146). With no level left it belongs to the domain.
    own_www <- subdomain_levels_to_keep > 0 & !whole &
      (.detects(trimmed, .WWW_PREFIX) | .www_is_encoded_vec(trimmed))
    trims <- !(numbered[act] & whole)
    prefix <- ifelse(has_www_prefix[act] & !own_www, "www.", "")
    act <- act[trims]
    fh[act] <- paste0(prefix, trimmed)[trims]
  }

  final_host[idx] <- fh
  final_host
}

# Which hosts start with a "www2." that is a prefix.
.has_numbered_www <- function(host, engine) {
  numbered <- .detects(host, "^[Ww][Ww][Ww][0-9]+\\.")
  numbered & !.www_is_registered_vec(host, numbered, engine)
}

# A host with only the last `keep` of the `levels` labels in front of its
# registrable domain. Those levels are counted in the decoded host, where a
# label as written can hold several: `a%E3%80%82b` is the two labels "a" and "b"
# (#109). A label as written goes only where all it holds goes, so one that
# reaches into the registrable domain stays whole. The labels of that domain
# are lowercased; the kept ones before it keep their spelling.
.trim_subdomain <- function(host, levels, keep) {
  labels <- strsplit(host, ".", fixed = TRUE)[[1L]]
  ends <- .label_ends(labels)
  in_front <- sum(ends <= levels)
  if (in_front == length(labels)) {
    return(host)
  }
  registrable <- seq_along(labels) > in_front
  labels[registrable] <- .pct_hex_upper(.ascii_tolower(labels[registrable]))
  kept <- labels[ends > levels - min(levels, keep)]
  # The split drops the empty label of a root dot. `h.com.` and `h.com` are two
  # hosts, so the dot stays (#92).
  paste0(paste(kept, collapse = "."), if (endsWith(host, ".")) ".")
}

# Where each label as written ends in the decoded host, counted in its labels.
.label_ends <- function(labels) {
  if (!any(.bytes_detect(labels, "%", fixed = TRUE))) {
    return(seq_along(labels))
  }
  decoded <- .bytes_replace(
    .psl_annotation_host_vec(labels), .UTS46_FULL_STOP_VARIANTS, ".", all = TRUE
  )
  cumsum(lengths(.split_host_labels(decoded)))
}

# --- Query filter -------------------------------------------------------------

# Query-filter (vector): map the scalar query engine (._filter_query_params,
# path-query.R) over each row's raw query, returning what is left of it
# WITHOUT a leading "?" per row -- or "" where nothing survives or the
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
    denylist_source = opts$denylist_source,
    url_standard = opts$url_standard,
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
# `query` is a per-row query WITHOUT a leading "?" (from
# .filter_query_vec); "" means no query for that row. It is appended AFTER the
# cased scheme/host/path because query values are case-exempt (see
# .clean_url_web_vec). NULL `query` (the phase unit tests) appends nothing, so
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

  # Body encoding, by mask: the byte encoders are vectorized (R/path-query.R),
  # so each path kind is one encoder call.
  path_body <- character(n)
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

  guard <- .whatwg_path_guard_vec(path, list_rows, host_kind)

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
