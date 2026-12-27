# URL parsing: public parse functions and the two-stage engine.

#' Read one URL into its parts
#'
#' Returns every part of one URL, its clean form and a status, as a list. For a
#' vector of URLs use [safe_parse_urls()], which returns a data frame. For one
#' part use its own function, such as [get_host()]; for the clean URL alone,
#' [get_clean_url()].
#'
#' @section Which options matter:
#' Start without any, or with `profile = "seo"` for the clean URL that suits
#' most reports. The options fall into groups, and each argument below starts
#' with its group:
#'
#' * **Cleaning** changes `clean_url` only. The other parts always describe the
#'   URL you gave. Some of these options work on http and https URLs only,
#'   unless `scheme_acceptance = "web"`.
#' * **What to let in** decides which strings are read at all.
#' * **Display** changes how international names and paths are spelled.
#' * **Domain list** decides where the registered domain starts.
#' * **Standard** decides how the URL is read.
#'
#' [rurl_options] explains them group by group.
#'
#' @param url One URL. For a vector use [safe_parse_urls()].
#' @param protocol_handling **Cleaning.** The scheme of the clean URL. It has no
#'   effect in a function that doesn't return one. `"keep"` (default) leaves it
#'   as read. `"https"` or `"http"` writes that scheme on every http and https
#'   URL, and `"strip"` leaves it off them. `"none"` leaves off only the scheme
#'   that rurl added to `example.com/a`. Other schemes, such as `ftp:`, stay.
#' @param www_handling **Cleaning.** The `www.` of the clean URL, and numbered
#'   ones such as `www2.`. `"none"` (default) leaves it, `"strip"` removes it,
#'   `"add"` adds it, and `"if_no_subdomain"` adds it to a bare domain such as
#'   `example.com` only. A `www.` that belongs to the registered domain, as in
#'   `www.de`, always stays, and none is added where it would name another
#'   site, as in front of `co.uk`.
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count. `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @param case_handling **Cleaning.** The letter case of the clean URL.
#'   `"lower_host"` (default) writes the scheme and host in lower case and
#'   leaves the path. `"lower"` and `"upper"` change the path too, but not the
#'   query. `"keep"` needs `profile = "rfc-syntax"`.
#' @param trailing_slash_handling **Cleaning.** The slash at the end of the
#'   path. `"none"` (default) leaves it, `"strip"` removes it, also from
#'   `https://example.com/`, and `"add"` adds a missing one.
#' @param index_page_handling **Cleaning.** `"strip"` removes an index page such
#'   as `index.html` or `default.aspx` from the end of the path: `/a/index.html`
#'   becomes `/a/`. [rurl_options] lists the names. `"keep"` is the default.
#' @param path_normalization,path_normalisation **Cleaning.** `"both"` writes
#'   repeated slashes in the path as one. Otherwise leave it out: the steps `.`
#'   and `..` are resolved anyway, so `"dot_segments"` changes nothing, and
#'   `"none"` and `"collapse_slashes"` are an error without
#'   `profile = "rfc-syntax"`. Both spellings of the argument name work; use
#'   one.
#' @param scheme_relative_handling **What to let in.** How to read
#'   `//example.com/p`. `"https"` or `"http"` supplies that scheme. With
#'   `"keep"` (default) the string has no scheme, and only RFC 3986 accepts it.
#'   `"error"` refuses it under both standards.
#' @param subdomain_levels_to_keep **Cleaning.** How many subdomains the clean
#'   URL keeps, counted from the registered domain. `NULL` (default) keeps all,
#'   `0` none, and `1` turns `a.b.example.com` into `b.example.com`. A `www.` in
#'   front is not counted; `www_handling` decides about it.
#' @param host_encoding **Display.** How to write an international host, in the
#'   clean URL and in the host, domain and suffix columns. `"keep"` (default) is
#'   the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @param path_encoding **Display.** How to write escapes in the path. `"keep"`
#'   (default) leaves them. `"decode"` makes the path readable, except where
#'   that would change its meaning: `%2F` stays. `"encode"` escapes accents and
#'   spaces in the clean URL too.
#' @param query_handling **Cleaning.** The query of the clean URL, for http and
#'   https (see `scheme_acceptance` for others). `"drop"` (default) removes it.
#'   `"filter"` drops known trackers, such as `utm_source` and `gclid`, and
#'   keeps the rest. `"allow"` keeps only the parameters named in `params_keep`.
#'   `"keep"` keeps all.
#' @param params_keep **Cleaning.** Parameter names, where `*` stands for any
#'   text. With `"allow"`, the only ones to keep. With `"filter"`, trackers to
#'   keep after all.
#' @param params_drop **Cleaning.** More parameter names for `"filter"` to drop,
#'   such as `"ref*"`.
#' @param sort_params **Cleaning.** `TRUE` sorts the parameters by name, so that
#'   their order makes no difference. Default `FALSE`.
#' @param empty_param_handling **Cleaning.** `"drop"` removes parameters without
#'   a value, such as `?ref=`. `"keep"` is the default.
#' @param params_case_sensitive **Cleaning.** `TRUE` makes the case of parameter
#'   names count in `params_keep`, `params_drop` and the list of trackers.
#'   Default `FALSE`.
#' @param decode_plus **Cleaning.** `TRUE` reads a `+` in the value of a
#'   parameter as a space, as search pages write it, and the clean URL has `%20`
#'   there. `FALSE` (default) leaves the `+`. A value with a `%` that starts no
#'   escape, as in `100%+x`, stays as written.
#' @param port_handling **Cleaning.** The port of the clean URL. `"exclude"`
#'   (default) and `"strip_all"` remove every port, so that
#'   `https://example.com:8080/` and `https://example.com/` become one although
#'   they are two sites. `"strip_default"` removes only a port that the scheme
#'   implies, such as `:443` on https. `"keep"` leaves the port as written.
#'   With `profile = "seo"`, an http URL that shows a port stays http, unless
#'   you name `protocol_handling` too.
#' @param scheme_policy **What to let in.** What to do with `example.com/a`,
#'   which has no scheme. `"require"` (default) reads it as the standard does:
#'   WHATWG refuses it, and RFC 3986 finds a path and no host. `"infer"` reads
#'   it as `http://example.com/a`.
#' @param scheme_acceptance **What to let in.** `"general"` (default) reads
#'   every scheme, `mailto:` and `tel:` included. `"web"` reads only http,
#'   https, ftp, ftps and file, and refuses the rest. The cleaning options for
#'   `www.`, path and query, which otherwise work on http and https only, then
#'   work on all five.
#' @param url_standard **Standard.** `"whatwg"` (default) reads a URL as
#'   browsers do. `"rfc3986"` follows the older general grammar. `NULL` means
#'   `"whatwg"`. See `vignette("url-standard")`.
#' @param engine **Domain list.** `NULL` (default) uses the current Public
#'   Suffix List of \pkg{pslr}. Pass a `pslr::psl_engine()` to use another list.
#'   An engine works only in the R process that made it.
#' @param profile **Start here.** A named set of options. `"seo"` (or
#'   `"canonical"`) gives one tidy URL per page: https, no `www.`, no trailing
#'   slash, no index page, no query and no port. `"browser"` also reads what
#'   people type into an address bar, `"whatwg"` is the default reading, and
#'   `"rfc-syntax"` reads by RFC 3986 and changes nothing. An option you name
#'   wins over the profile. [url_profile()] lists what a profile sets.
#' @param credential_handling **Cleaning.** A user name or password in the URL
#'   (`https://user:pw@example.com/`) doesn't appear in the clean URL. `"strip"`
#'   (default) removes it. `"reject"` gives `NA` for such a URL.
#'   [get_clean_url()] says which special addresses keep one.
#' @param missing_scheme **What to let in.** For URLs without a scheme.
#'   `"https"` or `"http"` reads `example.com/a` and `//example.com/a` as if
#'   that scheme stood in front of them. `NULL` (default) leaves them as they
#'   are, and most functions give `NA` for them. Use it for a list of web
#'   addresses only: `tel:123` would become the host `tel` with the port 123. It
#'   replaces `scheme_policy` and `scheme_relative_handling`, so naming one of
#'   those too is an error, and it wins over a profile.
#' @return A named list:
#'   \describe{
#'     \item{`original_url`}{The string you gave.}
#'     \item{`scheme`}{Such as `"https"`.}
#'     \item{`host`}{Such as `"www.example.com"`.}
#'     \item{`port`}{An integer. `NA` where none is written and, under WHATWG,
#'       for a port that the scheme implies (`:80` on http). Under RFC 3986 a
#'       port above 2147483647 does not fit an R integer and makes the URL an
#'       error.}
#'     \item{`path`}{With the escapes the standard writes: a space is `%20`.}
#'     \item{`query`, `fragment`}{Without the `?` and `#`, never decoded. `NA`
#'       where absent or empty; [get_query()] and [get_fragment()] tell the two
#'       apart. Under WHATWG with the standard's escapes, under RFC 3986 as
#'       written.}
#'     \item{`user`, `password`}{Never decoded. `NA` where absent or empty.}
#'     \item{`domain`}{The registered domain, such as `"example.co.uk"`. `NA`
#'       for an IP address, an unknown suffix or a name that pslr doesn't
#'       accept. See [get_domain()].}
#'     \item{`tld`}{The public suffix, such as `"co.uk"`.}
#'     \item{`domain_ascii`, `domain_unicode`, `tld_ascii`, `tld_unicode`}{The
#'       same two in both spellings, whatever `host_encoding` says.}
#'     \item{`is_ip_host`}{`TRUE` if the host is an IP address.}
#'     \item{`clean_url`}{What [get_clean_url()] returns for the same options.
#'       Without a profile: scheme, host and path. `NA` for a URL that can't be
#'       read.}
#'     \item{`parse_status`}{How the reading went:
#'       \itemize{
#'         \item `"ok"`; `"ok-ftp"` for ftp and ftps; `"ok-scheme-relative"` for
#'           `//host` under RFC 3986.
#'         \item `"warning-no-tld"`: the host has no public suffix, such as
#'           `localhost`. `"warning-invalid-tld"`: its ending is not on the
#'           list. `"warning-public-suffix"`: the host is itself a suffix, such
#'           as `co.uk`. The URL is read in all three cases.
#'         \item `"warning-userinfo"`: a string such as `user@example.com`, read
#'           with `missing_scheme` or `scheme_policy = "infer"`. It may be an
#'           email address, so `clean_url` is `NA`.
#'         \item `"error"`: not a URL under this standard, or not let in.
#'       }}
#'   }
#'   `NULL` for a string that can't be read or is not let in.
#' @seealso [safe_parse_urls()] for a vector, [rurl_options] for every option,
#'   [get_clean_url()], [serialize_url()].
#' @importFrom utils tail
#' @keywords internal
#' @export
#' @examples
#' p <- safe_parse_url("https://www.Example.com:8080/Path/?q=1#top")
#' p$host
#' p$port
#' p$query
#' p$clean_url
#'
#' # Options for cleaning change clean_url, not the parts.
#' p <- safe_parse_url("http://www.example.com/a/index.html", profile = "seo")
#' p$host
#' p$clean_url
#'
#' # A string without a scheme is refused, unless you say how to read it.
#' safe_parse_url("example.com/a")
#' safe_parse_url("example.com/a", missing_scheme = "https")$host
safe_parse_url <- function(url,
                           protocol_handling = c(
                             "keep", "none", "strip", "http", "https"
                           ),
                           www_handling = c(
                             "none", "strip", "add", "if_no_subdomain"
                           ),
                           tld_source = c("all", "private", "icann"),
                           case_handling = c(
                             "lower_host", "keep", "lower", "upper"
                           ),
                           trailing_slash_handling = c("none", "add", "strip"),
                           index_page_handling = c("keep", "strip"),
                           path_normalization = c(
                             "none", "collapse_slashes", "dot_segments", "both"
                           ),
                           scheme_relative_handling = c(
                             "keep", "http", "https", "error"
                           ),
                           subdomain_levels_to_keep = NULL,
                           host_encoding = c("keep", "idna", "unicode"),
                           path_encoding = c("keep", "encode", "decode"),
                           query_handling = c(
                             "drop", "filter", "allow", "keep"
                           ),
                           params_keep = NULL,
                           params_drop = NULL,
                           sort_params = FALSE,
                           empty_param_handling = c("keep", "drop"),
                           params_case_sensitive = FALSE,
                           decode_plus = FALSE,
                           port_handling = c(
                             "exclude", "keep", "strip_default", "strip_all"
                           ),
                           scheme_policy = c("require", "infer"),
                           scheme_acceptance = c("general", "web"),
                           url_standard = "whatwg",
                           engine = NULL,
                           profile = NULL,
                           credential_handling = c("strip", "reject"),
                           path_normalisation = NULL,
                           missing_scheme = NULL) {
  opts <- do.call(
    .parse_options, .caller_args(environment(), ready = .check_one_url(url))
  )
  ._safe_parse_url_scalar(url, opts)
}

# Enforce scalar input to keep behavior explicit and predictable.
.check_one_url <- function(url) {
  if (length(url) != 1) {
    stop(
      "safe_parse_url() expects a single URL. Use safe_parse_urls() for",
      " vectors.",
      call. = FALSE
    )
  }
}

# Vectorized wrapper for safe_parse_url
# Returns a data.frame for easy downstream use
#' Read URLs into a data frame of parts
#'
#' One row per URL, one column per part, plus the clean URL and a status. Use it
#' to look at the parts of many URLs, or to compare rurl with another parser. If
#' you need one part, its own function is shorter: [get_host()], [get_domain()],
#' [get_path()] and so on.
#'
#' @inheritSection safe_parse_url Which options matter
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A data frame with one row per URL and the columns `original_url`,
#'   `scheme`, `host`, `port`, `path`, `query`, `fragment`, `user`, `password`,
#'   `domain`, `tld`, `domain_ascii`, `domain_unicode`, `tld_ascii`,
#'   `tld_unicode`, `is_ip_host`, `clean_url` and `parse_status`.
#'   The port is an integer, and the query isn't decoded. [safe_parse_url()]
#'   describes each column.
#'
#'   A URL that can't be read has `NA` in its parts and `"error"` in
#'   `parse_status`. A missing part is `NA`. An empty query or fragment is `NA`
#'   too; [get_query()] and [get_fragment()] tell the two apart. Names on `url`
#'   are dropped.
#' @seealso [get_clean_url()] for the clean URL alone, [serialize_url()] for the
#'   whole URL as the standard writes it, [rurl_options] for every option.
#' @export
#' @examples
#' u <- c("https://www.example.co.uk:8080/a?x=1#top", "http://example.com:80/",
#'        "example.com")
#' p <- safe_parse_urls(u)
#' p[c("host", "port", "path", "query", "domain", "parse_status")]
#'
#' # The clean URL beside the original.
#' safe_parse_urls(u, profile = "seo")[c("original_url", "clean_url")]
safe_parse_urls <- function(url,
                            protocol_handling = c(
                              "keep", "none", "strip", "http", "https"
                            ),
                            www_handling = c(
                              "none", "strip", "add", "if_no_subdomain"
                            ),
                            tld_source = c("all", "private", "icann"),
                            case_handling = c(
                              "lower_host", "keep", "lower", "upper"
                            ),
                            trailing_slash_handling = c(
                              "none", "add", "strip"
                            ),
                            index_page_handling = c("keep", "strip"),
                            path_normalization = c(
                              "none", "collapse_slashes", "dot_segments", "both"
                            ),
                            scheme_relative_handling = c(
                              "keep", "http", "https", "error"
                            ),
                            subdomain_levels_to_keep = NULL,
                            host_encoding = c("keep", "idna", "unicode"),
                            path_encoding = c("keep", "encode", "decode"),
                            query_handling = c(
                              "drop", "filter", "allow", "keep"
                            ),
                            params_keep = NULL,
                            params_drop = NULL,
                            sort_params = FALSE,
                            empty_param_handling = c("keep", "drop"),
                            params_case_sensitive = FALSE,
                            decode_plus = FALSE,
                            port_handling = c(
                              "exclude", "keep", "strip_default", "strip_all"
                            ),
                            scheme_policy = c("require", "infer"),
                            scheme_acceptance = c("general", "web"),
                            url_standard = "whatwg",
                            engine = NULL,
                            profile = NULL,
                            credential_handling = c("strip", "reject"),
                            path_normalisation = NULL,
                            missing_scheme = NULL) {
  opts <- do.call(.parse_options, .caller_args(environment()))

  # Coerce factors to their labels up front so factor input parses as the
  # character strings it represents rather than falling through to the
  # non-character branch below and yielding an all-error row.
  if (is.factor(url)) {
    url <- as.character(url)
  }

  # Input names are not data (RURL-vhdsqaln). `data.frame()` promotes the names
  # of its first named component to row.names, so a named `url` reached the
  # result frame as its row names -- where they read as though they were a
  # column and silently survive into joins and downstream frames. The accessors
  # already strip names via unname() (R/accessors.R:99,107); stripping once
  # here, ahead of BOTH the character fast path and the list path, makes the
  # agree with them instead of the surface disagreeing with itself. Guarded so
  # the overwhelmingly common unnamed input keeps its zero-copy fast path.
  # Values, order, length and NA-ness are untouched; only the names attribute
  # goes, so an unnamed input is byte-identical to before.
  if (!is.null(names(url))) {
    url <- unname(url)
  }

  if (length(url) == 0) {
    return(.spu_empty_result())
  }

  # Coerce to a character vector to parse and, separately, the original_url
  # column. A non-character element (or a non-scalar list element) is not
  # parseable -- it becomes NA for the engine (an "error" row), exactly as the
  # scalar pipeline returned NULL for it -- but its original_url is still the
  # coerced input string. This preserves the historical column semantics without
  # a per-URL loop.
  if (is.character(url)) {
    # Fast path: a plain character vector needs no per-element coercion --
    # every element is already a length-1 character (NA included), so both the
    # original_url column and the parse input equal the input verbatim. This is
    # the overwhelmingly common shape and keeps the warm/duplicate path O(1) per
    # element instead of two vapply() closures over the whole vector.
    original_url_vec <- url
    parse_input <- url
  } else {
    urls_list <- as.list(url)
    original_url_vec <- vapply(urls_list, .spu_coerce_original, character(1))
    parse_input <- vapply(
      urls_list,
      function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
      character(1)
    )
  }

  # De-duplicate + memoize at the unique-URL level: unique parse inputs are
  # parsed once (with cross-call reuse via the full_parse cache), then expanded
  # back to every row. Duplicates cost only the match() inside
  # ._parse_urls_cached(). original_url is restored per row afterwards so it
  # reflects the input element even for duplicates / NA / non-character rows.
  field_names <- vapply(.spu_result_fields, function(f) f$name, character(1))
  # ._parse_urls_cached() prepares its own copy of the input (the one input
  # boundary, .prepare_url_input()); nothing here reads `parse_input` beside it.
  cols <- ._parse_urls_cached(parse_input, opts)
  cols <- cols[field_names]
  cols$original_url <- original_url_vec
  cols$stringsAsFactors <- FALSE
  do.call(data.frame, cols)
}

# Empty (zero-row) result data.frame with the canonical column set/types.
.spu_empty_result <- function() {
  cols <- lapply(.spu_result_fields, function(f) f$template[0])
  names(cols) <- vapply(.spu_result_fields, function(f) f$name, character(1))
  cols$stringsAsFactors <- FALSE
  do.call(data.frame, cols)
}

# Output-side counterpart of .mark_host_utf8(): declare (not convert) every
# CHARACTER component of an assembled result as UTF-8, so what rurl RETURNS
# carries the same encoding contract as what it parses. Without it, components
# handed back from `pslr` / `punycoder` (domain / tld / *_ascii / *_unicode) and
# the host-derived strings arrive marked "unknown" (native bytes), so in a
# non-UTF-8 session they print wrong and `identical()` / joins on `domain` stay
# locale-dependent. Applied UNIFORMLY to every character component rather than
# only the ones that can carry non-ASCII: R ignores an encoding mark on a pure
# ASCII string (`Encoding()` stays "unknown"), so marking the ASCII-by-
# construction components (parse_status, *_ascii, scheme) is a literal no-op,
# and uniformity avoids the bug this fixes -- a component marked in one accessor
# and native in another. Non-character components (port, is_ip_host) are left
# alone. Values, NA-ness, length, order, names and types are untouched.
.mark_result_utf8 <- function(res) {
  for (nm in names(res)) {
    if (is.character(res[[nm]])) {
      res[[nm]] <- .mark_host_utf8(res[[nm]])
    }
  }
  res
}

# Coerce one input element to the scalar `original_url` value: NA for missing
# or non-scalar inputs, the string itself for a length-1 character, else
# as.character().
#
# The `length(u) != 1L` guard is load-bearing for a character vector
# (RURL-ksozrswe): without it a list element of length > 1 was returned
# verbatim, so the caller's `vapply(..., character(1))` aborted the WHOLE call
# with base R's untyped "values must be length 1" message. A list element of the
# wrong length is bad DATA, not a contract violation, so it must recover
# row-locally as an error row (P1.1 §3.4), as every other non-scalar shape does
# -- NULL, length 0, and a non-character vector of length > 1 -- rather than as
# an invented deparsed or collapsed string.
.spu_coerce_original <- function(u) {
  if (length(u) != 1L || !is.atomic(u) || is.na(u)) {
    return(NA_character_)
  }
  if (is.character(u)) u else as.character(u)
}

# Build Stage A memoization cache keys for a vector of URLs from validated
# options. Stage A is the option-INDEPENDENT parse core (RURL-dkwrebdt), so the
# key covers ONLY the options that actually change that core: the two scheme
# policies that decide what the web parser is handed (protocol_handling,
# scheme_relative_handling), and the PSL section (tld_source). Every
# other option (case, trailing slash, index page, path normalization, path/host
# encoding, www, subdomain levels, and all query options) is a pure Stage-B
# presentation transform and is deliberately EXCLUDED, so profiles differing
# only in presentation share one cache entry. In particular the query engine
# (query_handling / params_keep / params_drop / sort_params /
# empty_param_handling / params_case_sensitive / decode_plus) reads only the
# cached raw query and shapes clean_url in Stage B, which is recomputed on every
# call -- so there is no memoized clean_url to go stale and the query options
# need not enter the key. (The PRD's self-delimiting cache-key serializer for
# the vector query options predates the parse/present split (RURL-dkwrebdt) that
# made clean_url a never-cached Stage-B output; it is obsolete here.) Single
# source of the field set, order, separator, and Unicode escaping so the key
# format cannot drift across call sites.
# Stable cache-key token for the per-request pslr engine (RURL-mhibnqbd). The
# Stage-A parse core caches the PSL decomposition (domain/TLD in both
# spellings), so an engine that resolves those against a DIFFERENT Public Suffix
# List MUST key a distinct cache entry -- otherwise a second call under another
# engine would reuse the first engine's memoized domain/TLD (a silent
# correctness bug). NULL is the session's default list, which
# `pslr::psl_use()` changes (#65). Both are keyed by the identity of their list
# (the sha256 of its content), so two engines over the same list, or an engine
# and the default, share a cache entry (correct: identical PSL output) while
# different lists never collide. A pslr that cannot name the default list gives
# "" for it (`.psl_default_identity()`), and its answers stay cached until
# rurl_clear_caches(). If a future pslr drops the engine's field, fall back to
# the matcher's external-pointer address: per-object-unique and stable for the
# object's lifetime, so it can never produce a cross-engine stale hit (only less
# cross-object sharing).
.engine_cache_token <- function(engine) {
  if (is.null(engine)) {
    return(.psl_default_identity())
  }
  id <- .catch_error(engine[["snapshot"]][["identity"]], function(e) NULL)
  if (.is_one_string(id)) {
    return(id)
  }
  paste0(
    "engine-ptr:",
    paste(utils::capture.output(print(engine[["matcher"]])), collapse = "")
  )
}

.parse_cache_keys <- function(urls, opts) {
  # url_standard is Stage-A-affecting (RURL-luwvkwhd, PRD §5.1): it changes IP
  # detection / host rejection / final host in Stage A, so it MUST enter the key
  # or a second call under a different standard would return a stale cached host
  # (AC #9). Option (a) from the PRD: one extra cache entry per URL per standard
  # actually used. opts$url_standard always names a standard (NULL reads as
  # "whatwg" before it reaches opts, ADR 0020 D4).
  # Inference changes the parser input, so it must enter the cache key, and so
  # must the scheme it supplies.
  # scheme_acceptance is Stage-A-affecting (ADR 0012 D3): under "web" a
  # scheme-bearing input outside the curated allowlist is folded into the
  # reject set in Phase 1, whereas "general" admits it. So it changes which
  # rows survive Stage A and MUST enter the key, or a second call under a
  # different acceptance would reuse a stale cached row.
  # fixup_posture is Stage-A-affecting (RURL-jynceqrj, ADR 0012 Layer 6a):
  # under "browser" the bounded string fixer rewrites the input (outer trim,
  # `;`->`:`, `://` insertion, the leading-`/` file guess) BEFORE the parser
  # sees it, so a fixed parse
  # produces a different parser input than the unfixed one. It MUST enter the
  # key, or a
  # fixed parse would collide with an unfixed cached row (PRD Part 1).
  # engine is Stage-A-affecting (RURL-mhibnqbd): it resolves the memoized PSL
  # decomposition against a specific list, so it MUST enter the key or a second
  # call under a different engine, or after `pslr::psl_use()`, would reuse a
  # stale cached domain/TLD (see .engine_cache_token()).
  cache_key <- paste(urls, opts$protocol_handling,
    opts$tld_source, opts$scheme_relative_handling,
    opts$url_standard, opts$scheme_policy, opts$scheme_acceptance,
    opts$inferred_scheme, opts$fixup_posture, .engine_cache_token(opts$engine),
    sep = "\x1F"
  )
  # No enc2utf8()/escape here: enc2utf8() transcodes *from the session locale*,
  # so the same URL could yield a different key under LC_ALL=C than under a
  # UTF-8 session. The ASCII-safe, locale-invariant, injective rendering of a
  # cache key is derived once in the cache layer itself (.cache_key_ascii(),
  # cache.R), which is the single seam every cache accessor goes through — so
  # this key is returned as-is and never used as an environment name directly.
  cache_key
}

# Internal scalar helper that handles caching and calls the shared cached
# vector path (n = 1). Receives the validated `opts` list (from
# .parse_options()) and reuses it directly. Returns NULL for a NULL-equivalent
# row (invalid / rejected / parse failure) or the row as a named list
# (byte-identical to the historical scalar output).
._safe_parse_url_scalar <- function(url, opts) {
  # Early return for invalid input (never cached, matching the historical
  # scalar pipeline that returned NULL for these before touching the cache).
  if (is.factor(url)) {
    url <- as.character(url)
  }
  if (is.na(url) || !is.character(url)) {
    return(NULL)
  }
  # The funnel prepares its own copy; this early return reads `url` too, so it
  # reads the prepared one (RURL-cwzickqy). A bytes-marked element prepares to
  # NA, the null row it always was.
  url <- .prepare_url_input(url)$url
  if (is.na(url)) {
    return(NULL)
  }

  # Scalar parse is the n = 1 case of the shared cached vector path, so the
  # per-URL cache behavior comes from the same code as safe_parse_urls().
  cols <- ._parse_urls_cached(url, opts)
  if (attr(cols, "null_row")[1L]) {
    return(NULL)
  }
  field_names <- vapply(.spu_result_fields, function(f) f$name, character(1))
  lapply(cols[field_names], function(column) column[[1L]])
}

# Shared cached vector parse path for safe_parse_url() (n = 1) and
# safe_parse_urls(). `parse_input` is a character vector (NA marks elements the
# caller could not coerce to a parseable string). Returns the list of 14 columns
# named by .spu_result_fields (canonical order) plus three attributes:
# `null_row`, the rows the scalar pipeline would have returned NULL for, the
# row fact `semantic_transform_eligible`, and the recorded `parse_state`, which
# tells an empty query or fragment from an absent one.
#
# `with_clean_url = FALSE` leaves the `clean_url` column out, for the callers
# that return something else (ADR 0003, amendment for #39). Their results have
# no such column to read by mistake.
#
# Parse/present split (RURL-dkwrebdt): the full_parse cache stores STAGE A --
# the option-independent parse core (raw components, IP detection, parsed
# host, and the PSL decomposition in both spellings). STAGE B
# (._parse_stage_b_vec) then derives the 14 presented columns from the cached
# Stage A plus the presentation options and is NEVER cached. So two accessor
# profiles that differ only in presentation (case, path handling, host_encoding
# spelling, subdomain levels, ...) share one cache entry and re-run only the
# cheap Stage B: the expensive parse + PSL work is done once per URL regardless
# of how many option profiles ask for it.
#
# Cache mechanics mirror the previous full-result cache: keyed/stored at the
# UNIQUE-URL level (one batch lookup, misses computed once, all rows expanded
# via match()); each value is either an unnamed Stage A field list
# (.spu_stage_a_fields order) or NULL for a null row, so NULL-caching semantics
# hold and hit reconstruction is a builtin `[[` gather. NA and the empty
# reference never enter the cache. `._stage_a_rows_cached()` owns that half, and
# the serializer record (`.fsss_record_vec()`) and the diagnostics
# (`._url_metadata_vec()`) read the same rows through it.
._parse_urls_cached <- function(parse_input, opts, with_clean_url = TRUE) {
  rows <- ._stage_a_rows_cached(parse_input, opts)
  uniq <- rows$uniq
  null_uniq <- rows$columns$null_row

  # Stage B: derive the 14 presented columns from the unique Stage A rows plus
  # the presentation options. Runs on every call (never cached); web_ok is the
  # complement of the null rows.
  cols_uniq <- ._parse_stage_b_vec(
    rows$columns, uniq, !null_uniq, opts, with_clean_url
  )
  # The layered verdicts ride out of Stage B on an attribute (never a column --
  # ADR 0006). They are deliberately NOT reset for null rows below: a null row's
  # verdicts are already the correct ones (L1 `fail`, or L2 `rejected-scheme`
  # for a row the web admission gate demoted), and that pair is exactly what
  # `get_parse_verdicts()` exists to tell apart.
  verdicts_uniq <- attr(cols_uniq, "verdicts")
  eligible_uniq <- attr(cols_uniq, "semantic_transform_eligible")

  # Null rows collapse to the all-default "error" row (original_url is left as
  # the unique input and restored per row by the caller). This matches the tail
  # of the previous single-stage engine.
  if (any(null_uniq)) {
    for (f in .spu_result_fields) {
      if (f$name == "original_url" || is.null(cols_uniq[[f$name]])) {
        next
      }
      cols_uniq[[f$name]][null_uniq] <- f$default
    }
  }

  # Expand the unique rows back to every input position.
  pos <- rows$pos
  cols <- lapply(cols_uniq, function(col) col[pos])
  attr(cols, "null_row") <- null_uniq[pos]
  attr(cols, "verdicts") <- lapply(verdicts_uniq, function(col) col[pos])
  attr(cols, "semantic_transform_eligible") <- eligible_uniq[pos]
  attr(cols, "parse_state") <- rows$columns$parse_state[pos]
  cols
}

# The Stage A rows of the distinct prepared inputs, from the cache where it has
# them and computed (then stored) where it does not. Returns `uniq` (those
# inputs), `columns` (the `.spu_stage_a_fields` columns, one element per element
# of `uniq`) and `pos` (each input row's place in `uniq`). `parse_input` must
# carry no attributes: `unique()` reads a matrix by row.
._stage_a_rows_cached <- function(parse_input, opts) {
  a_fields <- vapply(.spu_stage_a_fields, function(f) f$name, character(1))
  n_a_fields <- length(.spu_stage_a_fields)
  # BEFORE unique(): neutralizing here rather than on `uniq` is what keeps the
  # `match(parse_input, uniq)` expansion below in step. Neutralizing the unique
  # vector would leave the input vector holding bytes the unique vector no
  # longer contains, and every row would gather from the wrong position.
  parse_input <- .prepare_url_input(parse_input)$url
  uniq <- unique(parse_input)
  m <- length(uniq)

  # Only a real URL string (non-NA, non-empty) participates in the cache.
  cacheable <- !is.na(uniq) & nzchar(uniq)
  keys <- rep(NA_character_, m)
  if (any(cacheable)) {
    keys[cacheable] <- .parse_cache_keys(uniq[cacheable], opts)
  }

  # Batch cache lookup over the cacheable keys.
  cached <- rep(list(.rurl_cache_sentinel), m)
  if (any(cacheable)) {
    cached[cacheable] <- .cache_get_many("full_parse", keys[cacheable])
  }
  hit <- !vapply(cached, identical, logical(1), .rurl_cache_sentinel)

  # Unique-level Stage A columns, initialized to the null-row defaults.
  a_uniq <- lapply(.spu_stage_a_fields, function(f) rep(f$default, m))
  names(a_uniq) <- a_fields

  # Fill cache hits. A hit value is an unnamed Stage A field list; null-ness is
  # carried by the `null_row` FIELD rather than by a NULL value, so a null row's
  # classifier flags survive the round trip (see .spu_stage_a_fields). A legacy
  # NULL value is still tolerated -- it simply keeps the defaults, which is what
  # it always meant. Fields are gathered one at a time with the builtin `[[`, so
  # reconstruction avoids a closure per hit.
  if (any(hit)) {
    hit_idx <- which(hit)
    is_null_hit <- vapply(cached[hit_idx], is.null, logical(1))
    nn_idx <- hit_idx[!is_null_hit]
    if (length(nn_idx) > 0L) {
      nn_vals <- cached[nn_idx]
      for (j in seq_len(n_a_fields)) {
        a_uniq[[j]][nn_idx] <- vapply(
          nn_vals, `[[`, .spu_stage_a_fields[[j]]$template, j
        )
      }
    }
  }

  # Compute Stage A for the misses, including NA and the empty reference.
  need_idx <- which(!hit)
  if (length(need_idx) > 0L) {
    a_cols <- ._parse_stage_a_vec(uniq[need_idx], opts)
    for (nm in a_fields) {
      a_uniq[[nm]][need_idx] <- a_cols[[nm]]
    }

    # Store the freshly computed, cacheable Stage A rows as the unnamed field
    # list -- INCLUDING null rows, whose `null_row` field marks them and whose
    # classifier flags the layered verdicts need. NA / "" are never cached.
    store_idx <- need_idx[cacheable[need_idx]]
    if (length(store_idx) > 0L) {
      cells <- lapply(a_fields, function(nm) {
        .shared_cells(
          a_uniq[[nm]][store_idx],
          ascii = nm %in% c("parse_state", "route", "refusal")
        )
      })
      store_vals <- lapply(seq_along(store_idx), function(i) {
        lapply(cells, `[[`, i)
      })
      .cache_set_many("full_parse", keys[store_idx], store_vals)
    }
  }

  list(uniq = uniq, columns = a_uniq, pos = match(parse_input, uniq))
}

# A column as a list of length-1 cells, for the cache to store. A `[[` per value
# would allocate a vector for each (56 bytes), and most cells of a batch are NA,
# TRUE or FALSE; those are one shared vector each here. So is each distinct
# value of a column declared `ascii`. Any other value keeps a cell of its own:
# `match()` reads two strings that differ only in their encoding mark as
# equal, so sharing them by value could swap marks between rows.
.shared_cells <- function(col, ascii = FALSE) {
  if (ascii || is.logical(col)) {
    values <- unique(col)
    return(as.list(values)[match(col, values)])
  }
  cells <- as.list(col)
  na <- which(is.na(col))
  cells[na] <- cells[na[1L]]
  cells
}

# What the cache records of a part's spelling (#44): `written`, only where it is
# not `parsed` already, which is a column of its own, and only on the rows in
# `ok`. Most URLs spell most parts as they parse, and an NA costs the cache
# nothing (`.shared_cells()`). `.as_spelled()` puts the two back together.
.spelling_to_record <- function(written, parsed, ok) {
  same <- is.na(written) | (!is.na(parsed) & written == parsed)
  written[same | !ok] <- NA_character_
  written
}

.as_spelled <- function(recorded, parsed) {
  own <- which(!is.na(recorded))
  parsed[own] <- recorded[own]
  parsed
}

# The undivided userinfo the user and password columns give, NA where the
# authority had no "@". The columns hold NA for an empty part, so `u:@` reads
# as `u` here and `:@` as "".
.joined_userinfo <- function(has_userinfo, user, password) {
  out <- user
  out[is.na(user)] <- ""
  split <- which(!is.na(password))
  out[split] <- paste0(out[split], ":", password[split])
  out[!has_userinfo] <- NA_character_
  out
}

# Which rows lack the host that web acceptance asks of them under `rfc3986`.
# It holds http(s) and ftp(s) to their own schemes, which require a host
# whatever the path looks like (RFC 9110 sections 4.2.1 and 4.2.2; RFC 1738
# section 3.1; RUL-003, RUL-039). A `file:` URL without `//` has only the
# `local-path = path-absolute` form (RFC 8089 section 2), so `file:p` is none.
.lacks_required_host <- function(scheme, host, path, opts) {
  if (.is_whatwg(opts$url_standard) ||
        identical(opts$scheme_acceptance, "general")) {
    return(rep(FALSE, length(host)))
  }
  file <- .is(.ascii_tolower(scheme), "file") &
    (!is.na(host) | .is(startsWith(path, "/"), TRUE))
  (is.na(host) | host == "") & !file
}

# Stage A (vector): the option-INDEPENDENT parse core (RURL-dkwrebdt). Runs the
# expensive, presentation-independent phases -- the routing and the parse (1 and
# 2, behind `.read_components()` in R/route.R), final-scheme policy
# (4), IP detection (5), the standard host model (5b), and the
# registered-domain / TLD derivation (7) computed in BOTH the ascii and unicode
# spellings so host_encoding stays a Stage-B choice. Returns the Stage A columns
# named by .spu_stage_a_fields plus a `null_row` attribute (a refusal or a parse
# failure). Its output for a given URL depends only
# on the options in .parse_cache_keys(), so it is memoized once
# and reused across every presentation profile.
._parse_stage_a_vec <- function(urls, opts) {
  # Phases 1 and 2: each row's route or refusal, and the components its parser
  # read (R/route.R). Callers map non-character input to NA before the engine;
  # the empty string is a reference (RFC 3986 section 4.2).
  row <- .without_failed_general(.read_components(urls, opts))
  null_row <- !row$parsed
  general_route <- .is(row$route, "general")
  web_ok <- row$parsed & .is(row$route, "web")
  raw_scheme <- row$scheme

  # The one point at which the host's encoding is declared for all downstream
  # consumers (`pslr`, `punycoder::host_normalize()`), whichever parser read it.
  raw_host <- .mark_host_utf8(row$host)
  # `host-charset-shimmed` (ADR 0006, ADR 0013): TRUE where a WHATWG parse gave
  # a host carrying one of the 15 `.WEB_HOST_GAP_BYTES` code points
  # (R/parse-web.R). It describes the resulting host, so it covers both
  # spellings: `%60` decodes to "`" and reads like a literal one.
  host_charset_shimmed <- rep(FALSE, length(urls))
  if (.is_whatwg(opts$url_standard)) {
    host_charset_shimmed[web_ok] <- vapply(raw_host[web_ok], function(h) {
      !is.na(h) && any(.web_bytes(h) %in% .WEB_HOST_GAP_BYTES)
    }, NA, USE.NAMES = FALSE)
  }

  # Phase 4: the scheme clean_url presents, per protocol policy. It is
  # presentation only (ADR 0010, RURL-uxkksgtu): the record, the verdicts and
  # every parse-path classifier read `raw_scheme`, the scheme the parse settled
  # on (the serializer runs with protocol_handling = "keep").
  # Only a web row can carry an inferred scheme; the other parsers read the
  # source without the `http://` (RURL-ndwnalfe).
  final_scheme <- .derive_final_scheme_vec(
    opts$protocol_handling, row$looks_like_protocol, row$scheme_inferred,
    raw_scheme
  )
  # Phase 5: IP host detection (on the parsed host, which may be a coerced
  # IPv4).
  is_ip_host <- .detect_ip_host_vec(raw_host)
  # WHATWG §3.5: an opaque host never goes through the IPv4 parser,
  # even when its spelling is dotted decimal. Bracketed IPv6 is separate.
  is_ip_host[.is(row$host_form, "opaque")] <- FALSE
  is_ip_pre_model <- is_ip_host

  # Phase 5b: url_standard host IPv4/reg-name model (RURL-luwvkwhd). It
  # restores the RFC reg-name spelling (or keeps the parser's WHATWG coercion)
  # and marks WHATWG-fatal numeric hosts, which are folded into the null-row
  # set so they present as parse errors.
  model <- .apply_host_standard_model_vec(
    row$input_host, raw_host, is_ip_host, opts$url_standard,
    row$is_ipv4_attempt, row$host_stops_mapped
  )
  model_host <- model$host
  is_ip_host <- model$is_ip
  # The web host model must never touch a general-routed host. It reads Phase
  # 1's host token, and where the general parser found no host that token is
  # part of the path: `http:////127.1/a` and `ftp:u@127.1/a` have none (RFC
  # 3986 sections 3.2 and 3.3). Web acceptance routes such rows here too, so
  # restore their host + IP verdict and exempt them from the model's
  # WHATWG-fatal reject whatever `scheme_acceptance` is (#35).
  model_host[general_route] <- raw_host[general_route]
  is_ip_host[general_route] <- is_ip_pre_model[general_route]
  null_row <- null_row | (model$fatal & !general_route) |
    .lacks_required_host(raw_scheme, model_host, row$path, opts)

  # PSL facts describe the parsed host. Even a leading www may be part
  # of the registered domain (www.com), so Phase 6 runs in Stage B only.
  # Phase 7: registered-domain and TLD derivation (batched pslr calls), computed
  # in BOTH spellings. "idna" forces ascii A-labels and "unicode" forces
  # decoded Unicode for every eligible host, so Stage B can reproduce every
  # host_encoding spelling (keep / idna / unicode) by SELECTING between the two
  # columns per row -- no further pslr call. host_is_ace drives the per-host
  # choice for the `rfc3986` "keep" spelling, mirroring
  # .derive_domain_tld_vec()'s own logic exactly; `whatwg` "keep" is ascii
  # (RUL-034).
  # ADR 0012 D2: a general non-special / opaque / reg-name / empty host is NOT
  # asserted to be a DNS name -- force its PSL input to NA so domain/tld resolve
  # to NA and the host never enters the pslr / punycode helpers (ADR 0002).
  # `psl_host` masks ONLY the general-routed rows; `final_host` (the public host
  # column) keeps the opaque host verbatim.
  psl_host <- model_host
  if (.general_hosts_opaque(opts)) {
    psl_host[general_route] <- NA_character_
  }
  dt_ascii <- .derive_domain_tld_vec(
    psl_host, is_ip_host, opts$tld_source, "idna", opts$engine
  )
  dt_unicode <- .derive_domain_tld_vec(
    psl_host, is_ip_host, opts$tld_source, "unicode", opts$engine
  )
  host_is_ace <- .host_is_ace_vec(.lookup_name_vec(psl_host))

  # The state the owning parser knew (`.pack_parse_state()`). The web parser and
  # the WHATWG `file:` one leave the host's kind to the host as the model
  # settled it.
  host_kind <- .host_kind(model_host)
  host_kind[general_route] <- row$host_kind[general_route]
  parse_state <- .pack_parse_state(
    !null_row, general_route, row$query_kind, row$fragment_kind,
    if (.is_whatwg(opts$url_standard)) row$path_kind else row$rfc_path_form,
    host_kind, row$authority_delimiter_present,
    port = row$port_token, raw_port = row$port
  )

  # The parts as the source SPELLED them, read off the parser that owned the row
  # (#44). RFC 3986 section 6.2.2 makes case folding and the decoding of
  # unreserved triplets normalizations, which `serialize_url(form = "source")`
  # must not apply (RUL-007, RURL-xkhbhaje). Where inference supplied the
  # `http://`, the written "scheme" is a host (`H.com:80`). The WHATWG record
  # has no other host than the parsed one, and the general parser keeps the
  # spelling of an RFC host itself.
  parsed <- !null_row
  source_scheme <- .spelling_to_record(
    row$written_scheme, raw_scheme, parsed & !row$scheme_inferred
  )
  source_host <- .spelling_to_record(
    row$host_token, model_host, parsed & !.is_whatwg(opts$url_standard)
  )
  source_userinfo <- .spelling_to_record(
    row$userinfo,
    .joined_userinfo(row$has_userinfo, row$user, row$password), parsed
  )

  cols <- list(
    final_scheme = final_scheme,
    source_scheme = source_scheme,
    raw_scheme = raw_scheme,
    final_host = model_host,
    source_host = source_host,
    is_ip_host = is_ip_host,
    raw_path = row$path,
    raw_query = row$query,
    raw_fragment = row$fragment,
    raw_user = row$user,
    raw_password = row$password,
    source_userinfo = source_userinfo,
    general_userinfo_split = row$userinfo_split,
    authority_userinfo = row$has_userinfo,
    parse_state = parse_state,
    raw_port = row$port,
    domain_ascii = dt_ascii$domain,
    domain_unicode = dt_unicode$domain,
    tld_ascii = dt_ascii$tld,
    tld_unicode = dt_unicode$tld,
    host_is_ace = host_is_ace,
    route = row$route,
    refusal = row$refusal,
    looks_like_protocol = row$looks_like_protocol,
    is_scheme_relative = row$is_scheme_relative,
    looks_like_host_port = row$looks_like_host_port,
    scheme_inferred = row$scheme_inferred,
    scheme_less_userinfo = row$scheme_less_userinfo,
    # With `route`, the facts only the diagnostics read (#40).
    input_host = row$input_host,
    backslash_rewritten = row$backslash_rewritten,
    host_in_doubt = row$host_in_doubt,
    control_char_stripped = row$control_char_stripped,
    leading_trailing_stripped = row$leading_trailing_stripped,
    host_charset_shimmed = host_charset_shimmed,
    # Also a cached Stage-A FIELD (not only the attribute below), so a cache
    # hit can report null-ness without the cache having to encode it as a NULL
    # value -- see the `null_row` entry in .spu_stage_a_fields.
    null_row = null_row
  )
  attr(cols, "null_row") <- null_row
  cols
}

# Stage B (vector): the presentation transform (RURL-dkwrebdt). A pure,
# never-cached function of the cached Stage A columns (`a`), the per-row
# original URL, `web_ok` (the complement of Stage A's null rows), and the
# validated presentation options. It builds two siblings from Stage A's columns
# and the row facts: the parsed columns (below) and the clean URL
# (R/clean-url.R). Neither sees a value the other rendered, so an option meant
# for one cannot leak into the other. Both start from the same rendered host and
# path, which hold no cleaning option either (`.rendered_parts_vec()`). The
# clean URL cannot be built from the
# finished columns either: `http://a.com/café` has path `/caf%C3%A9`, and
# its clean URL keeps the readable spelling (#4, ADR 0011).
# Returns the columns named by .spu_result_fields, without `clean_url` where
# the caller did not ask for it (null-row error defaults are applied by the
# caller). Every option EXCLUDED from the cache key is
# consumed here, so switching presentation profiles re-runs only this cheap
# stage.
._parse_stage_b_vec <- function(a, original_url, web_ok, opts,
                                with_clean_url = TRUE) {
  facts <- .row_facts_vec(a, web_ok, opts)
  spelled <- .spelled_domain_tld_vec(a, opts)
  a <- c(a, .rendered_parts_vec(a, facts, opts))
  columns <- .parsed_columns_vec(a, facts, opts)
  .check_host_cleaning(columns$host, a, facts, spelled$domain, web_ok, opts)
  columns <- .with_host_as_spelled(columns, a, web_ok, opts)

  # Phase 12: the three independent verdict layers (R/verdicts.R), then the
  # legacy parse_status as their projection pi. Use the parsed host even
  # when cleaning strips it to an empty string. The layers are
  # carried out of Stage B on an attribute so `get_parse_verdicts()` reads the
  # SAME derivation the status came from; the public parse frame is untouched
  # (ADR 0006 -- companion helpers never widen it).
  verdicts <- .derive_verdict_layers_vec(
    web_ok = web_ok,
    final_host = a$final_host,
    is_ip_host = a$is_ip_host,
    tld = spelled$tld,
    domain = spelled$domain,
    protocol_handling = opts$protocol_handling,
    # The PARSED scheme (RURL-uxkksgtu): `file:`'s optional host and the
    # ftp: admission are facts about the input, not about its presentation.
    final_scheme = a$raw_scheme,
    refusal = a$refusal,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling,
    scheme_acceptance = opts$scheme_acceptance,
    is_general = .general_hosts_opaque(opts) & .is(a$route, "general"),
    # D5 scheme-less userinfo used to overwrite the FINISHED status below,
    # which made the verdict layers not actually the locus that decided the
    # status. It is an L2 policy note, so it is an input to the
    # layers and reaches the status only through pi (RURL-pnprjiis).
    scheme_less_userinfo = a$scheme_less_userinfo
  )
  parse_status <- .project_parse_status_vec(verdicts)

  # Phase 13: assemble the 14 typed columns.
  result <- .assemble_parse_result_vec(
    original_url = original_url,
    scheme_output = columns$scheme,
    host_output = columns$host,
    port = columns$port,
    path_output = columns$path,
    raw_query = columns$query,
    fragment = columns$fragment,
    user = columns$user,
    password = columns$password,
    domain = spelled$domain,
    tld = spelled$tld,
    # Encoding-independent identity spellings (RURL-owrdsivt): surfaced straight
    # from Stage A's cached both-spelling decomposition, unaffected by
    # host_encoding (which only selects `domain`/`tld` above).
    domain_ascii = a$domain_ascii,
    domain_unicode = a$domain_unicode,
    tld_ascii = a$tld_ascii,
    tld_unicode = a$tld_unicode,
    is_ip_host = columns$is_ip_host,
    clean_url = if (with_clean_url) {
      .clean_url_vec(a, facts, spelled$domain, parse_status, opts)
    },
    parse_status = parse_status,
    is_scheme_relative = a$is_scheme_relative,
    scheme_relative_handling = opts$scheme_relative_handling
  )

  # Output-side encoding contract: declare the returned character columns UTF-8.
  out <- .mark_result_utf8(result[!vapply(result, is.null, NA)])
  attr(out, "verdicts") <- verdicts
  # The row fact that says which queries the clean URL filters, for the preview
  # of that filter (query_param_summary()).
  attr(out, "semantic_transform_eligible") <- facts$semantic_transform_eligible
  out
}

# The domain and TLD in the spelling `host_encoding` asks for, taken from Stage
# A's two: idna -> ascii, unicode -> unicode, keep -> ascii for ACE (xn--) hosts
# else unicode. Under `whatwg`, keep is the ASCII host the host parser records
# (RUL-034), so domain/tld are ascii too and agree with the host. Whether they
# are absent, which the parse status reads, does not depend on the choice.
.spelled_domain_tld_vec <- function(a, opts) {
  encoding <- opts$host_encoding
  if (encoding == "keep" && .is_whatwg(opts$url_standard)) {
    encoding <- "idna"
  }
  use_ascii <- switch(encoding,
    idna = rep(TRUE, length(a$host_is_ace)),
    unicode = rep(FALSE, length(a$host_is_ace)),
    a$host_is_ace
  )
  list(
    domain = ifelse(use_ascii, a$domain_ascii, a$domain_unicode),
    tld = ifelse(use_ascii, a$tld_ascii, a$tld_unicode)
  )
}

# The two costly renderings both siblings need, done once: the host with its
# encoding and case, and the web rows' path with its dot segments resolved and
# its encoding, before any case fold. No cleaning option is read, so a caller
# that sets none has its clean URL's host and path here.
.rendered_parts_vec <- function(a, facts, opts) {
  # RFC 3986 section 5.2 resolves references before removing dots, so an
  # unresolved path stays out of every dot pass.
  source <- a$raw_path
  source[facts$route == "reference"] <- NA_character_
  list(
    rendered_host = .render_host_vec(
      a$final_host, a$is_ip_host, facts$host_transform_eligible,
      opts$case_handling, opts
    ),
    rendered_path = .normalize_path_vec(
      source, opts$path_encoding, opts$path_normalization, "keep", "none",
      path_identity = opts$path_identity
    )
  )
}

# The parsed columns (GLOSSARY.md) that Stage B renders: the input's own
# components under the selected standard. No cleaning option is read here, so
# none can change one. The scheme is the PARSED one, whatever
# `protocol_handling` presents (ADR 0010, RURL-uxkksgtu), and scheme
# lowercasing is standards-required, so no row is exempt from it.
.parsed_columns_vec <- function(a, facts, opts) {
  query <- a$raw_query
  fragment <- a$raw_fragment
  if (.is_whatwg(opts$url_standard)) {
    # The encode set is the parsed scheme's: a `foo:` query gained the
    # special-query `'` escape under `protocol_handling = "https"`.
    query <- .whatwg_query_percent_encode(query, a$raw_scheme)
    fragment <- .whatwg_fragment_percent_encode(fragment)
  }
  c(
    list(
      scheme = .apply_case_policy_vec(
        NA_character_, NA_character_, a$raw_scheme, opts$case_handling
      )$scheme,
      host = a$rendered_host,
      is_ip_host = a$is_ip_host,
      # RUL-016: default-ness is judged on the PARSED scheme too.
      # `a$final_scheme` is already `https` under `protocol_handling =
      # "https"`, which nulled a real `http://host:443` port and resurrected
      # an `http://host:80` one the WHATWG record holds as null.
      port = .apply_port_output_policy_vec(
        a$raw_scheme, a$raw_port, opts$url_standard
      ),
      path = .parsed_path_vec(a, facts, opts),
      query = query,
      fragment = fragment
    ),
    .parsed_userinfo_vec(a, facts, opts)
  )
}

# The `path` column: the input's path under the selected standard. Index-page
# and trailing-slash handling never reach it: the WHATWG path state keeps the
# segments, and RFC 3986 section 6.2.3 makes `/dir` and `/dir/` different paths
# (RURL-sudxboym; ADR 0017 D2 rows 5-6).
#
# ADR 0012 D2 decides which rows a step may touch. An opaque path takes no
# hierarchical transform. A general row's path takes the identity and dot steps
# `path_normalization` asks for and nothing else (RURL-kbjzwrkt): no slash
# collapsing and no case fold, which its own clean_url would not show either.
.parsed_path_vec <- function(a, facts, opts) {
  general <- facts$route == "general"
  reference <- facts$route == "reference"
  path <- a$rendered_path
  general_norm <- switch(opts$path_normalization,
    both = "dot_segments", collapse_slashes = "none", opts$path_normalization
  )
  if (general_norm != opts$path_normalization && any(general)) {
    path[general] <- .normalize_path_vec(
      a$raw_path[general], opts$path_encoding, general_norm, "keep", "none",
      path_identity = opts$path_identity
    )
  }
  as_is <- !facts$path_eligible
  path[as_is] <- a$raw_path[as_is]
  if (any(reference)) {
    path[reference] <- .reference_path_vec(a$raw_path[reference], opts)
  }

  folds <- facts$path_eligible & facts$route == "web"
  path[folds] <- .path_fold_case(
    path[folds], opts$case_handling, opts$path_encoding == "decode"
  )

  # WHATWG path state (#4). Only the column needs this pass: the clean URL
  # keeps the readable spelling, "encode" already ran above and "decode"
  # explicitly requests display. Opaque paths already took the distinct
  # C0-control set in the general parser.
  if (.is_whatwg(opts$url_standard) && opts$path_encoding == "keep") {
    is_list <- facts$path_kind == "list"
    path[is_list] <- .whatwg_path_percent_encode(path[is_list])
  }
  path
}

# The path of an unresolved RFC 3986 reference: the identity step and the
# rendering, with no dot removal.
.reference_path_vec <- function(path, opts) {
  if (opts$path_identity == ".rfc3986_unreserved") {
    path <- .rfc_reference_path_normalize(path)
  }
  .normalize_path_vec(path, opts$path_encoding, "none", "keep", "none")
}

# Userinfo identity (RURL-micalqvh, half b): WHATWG's authority state stores
# the username/password buffers percent-encoded with the userinfo
# percent-encode set, so under `url_standard = "whatwg"` the PARSED `user` /
# `password` columns carry that spelling. `a$raw_user` / `a$raw_password` are
# the source slices and keep the raw spelling untouched (the escape hatch).
# Under `rfc3986` the columns stay source-preserving.
#
# Applied ONLY where the userinfo was actually SPLIT into a username and a
# password, which is what `a$general_userinfo_split` records. Encoding an
# UNDIVIDED userinfo would render its structural ":" as "%3A" and misreport
# it. The rows that stay undivided, and why:
#   * the RFC 8089 `file:` overlay -- App. E.1's production is
#     `[ userinfo "@" ]`, undivided, and the appendix warns a password there
#     is "a serious security exposure".
#   * an opaque path such as `mailto:a@b.com` has no userinfo at all: it
#     carries no authority, so the general parser leaves its user NA and the
#     mask is FALSE (RURL-ezzhzoyf).
# The general/opaque route USED to be a third exclusion, because it dropped
# userinfo instead of splitting it. It now splits, so it is encoded here on
# the same terms as the web route (RURL-ovpguvva).
.parsed_userinfo_vec <- function(a, facts, opts) {
  user <- a$raw_user
  password <- a$raw_password
  if (.is_whatwg(opts$url_standard)) {
    split <- which(facts$route == "web" | a$general_userinfo_split)
    user[split] <- .whatwg_userinfo_percent_encode(user[split])
    password[split] <- .whatwg_userinfo_percent_encode(password[split])
  }
  list(user = user, password = password)
}

# RFC 3986 sections 6.2.2.1-2 reserve hex folding and unreserved decoding for
# normalization, and only rfc-syntax permits keeping the host as spelled. There
# the `host` column shows the source's escapes; the clean URL and the explicit
# renderings do not. Only a reg-name admits triplets, even if decoding gives a
# dotted quad (section 3.2.2), so such a host is no IP address. The general
# parser's hosts are as spelled already.
.with_host_as_spelled <- function(columns, a, web_ok, opts) {
  if (identical(opts$url_standard, "rfc3986") &&
        opts$case_handling == "keep" && opts$host_encoding == "keep") {
    spelled <- .as_spelled(a$source_host, a$final_host)
    escaped <- web_ok & .is(a$route, "web") & .detects(spelled, "%")
    columns$host[escaped] <- spelled[escaped]
    columns$is_ip_host[escaped] <- FALSE
  }
  columns
}
