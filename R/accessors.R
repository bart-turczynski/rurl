# Accessors: public get_*() functions and the shared
# .extract_from_urls() helper.

# Shared extraction path for the get_* accessors.
#
# Validates `url` once, parses the whole vector in a single pass through the
# cached vector engine (`._parse_urls_cached()`, the same unique+match+memoized
# path `safe_parse_urls()` uses), then pulls one column out. This replaces the
# old per-element `vapply(url, safe_parse_url, ...)` loop, which re-ran option
# validation for every element and returned a vector NAMED by the input URLs.
# Results are now UNNAMED (a deliberate behavior change; see NEWS).
#
# - field: name of the result column to return, or NULL to hand the whole
#   column list to `transform` (used by the multi-column accessors, which
#   combine several columns vectorized and are responsible for their own
#   null-row handling).
# - null_value: written into the rows that failed to parse (the engine already
#   fills those with each field's default; this pins the accessor's contract
#   exactly regardless of the column default).
# - transform: applied (vectorized) to the extracted column, or to the whole
#   column list when field=NULL.
# - include_www: get_subdomain()'s argument.
# - ...: the options that differ from their defaults, for .parse_options().
.extract_from_urls <- function(url, field, null_value = NA_character_,
                               transform = identity, include_www = NULL, ...) {
  url <- .url_vector(url)
  opts <- .parse_options(...)
  if (!is.null(field) && field %in% c("host", "domain")) {
    opts$host_component <- field
  } else if (!is.null(include_www)) {
    opts$host_component <- "subdomain"
    opts$include_www <- include_www
  }
  cols <- ._parse_urls_cached(
    url, opts, with_clean_url = identical(field, "clean_url")
  )

  if (is.null(field)) {
    # Multi-column accessors receive the column list and return a full vector.
    return(unname(transform(cols)))
  }

  # Single-column accessors: apply the (vectorized) transform, then pin the
  # null rows to null_value so the accessor's absent/unparseable contract holds
  # exactly even if a column default ever diverged from it.
  result <- transform(cols[[field]])
  result[attr(cols, "null_row")] <- null_value
  unname(result)
}

#' Check whether URLs can be read
#'
#' Gives one word per URL: whether rurl could read it, and whether its host ends
#' in a known suffix.
#'
#' `"error"` covers two cases: the string is no URL under this standard, or
#' `scheme_acceptance` kept it out. [get_parse_verdicts()] tells them apart.
#'
#' `example.com:8080/a` has the status `"ok"`, because by the standard it is a
#' URL with the scheme `example.com`. Look for a missing host too, or set
#' `scheme_policy = "infer"`, which reads it as `http://example.com:8080/a`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#'   A host with another suffix gets a warning.
#' @param source The old name of `tld_source`.
#' @return A character vector:
#'   * `"ok"`; `"ok-ftp"` for ftp and ftps; `"ok-scheme-relative"` for `//host`
#'     under RFC 3986.
#'   * `"warning-no-tld"`: the host has no public suffix, such as `localhost`.
#'     `"warning-invalid-tld"`: its ending is not on the list, or pslr doesn't
#'     accept the name, as pslr 1.2.2 with the `_` of `my_shop.example.com`.
#'     `"warning-public-suffix"`: the host is itself a suffix, such as `co.uk`.
#'     The URL is read in all three cases.
#'   * `"warning-userinfo"`: a string such as `user@example.com`, read with
#'     `scheme_policy = "infer"`.
#'   * `"error"`: could not be read.
#' @seealso [get_parse_verdicts()], [safe_parse_urls()]
#' @export
#' @examples
#' get_parse_status(c("https://example.com/", "http://localhost/", "not a url"))
#'
#' # No scheme: an error, unless you say how to read it.
#' get_parse_status("example.com/a")
#' get_parse_status("example.com/a", scheme_policy = "infer")
get_parse_status <- function(url,
                             protocol_handling = "keep",
                             www_handling = "none",
                             subdomain_levels_to_keep = NULL,
                             tld_source = c("all", "private", "icann"),
                             scheme_policy = c("require", "infer"),
                             scheme_acceptance = c("general", "web"),
                             url_standard = "whatwg",
                             missing_scheme = NULL,
                             source = NULL) {
  tld_source <- .renamed("tld_source", "source")
  tld_source <- match.arg(tld_source)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # case_handling does not affect the parse_status output (it is derived from
  # parse success, host, domain and TLD, none of which depend on the clean_url
  # case policy). "lower" is kept here purely as an explicit, stable profile;
  # it is intentionally NOT aligned to .extract_from_urls()'s "lower_host"
  # default, so this accessor keeps its own memoization key rather than risk a
  # cache-key/output perturbation for a micro-optimization (RURL-actrnerd).
  .extract_from_urls(url, "parse_status",
    null_value = "error",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = tld_source,
    case_handling = "lower",
    subdomain_levels_to_keep = subdomain_levels_to_keep,
    url_standard = url_standard
  )
}

#' Clean URLs
#'
#' Gives each URL one tidy form, for a report, for grouping or for a list of
#' pages. Start with `profile = "seo"`: https, no `www.`, no trailing slash, no
#' index page, no query, no port, no fragment.
#'
#' For another question use another function:
#'
#' * The whole URL as the standard writes it, to store, open or compare with
#'   another parser: [serialize_url()].
#' * Whether two URLs are the same, spelled differently: [get_url_key()], or
#'   [url_left_join()] for two tables.
#'
#' @section Which options matter:
#' * `profile = "seo"` is enough for most lists.
#' * Add `query_handling = "filter"` to keep the query without its trackers, or
#'   `"allow"` with `params_keep` to keep the parameters you name.
#' * Add `scheme_policy = "infer"` if some rows lack the `https://`, and
#'   `scheme_relative_handling = "https"` if some start with `//`. Without them
#'   such rows give `NA`.
#' * Add `path_encoding = "decode"` if paths hold accents. Without it `/café`
#'   and `/caf%C3%A9` stay two URLs.
#' * Add `port_handling = "strip_default"` if your list holds ports that matter.
#'   `example.com:8080` can be another site than `example.com`. Every port is
#'   removed unless you say so, with a profile and without, and nothing warns
#'   you: two sites can become one address. With `profile = "seo"`, an http URL
#'   that keeps its port also stays http.
#'
#' Each argument starts with its group. **Cleaning** changes the clean URL
#' only, **What to let in** decides which strings are read at all, **Display**
#' is about spelling, **Domain list** about the Public Suffix List, and
#' **Standard** about how the URL is read. [rurl_options] explains them group by
#' group.
#'
#' @section What is lost: A clean URL is a label for a page, and may not open
#' it. The fragment, user name and password are always removed. The query of
#' http and https URLs and the port are removed unless you ask for them.
#'
#' Some addresses hold a user name and a password that the standard doesn't read
#' as such:
#'
#' * Behind a scheme such as `jdbc:` or `view-source:`, they are removed from
#'   the address inside: `jdbc:postgresql://user:pw@db.example/x` becomes
#'   `jdbc:postgresql://db.example/x`. The text of a `data:` or `javascript:`
#'   URL stays as it is.
#' * `user:pw@host.example/x` gives `NA`. The standard reads `user` as the
#'   scheme, so no address is left to show. An `@` stays after `mailto:`,
#'   `sip:`, `sips:`, `xmpp:`, `acct:`, `im:`, `pres:`, `mid:`, `cid:`, `news:`,
#'   `data:` and `javascript:`, where it is part of the address or just text. So
#'   does a password in it, such as in `sip:jane:pw@host.example`.
#' * In the path or query of another URL they stay, as in
#'   `http://a.example/https://user:pw@b.example/`, because the clean URL would
#'   name another page without them. [format_url()] hides them there too.
#'
#' Some steps never change where a URL leads: lower case in the host, resolved
#' `..` steps, no `:443` on https. Others are a guess about the site: https, no
#' `www.`, no trailing slash, no index page, no query, no `:8080`. Different
#' pages, and even different sites, can therefore get the same clean URL. To
#' join or count by address without such guesses, use [get_url_key()].
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#'   It decides here which domain a host belongs to, so what
#'   `subdomain_levels_to_keep` removes and where `www_handling` adds `www.`:
#'   `github.io` gets one with `"icann"` only.
#' @return A character vector with one clean URL per element of `url`, in the
#'   same order. `NA` for a URL that can't be read or is not let in. For a list
#'   of pages without repeats, use `unique()` on it.
#' @seealso [rurl_options] for every option, [url_profile()] for what a profile
#'   sets, [query_param_summary()] to see which parameters a list of URLs has.
#' @export
#' @examples
#' urls <- c(
#'   "HTTP://www.Example.com/shop/index.html?utm_source=news#top",
#'   "https://example.com/shop/",
#'   "https://example.com:8080/shop/"
#' )
#' get_clean_url(urls, profile = "seo")
#'
#' # Keep the query, drop the trackers.
#' u <- "https://www.example.com/watch?v=abc&utm_source=news"
#' get_clean_url(u, profile = "seo", query_handling = "filter")
#'
#' # Keep only the parameters you name.
#' get_clean_url(
#'   "https://example.com/p?id=7&ref=mail",
#'   profile = "seo", query_handling = "allow", params_keep = "id"
#' )
#'
#' # Rows without a scheme.
#' get_clean_url(
#'   c("example.com/a", "//example.com/b"),
#'   profile = "seo",
#'   scheme_policy = "infer", scheme_relative_handling = "https"
#' )
#'
#' # Keep something the profile removes.
#' get_clean_url("https://www.example.com/a/", profile = "seo",
#'   trailing_slash_handling = "none")
#'
#' # Keep a port that can be another site. It keeps http beside it.
#' u <- c("http://example.com/a", "http://example.com:8080/a")
#' get_clean_url(u, profile = "seo")
#' get_clean_url(u, profile = "seo", port_handling = "strip_default")
#'
#' # Without a profile, less changes, but the query and every port go.
#' get_clean_url(urls)
#'
#' # The whole URL is another function.
#' serialize_url("https://user:pw@example.com:8080/a?q=1#f")
#' get_clean_url("https://user:pw@example.com:8080/a?q=1#f")
get_clean_url <- function(url,
                          protocol_handling = "keep",
                          www_handling = "none",
                          source = c("all", "private", "icann"),
                          case_handling = "lower_host",
                          trailing_slash_handling = "none",
                          index_page_handling = "keep",
                          path_normalization = "none",
                          scheme_relative_handling = "keep",
                          subdomain_levels_to_keep = NULL,
                          host_encoding = "keep",
                          path_encoding = "keep",
                          query_handling = c("drop", "filter", "allow", "keep"),
                          params_keep = NULL,
                          params_drop = NULL,
                          params_case_sensitive = FALSE,
                          sort_params = FALSE,
                          empty_param_handling = c("keep", "drop"),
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
                          path_normalisation = NULL) {
  # .extract_from_urls() checks `url` before .parse_options() sees these.
  args <- .caller_args(environment(), first = c(
    "tld_source", "query_handling", "empty_param_handling", "port_handling",
    "credential_handling"
  ), before_rest = url)
  do.call(.extract_from_urls, c(list(url, "clean_url"), args))
}

# The host cleaning options shape `clean_url` only, so an accessor that returns
# a host component stops when they would have changed its result for any row
# (RUL-033). It needs the clean URL's host-cleaning step and nothing more of
# that module. `host` is the column as rendered.
.check_host_cleaning <- function(host, a, facts, domain, web_ok, opts) {
  cleans <- opts$www_handling != "none" ||
    !is.null(opts$subdomain_levels_to_keep)
  if (is.null(opts$host_component) || !cleans) {
    return(invisible(NULL))
  }
  a$domain <- domain
  a$final_host[!web_ok] <- NA_character_
  cleaned <- .cleaned_host_vec(a, facts, opts)
  moved <- which(!is.na(a$final_host) & a$final_host != cleaned)
  if (length(moved) > 0L) {
    is_ip_host <- a$is_ip_host[moved]
    clean_host <- .render_host_vec(
      cleaned[moved], is_ip_host, TRUE, opts$case_handling, opts
    )
    .check_host_component(
      host[moved], domain[moved], clean_host, cleaned[moved], is_ip_host, opts
    )
  }
  invisible(NULL)
}

# A changed host need not change its registered domain or the labels
# get_subdomain() returns. Compare only the requested component (RUL-033).
.check_host_component <- function(host, domain, clean_host, policy_host,
                                  is_ip_host, opts) {
  component <- opts$host_component
  if (component == "host") {
    changed <- !identical(host, clean_host)
  } else {
    encoding <- opts$host_encoding
    if (encoding == "keep" && .is_whatwg(opts$url_standard)) {
      encoding <- "idna"
    }
    clean_domain <- .derive_domain_tld_vec(
      policy_host, is_ip_host, opts$tld_source, encoding, opts$engine
    )$domain
    if (component == "domain") {
      changed <- !identical(domain, clean_domain)
    } else {
      changed <- !identical(
        .subdomain_labels_vec(host, domain, is_ip_host, opts$include_www),
        .subdomain_labels_vec(clean_host, clean_domain, is_ip_host,
                              opts$include_www)
      )
    }
  }
  if (changed) {
    options <- c(
      if (opts$www_handling != "none") "www_handling",
      if (!is.null(opts$subdomain_levels_to_keep)) "subdomain_levels_to_keep"
    )
    stop(paste(options, collapse = " and "), " would change the ", component,
         " returned by get_", component, "(). Use get_clean_url() instead.",
         call. = FALSE)
  }
}

#' Get the registered domain
#'
#' The part of the host that somebody registered: `example.co.uk` for
#' `https://www.blog.example.co.uk/`. The Public Suffix List says where it
#' starts.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @param source The old name of `tld_source`.
#' @return A character vector. `NA` for an IP address, a host with an unknown
#'   suffix, a name that pslr doesn't accept, and a URL that can't be read.
#'   pslr 1.2.2 doesn't accept `my_shop.example.com`, because of its `_`. Under
#'   WHATWG also `NA` for schemes that browsers have no rules for, such as ftps.
#' @seealso [get_host()], [get_subdomain()], [get_tld()]
#' @export
#' @examples
#' get_domain("https://www.blog.example.co.uk/path")
#'
#' # Company suffixes count, unless you say otherwise.
#' get_domain("https://user.github.io/")
#' get_domain("https://user.github.io/", tld_source = "icann")
#'
#' # A host without a scheme.
#' get_domain("www.example.com", missing_scheme = "https")
get_domain <- function(url,
                       protocol_handling = "keep",
                       www_handling = "none",
                       subdomain_levels_to_keep = NULL,
                       tld_source = c("all", "private", "icann"),
                       host_encoding = c("keep", "idna", "unicode"),
                       scheme_policy = c("require", "infer"),
                       scheme_acceptance = c("general", "web"),
                       url_standard = "whatwg",
                       engine = NULL,
                       missing_scheme = NULL,
                       source = NULL) {
  tld_source <- .renamed("tld_source", "source")
  tld_source <- match.arg(tld_source)
  host_encoding <- match.arg(host_encoding)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # parsed$domain is the registered domain for the requested section (pslr
  # resolves it consistently with the TLD), so every source reads one field.
  # case_handling is immaterial to the domain output (the registered domain is
  # derived from the normalized host, independent of the clean_url case policy);
  # "lower" is retained as an explicit, stable profile rather than aligned to
  # the "lower_host" default to avoid a cache-key/output change (RURL-actrnerd).
  .extract_from_urls(url, "domain",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = tld_source,
    case_handling = "lower",
    subdomain_levels_to_keep = subdomain_levels_to_keep,
    host_encoding = host_encoding,
    url_standard = url_standard,
    engine = engine
  )
}

#' Get the scheme
#'
#' The part before the first colon, in lower case: `https`, `mailto` and so on.
#' It is always the scheme of the URL you gave. `protocol_handling` changes only
#' the clean URL.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector, without the colon. `NA` for a URL that can't be
#'   read or is not let in.
#' @seealso [check_schemes()] to test schemes against a list of allowed ones.
#' @export
#' @examples
#' get_scheme(c("HTTPS://example.com", "mailto:jane@example.com"))
#' get_scheme("mailto:jane@example.com", scheme_acceptance = "web")
get_scheme <- function(url, protocol_handling = "keep",
                       scheme_relative_handling = "keep",
                       scheme_policy = c("require", "infer"),
                       scheme_acceptance = c("general", "web"),
                       url_standard = "whatwg",
                       missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # Scheme is unaffected by www/subdomain/case handling, so "lower" is pinned
  # here as a stable profile and never conflicts with `url_standard`.
  .extract_from_urls(url, "scheme",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    protocol_handling = protocol_handling,
    scheme_relative_handling = scheme_relative_handling,
    case_handling = "lower",
    url_standard = url_standard
  )
}

#' Get the host
#'
#' The full host name, such as `www.example.com`, read as a browser reads it.
#' For the registered domain alone use [get_domain()].
#'
#' If you check the host before a download, pass on the string that
#' [serialize_url()] returns, not the original: another program can read another
#' host in the original. See "Check the URL you download" in
#' `vignette("url-standard")`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @param case_handling Leave it out. The standard decides the letter case:
#'   lower case for http, https, ftp, ws, wss and file, and for an IP address in
#'   brackets under any scheme. `"lower"` (default) and
#'   `"lower_host"` are the same, and the other values are an error. For the
#'   host as written, use `safe_parse_urls(url, profile = "rfc-syntax")`.
#' @return A character vector. `NA` for a URL without a host, such as
#'   `mailto:jane@example.com`, and for one that can't be read.
#' @seealso [get_domain()], [get_subdomain()], [get_host_type()],
#'   [check_hosts()]. [url_readings()] shows where RFC 3986 finds another host.
#' @export
#' @examples
#' get_host("https://user:pw@Sub.Example.com:8080/path")
#'
#' # A misleading user name, and an IP address in disguise.
#' get_host(c("https://example.com@evil.example/", "http://0x7f.1/"))
#'
#' # A cleaned host is a matter for get_clean_url().
#' get_clean_url("http://www.two.one.example.com/", www_handling = "strip",
#'   subdomain_levels_to_keep = 1)
get_host <- function(url,
                     protocol_handling = "keep",
                     www_handling = "none",
                     source = c("all", "private", "icann"),
                     subdomain_levels_to_keep = NULL,
                     case_handling = c(
                       "lower", "keep", "upper", "lower_host"
                     ),
                     host_encoding = c("keep", "idna", "unicode"),
                     scheme_policy = c("require", "infer"),
                     scheme_acceptance = c("general", "web"),
                     url_standard = "whatwg",
                     engine = NULL,
                     missing_scheme = NULL) {
  source <- match.arg(source)
  host_encoding <- match.arg(host_encoding)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # missing() must be read before match.arg() reassigns case_handling below.
  # The host is a parsed component, so no value is confined to clean_url here
  # (ADR 0020 D4a). "lower" folds the host exactly as the governed
  # "lower_host" does (they differ on the path only), so it is checked as
  # that value.
  supplied_case <- if (missing(case_handling)) {
    NULL
  } else {
    match.arg(case_handling)
  }
  if (identical(supplied_case, "lower")) {
    supplied_case <- "lower_host"
  }
  .check_url_standard_conflicts(url_standard, .governed_supplied(
    case_handling = supplied_case
  ), clean_only = FALSE, component = "host")
  case_handling <- match.arg(case_handling)
  .extract_from_urls(url, "host",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = source,
    case_handling = case_handling,
    subdomain_levels_to_keep = subdomain_levels_to_keep,
    host_encoding = host_encoding,
    url_standard = url_standard,
    engine = engine
  )
}

#' Get the path
#'
#' The part between the host and the `?`, such as `/shop/shoes`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param case_handling The path always keeps its letter case, so `"lower_host"`
#'   (default) and `"keep"` are the same, and the other values are an error.
#' @param path_normalization,path_normalisation The steps `.` and `..` are
#'   always resolved, and only `"dot_segments"` is accepted. For a path in lower
#'   case or without repeated slashes, see [get_clean_url()].
#' @param trailing_slash_handling,index_page_handling Accepted, but without
#'   effect here: `/dir` and `/dir/` are two paths. [get_clean_url()] can remove
#'   a slash or an index page.
#' @return A character vector. Characters that don't belong in a path are
#'   escaped, and under WHATWG escapes stay as written. Use
#'   `path_encoding = "decode"` for a readable path. It can hold invisible
#'   characters, so escape it before you put it in a page or a log.
#' @export
#' @examples
#' get_path("https://example.com/some/./path?query=1")
#'
#' school <- "https://example.com/\u00e9cole"
#' get_path(school)
#' get_path(school, path_encoding = "decode")
get_path <- function(
  url,
  protocol_handling = "keep",
  case_handling = c("lower_host", "keep", "lower", "upper"),
  trailing_slash_handling = c("none", "add", "strip"),
  index_page_handling = c("keep", "strip"),
  path_normalization = c("none", "collapse_slashes", "dot_segments", "both"),
  path_encoding = c("keep", "encode", "decode"),
  scheme_policy = c("require", "infer"),
  scheme_acceptance = c("general", "web"),
  url_standard = "whatwg",
  path_normalisation = NULL,
  missing_scheme = NULL
) {
  # `path_normalisation` is the British-spelling alias (SEOR-oytkybis). The
  # assignment clears missing(path_normalization), so the alias counts as
  # explicitly supplied below, exactly like the US spelling.
  if (!is.null(path_normalisation)) {
    path_normalization <- .resolve_path_normalisation_alias(
      !missing(path_normalization) && !is.null(path_normalization),
      path_normalisation
    )
  }
  default_norm <- missing(path_normalization) || is.null(path_normalization)
  # url_standard validation + conflict check must read missing() BEFORE the
  # match.arg() reassignments below (assignment can make missing() FALSE).
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # `path_encoding` is orthogonal (ADR 0011): not passed here, never conflicts.
  # The path is a parsed component, so no value is confined to clean_url here
  # (ADR 0020 D4a). "keep" leaves the path's case exactly as the governed
  # "lower_host" does (they differ on the host only), so it is checked as
  # that value.
  supplied_case <- if (missing(case_handling)) {
    NULL
  } else {
    match.arg(case_handling)
  }
  if (identical(supplied_case, "keep")) {
    supplied_case <- "lower_host"
  }
  .check_url_standard_conflicts(url_standard, .governed_supplied(
    path_normalization =
      if (default_norm) NULL else match.arg(path_normalization),
    case_handling = supplied_case
  ), clean_only = FALSE, component = "path")
  case_handling <- match.arg(case_handling)
  trailing_slash_handling <- .option_value(
    "trailing_slash_handling", trailing_slash_handling
  )
  index_page_handling <- match.arg(index_page_handling)
  path_normalization <- match.arg(path_normalization)
  path_encoding <- match.arg(path_encoding)
  # Path is unaffected by www/subdomain handling.
  .extract_from_urls(url, "path",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    protocol_handling = protocol_handling,
    case_handling = case_handling,
    trailing_slash_handling = trailing_slash_handling,
    index_page_handling = index_page_handling,
    path_normalization = path_normalization,
    path_encoding = path_encoding,
    url_standard = url_standard
  )
}

#' Get the query
#'
#' The part after the `?`, as one string or as a list of its parameters.
#'
#' By default the string is made readable: escaped letters and accents are
#' decoded, so `caf%C3%A9` reads `café`. Escapes such as `%26` (`&`) and `%20`
#' (a space) stay, because decoding them could change what the query says. Use
#' `format = "list"` for the plain value of each parameter, or `decode = FALSE`
#' for the query as it stands in the URL.
#'
#' The options for the query are those of [get_clean_url()], but here nothing is
#' removed unless you ask. They work on the query of any scheme.
#'
#' @section Before you print or store it:
#' The list form decodes everything except `%00`, line breaks included. Bytes
#' that are not UTF-8, such as `%E9` for the `é` of an old Latin-1 site, become
#' the replacement character U+FFFD under WHATWG and stay escaped under RFC
#' 3986. The string form can hold unusual Unicode line breaks. Both come from
#' whoever wrote the URL, so escape them before you put them in a log, a page, a
#' shell command or a database query.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param format `"string"` (default) for one string per URL, or `"list"` for a
#'   list per URL with one element per parameter name.
#' @param query_handling `"keep"` (default) gives the whole query. `"filter"`
#'   drops known trackers, such as `utm_source` and `gclid`, `"allow"` keeps
#'   only the parameters named in `params_keep`, and `"drop"` removes all.
#' @param decode_plus `TRUE` reads a `+` in the value of a parameter as a space,
#'   as search pages write it. Default `FALSE`.
#' @param decode `TRUE` (default) makes the query readable, as the details say.
#'   `FALSE` gives it as it stands in the URL.
#' @return
#' * `format = "string"`: a character vector. `""` for a URL that ends in a bare
#'   `?`, and `NA` for a URL without a query or one that can't be read.
#' * `format = "list"`: a list with one element per URL, itself a named list. A
#'   parameter that comes twice has two values. A URL without a query gives an
#'   empty list.
#' @seealso [query_param_summary()] for a count of the parameters in many URLs.
#' @export
#' @examples
#' u <- "https://example.com/?id=42&utm_source=news&q=a%26b"
#' get_query(u)
#' get_query(u, format = "list")
#'
#' # Without the trackers, or with only the parameters you name.
#' get_query(u, query_handling = "filter")
#' get_query(u, query_handling = "allow", params_keep = "id")
#'
#' # As it stands in the URL.
#' get_query("https://example.com/?q=caf%C3%A9")
#' get_query("https://example.com/?q=caf%C3%A9", decode = FALSE)
get_query <- function(url,
                      protocol_handling = "keep",
                      format = c("string", "list"),
                      decode = TRUE,
                      query_handling = c("keep", "drop", "filter", "allow"),
                      params_keep = NULL,
                      params_drop = NULL,
                      params_case_sensitive = FALSE,
                      sort_params = FALSE,
                      empty_param_handling = c("keep", "drop"),
                      decode_plus = FALSE,
                      scheme_policy = c("require", "infer"),
                      scheme_acceptance = c("general", "web"),
                      url_standard = "whatwg",
                      missing_scheme = NULL) {
  format <- match.arg(format)
  query_handling <- match.arg(query_handling)
  empty_param_handling <- match.arg(empty_param_handling)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  decode <- .validate_flag(decode, "decode")
  .check_query_options(
    params_keep, params_drop, params_case_sensitive, decode_plus
  )
  sort_params <- .validate_flag(sort_params, "sort_params")

  url <- .url_vector(url)

  if (!.query_engine_active(query_handling, sort_params, empty_param_handling,
    decode_plus)) {
    return(.get_query_fast_path(url, protocol_handling, format, decode,
      scheme_policy, scheme_acceptance, url_standard, missing_scheme))
  }

  .get_query_engine_path(
    url, protocol_handling, format, decode, query_handling, params_keep,
    params_drop, params_case_sensitive, sort_params, empty_param_handling,
    decode_plus, scheme_policy, scheme_acceptance, url_standard, missing_scheme
  )
}

# Stop on a bad value of the options that say which parameters count as named.
.check_query_options <- function(params_keep, params_drop,
                                 params_case_sensitive, decode_plus) {
  .validate_param_patterns(params_keep, "params_keep")
  .validate_param_patterns(params_drop, "params_drop")
  .validate_flag(params_case_sensitive, "params_case_sensitive")
  .validate_flag(decode_plus, "decode_plus")
  invisible(NULL)
}

.query_engine_active <- function(query_handling, sort_params,
                                 empty_param_handling, decode_plus) {
  !(identical(query_handling, "keep") &&
    !sort_params &&
    identical(empty_param_handling, "keep") &&
    !decode_plus)
}

.get_query_fast_path <- function(url, protocol_handling, format, decode,
                                 scheme_policy, scheme_acceptance,
                                 url_standard, missing_scheme) {
  if (identical(format, "string")) {
    raw <- .component_with_empty_presence(url, "query",
      protocol_handling = protocol_handling,
      missing_scheme = missing_scheme,
      scheme_policy = scheme_policy,
      scheme_acceptance = scheme_acceptance,
      url_standard = url_standard
    )
    if (decode) {
      return(.decode_raw_query_strings(raw))
    }
    return(raw)
  }

  raw <- .extract_from_urls(url, "query",
    protocol_handling = protocol_handling,
    case_handling = "keep",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
  .map_distinct_queries(raw, function(distinct) {
    lapply(
      distinct, ._parse_query_string, decode = decode,
      url_standard = url_standard
    )
  })
}

# Stage A maps absent and empty queries and fragments to NA (ADR 0012 D2).
# The string accessors tell the two apart by the kind the parser recorded.
.component_with_empty_presence <- function(url, field, ...) {
  .extract_from_urls(url, NULL,
    transform = function(cols) {
      value <- cols[[field]]
      null_row <- attr(cols, "null_row")
      value[null_row] <- NA_character_
      value[.is(
        .recorded_presence(attr(cols, "parse_state"), field), "empty"
      )] <- ""
      value
    },
    ...
  )
}

# Apply `fun` (a vector in, one result per element out) to the distinct queries
# and give each row its own query's result. Two rows share a result only where
# bytes and mark both agree: match() alone calls a latin1 string equal to its
# UTF-8 twin and reads an unmarked one by the session locale. Matching copies
# all declared UTF-8 compares bytes in every locale, and a row whose mark
# differs from its match's is then computed on its own.
# Both parsers hand over ASCII queries today; this does not rely on it.
.map_distinct_queries <- function(raw, fun) {
  key <- raw
  Encoding(key) <- "UTF-8"
  first <- match(key, key)
  mark <- Encoding(raw)
  own <- which(mark != mark[first])
  first[own] <- own
  distinct <- which(first == seq_along(first))
  if (length(distinct) == length(raw)) {
    return(fun(raw))
  }
  fun(raw[distinct])[match(first, distinct)]
}

# The default decode: the RURL-eokizmdi rule (.path_decode_readable_one()), so
# a reserved triplet such as %26 stays encoded instead of becoming a delimiter.
# For a query without a "%" that rule only declares the bytes UTF-8, which is
# done here for all such rows at once.
.decode_raw_query_strings <- function(raw) {
  pct <- grepl("%", raw, fixed = TRUE, useBytes = TRUE)
  plain <- !pct & !is.na(raw)
  Encoding(raw[plain]) <- "UTF-8"
  if (any(pct)) {
    raw[pct] <- .map_distinct_queries(raw[pct], function(distinct) {
      vapply(distinct, function(q) {
        .catch_error(.path_decode_readable_one(q), function(e) q)
      }, character(1), USE.NAMES = FALSE)
    })
  }
  raw
}

.get_query_engine_path <- function(url, protocol_handling, format, decode,
                                   query_handling, params_keep, params_drop,
                                   params_case_sensitive, sort_params,
                                   empty_param_handling, decode_plus,
                                   scheme_policy, scheme_acceptance,
                                   url_standard, missing_scheme) {
  # A bare `?` reads as "" in the string form, as any present query does
  # under "drop". The list form gives list() either way.
  extract <- if (identical(format, "string")) {
    .component_with_empty_presence
  } else {
    .extract_from_urls
  }
  raw <- extract(url, "query",
    protocol_handling = protocol_handling,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
  if (identical(format, "string")) {
    return(.get_query_engine_string(
      raw, decode, query_handling, params_keep, params_drop,
      params_case_sensitive, sort_params, empty_param_handling, decode_plus,
      url_standard
    ))
  }

  .get_query_engine_list(
    raw, decode, query_handling, params_keep, params_drop,
    params_case_sensitive, sort_params, empty_param_handling, decode_plus,
    url_standard
  )
}

.query_surviving_pairs <- function(query, query_handling, params_keep,
                                   params_drop, params_case_sensitive,
                                   sort_params, empty_param_handling,
                                   decode_plus, url_standard) {
  ._query_surviving_pairs(
    query, query_handling, params_keep, params_drop, params_case_sensitive,
    sort_params, empty_param_handling, decode_plus, "builtin", url_standard
  )
}

.get_query_engine_string <- function(raw, decode, query_handling, params_keep,
                                     params_drop, params_case_sensitive,
                                     sort_params, empty_param_handling,
                                     decode_plus, url_standard) {
  .map_distinct_queries(raw, function(distinct) {
    vapply(distinct, function(query) {
      if (is.na(query)) {
        return(NA_character_)
      }
      .get_query_engine_string_one(
        query, decode, query_handling, params_keep, params_drop,
        params_case_sensitive, sort_params, empty_param_handling, decode_plus,
        url_standard
      )
    }, character(1), USE.NAMES = FALSE)
  })
}

.get_query_engine_string_one <- function(query, decode, query_handling,
                                         params_keep, params_drop,
                                         params_case_sensitive, sort_params,
                                         empty_param_handling, decode_plus,
                                         url_standard) {
  if (!decode) {
    return(._filter_query_params(
      query,
      query_handling = query_handling,
      params_keep = params_keep,
      params_drop = params_drop,
      params_case_sensitive = params_case_sensitive,
      sort_params = sort_params,
      empty_param_handling = empty_param_handling,
      decode_plus = decode_plus,
      url_standard = url_standard
    ))
  }
  if (identical(query_handling, "drop")) {
    return("")
  }
  sp <- .query_surviving_pairs(
    query, query_handling, params_keep, params_drop, params_case_sensitive,
    sort_params, empty_param_handling, decode_plus, url_standard
  )
  if (is.null(sp)) {
    return("")
  }
  key <- .query_readable_tokens(sp$raw_key, FALSE, decode_plus)
  val <- .query_readable_tokens(sp$raw_value, TRUE, decode_plus)
  .join_query_pairs(key, val, sp$has_eq)
}

# The decode = TRUE rendering of one surviving token, from its raw spelling (the
# matcher still sees the full decode). Every token decodes by the RURL-eokizmdi
# rule, the same as the default path, after decode_plus turns a value's `+` into
# a space; the rule leaves %00 and a malformed `%` as written.
.query_readable_tokens <- function(tokens, is_value, decode_plus) {
  vapply(tokens, function(x) {
    if (is_value && decode_plus) {
      x <- .bytes_replace(x, "+", " ", all = TRUE, fixed = TRUE)
    }
    .catch_error(.path_decode_readable_one(x), function(e) x)
  }, character(1), USE.NAMES = FALSE)
}

.get_query_engine_list <- function(raw, decode, query_handling, params_keep,
                                   params_drop, params_case_sensitive,
                                   sort_params, empty_param_handling,
                                   decode_plus, url_standard) {
  .map_distinct_queries(raw, function(distinct) {
    lapply(distinct, function(query) {
      if (is.na(query) || identical(query_handling, "drop")) {
        return(list())
      }
      .get_query_engine_list_one(
        query, decode, query_handling, params_keep, params_drop,
        params_case_sensitive, sort_params, empty_param_handling, decode_plus,
        url_standard
      )
    })
  })
}

.get_query_engine_list_one <- function(query, decode, query_handling,
                                       params_keep, params_drop,
                                       params_case_sensitive, sort_params,
                                       empty_param_handling, decode_plus,
                                       url_standard) {
  sp <- .query_surviving_pairs(
    query, query_handling, params_keep, params_drop, params_case_sensitive,
    sort_params, empty_param_handling, decode_plus, url_standard
  )
  if (is.null(sp)) {
    return(list())
  }
  if (decode) {
    .group_query_pairs(sp$dec_key, sp$dec_value)
  } else {
    .group_query_pairs(sp$raw_key, sp$raw_value)
  }
}

#' Get the fragment
#'
#' The part after the `#`. A browser uses it on the page and doesn't send it to
#' the server.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector, never decoded: under WHATWG, characters that
#'   don't belong in a fragment are escaped. `""` for a URL that ends in a bare
#'   `#`. `NA` for a URL without a fragment or one that can't be read.
#' @export
#' @examples
#' get_fragment("https://example.com/path#section")
#' get_fragment(c("https://example.com/#", "https://example.com/"))
get_fragment <- function(url, protocol_handling = "keep",
                         scheme_policy = c("require", "infer"),
                         scheme_acceptance = c("general", "web"),
                         url_standard = "whatwg",
                         missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  .component_with_empty_presence(url, "fragment",
    protocol_handling = protocol_handling,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
}

#' Get the port
#'
#' The number after the host, such as 8080.
#'
#' Under WHATWG the scheme's own port is not part of the URL, so
#' `https://example.com:443/` gives `NA`, just like `https://example.com/`.
#' Under RFC 3986 a written port is always given.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return An integer vector. `NA` for a URL without a port or one that can't be
#'   read. Under RFC 3986 a port above 2147483647, R's largest integer, makes
#'   the whole URL unreadable.
#' @export
#' @examples
#' get_port(c("https://example.com:8080/", "https://example.com:443/"))
#' get_port("https://example.com:443/", url_standard = "rfc3986")
get_port <- function(url, protocol_handling = "keep",
                     scheme_policy = c("require", "infer"),
                     scheme_acceptance = c("general", "web"),
                     url_standard = "whatwg",
                     missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  .extract_from_urls(url, "port",
    null_value = NA_integer_,
    transform = as.integer,
    protocol_handling = protocol_handling,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
}

#' Get the user name
#'
#' The user name in a URL such as `ftp://user:password@example.com/`.
#'
#' A `mailto:` address has no user. Use [get_mailto_recipients()] to read its
#' recipients.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector, never decoded: under WHATWG, characters that
#'   don't belong in a user name are escaped. `NA` for a URL without a user name
#'   or one that can't be read.
#' @seealso [get_password()], [get_userinfo()]
#' @export
#' @examples
#' get_user("ftp://user:password@ftp.example.com/file.txt")
#' get_user("mailto:jane@example.com")
get_user <- function(url, protocol_handling = "keep",
                     scheme_policy = c("require", "infer"),
                     scheme_acceptance = c("general", "web"),
                     url_standard = "whatwg",
                     missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  .extract_from_urls(url, "user",
    protocol_handling = protocol_handling,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
}

#' Get the password
#'
#' The password in a URL such as `ftp://user:password@example.com/`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector, never decoded: under WHATWG, characters that
#'   don't belong in a password are escaped. `NA` for a URL without a password
#'   or one that can't be read.
#'
#'   `user:pw@host.example` has no password here: the standard reads `user` as
#'   the scheme and the rest as a path.
#' @seealso [get_user()], [get_userinfo()]. [format_url()] hides the password of
#'   a URL you want to show, also in `user:pw@host.example`.
#' @export
#' @examples
#' get_password("ftp://user:password@ftp.example.com/file.txt")
get_password <- function(url, protocol_handling = "keep",
                         scheme_policy = c("require", "infer"),
                         scheme_acceptance = c("general", "web"),
                         url_standard = "whatwg",
                         missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  .extract_from_urls(url, "password",
    protocol_handling = protocol_handling,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard
  )
}

#' Get the user name and password together
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector: `user`, `user:password`, or `:password` for a URL
#'   with a password and no user name. `NA` for a URL with neither, or one that
#'   can't be read.
#' @seealso [get_user()], [get_password()]
#' @export
#' @examples
#' get_userinfo("ftp://user:password@ftp.example.com/file.txt")
#' get_userinfo("ftp://user@ftp.example.com/file.txt")
get_userinfo <- function(url, protocol_handling = "keep",
                         scheme_policy = c("require", "infer"),
                         scheme_acceptance = c("general", "web"),
                         url_standard = "whatwg",
                         missing_scheme = NULL) {
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  .extract_from_urls(url, NULL,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    url_standard = url_standard,
    transform = function(cols) {
      # What the WHATWG serializer writes in front of the "@" (URL Standard
      # section 4.5): the user name, and ":" with the password where that is not
      # empty, a user name or not (#85). NA where both are empty or absent, null
      # rows included.
      user <- cols$user
      password <- cols$password
      user[is.na(user)] <- ""
      has_password <- !is.na(password) & nzchar(password)
      out <- user
      out[has_password] <- paste0(
        user[has_password], ":", password[has_password]
      )
      out[!nzchar(out)] <- NA_character_
      out
    },
    protocol_handling = protocol_handling
  )
}

# Derive the subdomain labels for a vector of parsed rows, from the engine's
# host + domain + is_ip_host columns. For each row: lowercase host and domain,
# strip the ".<domain>" suffix, split the remaining prefix into labels, and
# (unless include_www) drop a lone leading www/www[0-9]* label. A row yields
# character(0) when there is no subdomain -- IP host, empty/NA host or domain
# (which includes null/unparseable rows, whose columns are NA), suffix
# mismatch, or an empty prefix. host and domain honor host_encoding upstream,
# so they share one spelling and the suffix strip matches directly (no forced
# Unicode decode); domain already reflects the requested section.
.subdomain_labels_vec <- function(host, domain, is_ip_host, include_www) {
  n <- length(host)
  result <- rep(list(character(0)), n)

  host_l <- .ascii_tolower(host)
  domain_l <- .ascii_tolower(domain)
  # Candidate rows: real host + domain and not an IP host. is_ip_host is TRUE
  # only for genuine IPs; FALSE or NA (null rows) is treated as non-IP, and the
  # host/domain NA checks then exclude the null rows anyway.
  not_ip <- is.na(is_ip_host) | !is_ip_host
  usable <- not_ip &
    !is.na(host_l) & nzchar(host_l) &
    !is.na(domain_l) & nzchar(domain_l)
  if (!any(usable)) {
    return(result)
  }

  # The prefix is cut in bytes (ADR 0019): endsWith() compares bytes, and the
  # host and suffix lengths are both bytes of the same strings, so the cut
  # lands on the "." before the suffix whatever the host spells. stringi's
  # stri_sub() read past a U+FEFF that starts the host while stri_length()
  # counted it, so `\ufeffh.example.com` once lost the mark and gave `h`
  # (RURL-fyiadctm); a byte cut counts the mark like any other code point.
  suffix <- character(n)
  suffix[usable] <- paste0(".", domain_l[usable])
  # An encoded host has the labels of the name that `domain` comes from
  # (RUL-046). Without such a name it has those it is written with, unless a
  # triplet hides the registered domain.
  at <- which(usable & .detects(host, "%"))
  at <- at[!is.na(.finished_name_vec(host[at])) |
             !endsWith(host_l[at], suffix[at])]
  host_l[at] <- .ascii_tolower(.lookup_name_vec(host[at]))
  ends <- logical(n)
  ends[usable] <- .is(endsWith(host_l[usable], suffix[usable]), TRUE)

  take <- which(ends)
  sub_part <- .bytes_cut(
    host_l[take],
    1L,
    nchar(host_l[take], type = "bytes") - nchar(suffix[take], type = "bytes")
  )
  have_sub <- take[nzchar(sub_part)]
  if (length(have_sub) == 0L) {
    return(result)
  }

  # One list-vectorized split over the rows that actually carry a prefix.
  labels_list <- strsplit(sub_part[nzchar(sub_part)], ".", fixed = TRUE)
  if (!include_www) {
    lone_www <- vapply(
      labels_list,
      function(labels) length(labels) == 1L && grepl("^www[0-9]*$", labels[1]),
      logical(1)
    )
    labels_list[lone_www] <- lapply(labels_list[lone_www], `[`, -1L)
  }
  result[have_sub] <- labels_list
  result
}

#' Get the subdomain
#'
#' The part of the host before the registered domain: `blog` for
#' `https://blog.example.co.uk/`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @param include_www `FALSE` (default) ignores a `www.` that is the only
#'   subdomain. A `www` before another subdomain is always kept. `TRUE` keeps
#'   both.
#' @param format `"string"` (default) for one string per URL, or `"labels"` for
#'   a list that holds the parts between the dots.
#' @param source The old name of `tld_source`.
#' @return With `"string"` a character vector, `NA` where there is no subdomain.
#'   With `"labels"` a list of character vectors, empty where there is none.
#' @seealso [get_domain()], [get_host()]
#' @export
#' @examples
#' get_subdomain(c(
#'   "https://blog.example.co.uk/",
#'   "https://www.example.co.uk/",
#'   "https://www.blog.example.co.uk/"
#' ))
#' get_subdomain("https://www.example.co.uk/", include_www = TRUE)
#' get_subdomain("https://a.b.example.com/", format = "labels")
get_subdomain <- function(url,
                          protocol_handling = "keep",
                          www_handling = "none",
                          tld_source = c("all", "private", "icann"),
                          include_www = FALSE,
                          format = c("string", "labels"),
                          host_encoding = c("keep", "idna", "unicode"),
                          scheme_policy = c("require", "infer"),
                          scheme_acceptance = c("general", "web"),
                          url_standard = "whatwg",
                          engine = NULL,
                          missing_scheme = NULL,
                          source = NULL) {
  tld_source <- .renamed("tld_source", "source")
  tld_source <- match.arg(tld_source)
  format <- match.arg(format)
  host_encoding <- match.arg(host_encoding)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  include_www <- .validate_flag(include_www, "include_www")

  # One engine pass with the deliberate subdomain profile (case = "lower" so the
  # suffix comparison is case-insensitive; host_encoding shared by host+domain),
  # then vectorized label derivation. field = NULL hands the column list to the
  # transform, which returns the per-row label list.
  results <- .extract_from_urls(url, NULL,
    include_www = include_www,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    transform = function(cols) {
      .subdomain_labels_vec(
        cols$host, cols$domain, cols$is_ip_host, include_www
      )
    },
    protocol_handling = protocol_handling,
    www_handling = www_handling,
    tld_source = tld_source,
    case_handling = "lower",
    host_encoding = host_encoding,
    url_standard = url_standard,
    engine = engine
  )

  if (format == "labels") {
    return(results)
  }

  vapply(results, function(labels) {
    if (length(labels) == 0) {
      return(NA_character_)
    }
    paste(labels, collapse = ".")
  }, character(1), USE.NAMES = FALSE)
}

#' Get the public suffix (TLD)
#'
#' The ending under which people register names: `com`, but also `co.uk` and
#' `github.io`. It comes from the Public Suffix List.
#'
#' @param url A character vector of URLs, or a factor.
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @inheritParams safe_parse_url
#' @param source The old name of `tld_source`.
#' @return A character vector. `NA` where [get_domain()] gives it, except for a
#'   host that is itself a suffix, such as `co.uk`.
#' @seealso [get_domain()]
#' @export
#' @examples
#' get_tld(c("https://example.com/", "https://www.example.co.uk/"))
#'
#' get_tld("https://user.github.io/")
#' get_tld("https://user.github.io/", tld_source = "icann")
get_tld <- function(url, tld_source = c("all", "private", "icann"),
                    host_encoding = c("keep", "idna", "unicode"),
                    scheme_policy = c("require", "infer"),
                    scheme_acceptance = c("general", "web"),
                    url_standard = "whatwg",
                    engine = NULL,
                    missing_scheme = NULL,
                    source = NULL) {
  tld_source <- .renamed("tld_source", "source")
  tld_source <- match.arg(tld_source)
  host_encoding <- match.arg(host_encoding)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # case_handling is immaterial to the tld output (the TLD is derived from the
  # normalized host, independent of the clean_url case policy); "lower" is
  # retained as an explicit, stable profile rather than aligned to the
  # "lower_host" default to avoid a cache-key/output change (RURL-actrnerd).
  .extract_from_urls(url, "tld",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    tld_source = tld_source,
    case_handling = "lower",
    host_encoding = host_encoding,
    url_standard = url_standard,
    engine = engine
  )
}

#' Tell domain names from IP addresses
#'
#' Says what kind of host each URL has.
#'
#' The answer depends on the standard. A browser takes `http://2130706433/` for
#' the IP address 127.0.0.1, so it is `"ipv4"` under WHATWG. RFC 3986 takes it
#' for a name.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector:
#'   * `"domain"`: a name with a registered domain, such as `www.example.com`.
#'   * `"reg-name"`: any other name, such as `localhost`.
#'   * `"ipv4"`, `"ipv6"`: an IP address.
#'   * `"ipvfuture"`: an address such as `[v1.x]`, under RFC 3986 only.
#'   * `"missing"`: the URL has no host, such as `mailto:jane@example.com`.
#'   * `NA`: the URL can't be read.
#' @seealso [check_hosts()] to test hosts against rules, [get_url_diagnostics()]
#'   for IP addresses in disguise.
#' @export
#' @examples
#' get_host_type(c(
#'   "https://example.com/", "http://localhost/",
#'   "http://192.168.0.1/", "http://2130706433/"
#' ))
#' get_host_type("http://2130706433/", url_standard = "rfc3986")
get_host_type <- function(url, url_standard = "whatwg",
                          scheme_policy = c("require", "infer"),
                          scheme_acceptance = c("general", "web"),
                          missing_scheme = NULL) {
  url <- .url_vector(url)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  opts <- .parse_options(url_standard = url_standard,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy, scheme_acceptance = scheme_acceptance)
  ._url_metadata_vec(url, opts)$host_type
}

#' Report what is unusual about a URL
#'
#' Gives short codes for things worth knowing about a URL that was read, such as
#' an IP address written as one number (`ipv4-number-form`), a login in the URL
#' (`invalid-credentials`) or a host that other programs read differently
#' (`host-depends-on-parser`). Use them to pick out URLs for a closer look.
#'
#' A code is a fact, not a fault. Some describe quite ordinary URLs: a `mailto:`
#' address carries `transform-skipped-ineligible-scheme`, because most cleaning
#' options don't work on it.
#'
#' @section An empty result is no clean bill:
#' The codes cover selected facts. A URL without any can still break its
#' standard's rules, lead to a private address or be read differently by another
#' program. `http://[::1]/` leads to your own machine and has no code. To
#' check a URL before you download it, see "Check the URL you download" in
#' `vignette("url-standard")`.
#'
#' For three codes the absence does say something: `ipv6-non-canonical`,
#' `ipv6-embedded-ipv4` and `domain-invalid-ace-label` are given for every URL
#' they apply to, as described below.
#'
#' @section Codes for URLs that could not be read:
#' A URL that can't be read has no codes, with a few exceptions that say why.
#' Two of them exist under RFC 3986 only, and always come alone:
#'
#' * `unicode-outside-rfc3986-uri`: the URL holds characters such as `ä`. RFC
#'   3986 allows them only in escaped form, here `%C3%A4` (sections 2 and 2.5).
#'   The code is given only if escaping them would make the URL readable. Or use
#'   `url_standard = "whatwg"`, which reads them.
#' * `port-out-of-integer-range`: the port is above 2147483647, the largest
#'   integer in R. RFC 3986 has no upper limit, but the `port` column does. The
#'   code is given only if the port is the one thing wrong.
#'
#' @section Diagnostic vocabulary (canonical):
#'   These are all the codes. Those marked \emph{general} are given only with
#'   \code{scheme_acceptance = "general"}, the default. Unless noted, a code can
#'   occur under both standards. Codes about the host or the login need a URL
#'   with a host. A \code{mailto:} address has none:
#'   \code{\link{get_mailto_recipients}} describes its recipients.
#'
#'   \strong{Host --- IPv4 shape.} Facts about a host written as, or coerced
#'   to, an IPv4 address; security filters typically reject all of them.
#'   Percent-escapes, fullwidth digits and one trailing dot do not hide the
#'   number, under either standard. An address in the usual form
#'   (\code{8.8.8.8}, also as \code{8.8.8.8.}) has none of them.
#'   \itemize{
#'     \item \code{ipv4-number-form} --- numeric IPv4 shorthand instead of
#'       dotted decimal.
#'     \item \code{ipv4-non-dotted} --- a whole-host number parsed/coerced to
#'       IPv4 in WHATWG mode.
#'     \item \code{ipv4-short-form} --- fewer than four dotted parts.
#'     \item \code{ipv4-non-decimal} --- hex or octal notation participated in
#'       IPv4 parsing.
#'     \item \code{ipv4-octal} --- octal interpretation changed the apparent
#'       address value.
#'     \item \code{ipv4-leading-zero} --- a dotted decimal-looking part had a
#'       leading zero.
#'     \item \code{ipv4-out-of-range} --- a dotted part exceeds 255 (fatal
#'       under \code{"whatwg"}; flags a numeric-looking \code{reg-name} under
#'       \code{"rfc3986"}, e.g. \code{256.1.1.1}).
#'   }
#'
#'   \strong{Host --- IPv6 shape.} Facts about an IPv6 literal host, keyed to
#'   the literal as written and identical under both standards. Both are
#'   \strong{complete} for every literal the standard parses: each fires on
#'   every such host its definition covers, so its absence can be relied on.
#'   Only a host classified as \code{"ipv6"} (see \code{\link{get_host_type}})
#'   reports them: a zone ID is a parse failure under both standards, and an
#'   \code{IPvFuture} literal is never an IPv6 host.
#'   \itemize{
#'     \item \code{ipv6-non-canonical} --- the literal is not the WHATWG URL
#'       Standard's IPv6 serialization of its address: leading zeros, an
#'       uncompressed or wrongly chosen zero run, uppercase hex digits, or a
#'       dotted IPv4 tail (\code{[0:00::0:1]}, \code{[::ffff:127.0.0.1]}).
#'       That serialization follows RFC 5952 section 4 but never uses the
#'       section 5 mixed notation, so a literal written the way section 5
#'       recommends still fires it.
#'     \item \code{ipv6-embedded-ipv4} --- the address carries an IPv4
#'       address under one of the embeddings \code{raddr::addr_embedded_kind()}
#'       recognizes: IPv4-mapped, IPv4-compatible, IPv4-translated, the NAT64
#'       well-known and local-use prefixes, 6to4, Teredo and ISATAP
#'       (\code{[::ffff:7f00:1]}, \code{[64:ff9b::7f00:1]}). Use
#'       \code{raddr::addr_embeddings()} for the kind and the IPv4 address.
#'       Absence means raddr recognizes no embedding, not that the address
#'       cannot reach IPv4: a network-specific NAT64 prefix (RFC 6052 section
#'       2.2) is not visible from the address alone. A caller who knows its
#'       prefix can test for it with \code{raddr::addr_nat64_embeddings()}.
#'   }
#'
#'   \strong{Host --- names.} Whether the parts of the name, its labels, follow
#'   the rules for domain names. IP addresses have none of these codes.
#'   \itemize{
#'     \item \code{domain-label-too-long} --- a label exceeds the DNS 63-byte
#'       limit.
#'     \item \code{domain-name-too-long} --- the whole name exceeds the DNS
#'       253-byte limit.
#'     \item \code{domain-empty-label} --- the host contains an empty label
#'       (a \code{".."} run, or a leading dot).
#'     \item \code{domain-hyphen-violation} --- a label starts or ends with a
#'       hyphen, or has \code{"--"} as its third and fourth character without
#'       starting with \code{xn--}.
#'     \item \code{domain-std3-violation} --- a label holds a character other
#'       than letters, digits and hyphens, such as \code{_}.
#'     \item \code{domain-invalid-ace-label} --- a label starts with
#'       \code{xn--}, the mark of an international name, but isn't one that was
#'       encoded properly. Exactly: its Punycode
#'       decode fails (including an empty or all-ASCII result), or the decoded
#'       label fails the UTS #46 Validity Criteria (section 4.1) under the
#'       WHATWG URL Standard's non-strict flags (\code{CheckHyphens},
#'       \code{UseSTD3ASCIIRules} and \code{VerifyDnsLength} false;
#'       \code{CheckBidi} and \code{CheckJoiners} true). Each such label is
#'       judged on its own, so criterion 9 applies as though the label were
#'       the whole name: a label that is valid alone but fails the Bidi rule
#'       only because another label makes the name a Bidi domain name does not
#'       fire it. A label longer than 16,384 octets, which no DNS name can
#'       hold, fires it without being decoded. The host still
#'       parses: under \code{"whatwg"} the domain parser keeps an ASCII host
#'       whose ToASCII fails, lowercased. Unlike the rest of this vocabulary,
#'       this token is \strong{complete}: it fires on every host meeting the
#'       predicate, so its absence can be relied on. It can co-fire with
#'       \code{domain-hyphen-violation} (a decoded label beginning
#'       \code{xn--} breaks both the strict and the non-strict hyphen rule),
#'       and with \code{domain-empty-label} when another label is empty. Hyphen,
#'       STD3 and length facts alone never fire it. Where it fires, those three
#'       facts can be missing: they are computed only for a host whose relaxed
#'       UTS #46 processing succeeds as a whole.
#'     \item \code{host-charset-shimmed} --- \code{"whatwg"} only: the host
#'       holds a character that WHATWG allows but no domain name has
#'       (\code{! $ & ( ) * + , ; =}, a quotation mark, an apostrophe, a grave
#'       accent or a brace).
#'   }
#'
#'   \strong{Path.}
#'   \itemize{
#'     \item \code{encoded-dot-segment} --- an encoded-dot segment
#'       (\code{\%2e} / \code{\%2e\%2e}, any hex case) that was resolved like a
#'       plain dot segment.
#'     \item \code{encoded-reserved-path-byte} --- the preserved path still
#'       carries an encoded reserved byte (\code{\%2F}, \code{\%3F},
#'       \code{\%23}) held as data rather than as a separator.
#'   }
#'
#'   \strong{Scheme.}
#'   \itemize{
#'     \item \code{scheme-inferred} --- the text has no scheme that rurl reads
#'       as one, and you asked for one with \code{missing_scheme},
#'       \code{scheme_policy} or \code{scheme_relative_handling}. In
#'       \code{data:9200/x}, \code{data} is then a host and \code{9200} a port;
#'       a browser reads a scheme.
#'   }
#'
#'   \strong{Port.} The port as written, compared with the scheme's own
#'   port in the WHATWG URL Standard. \code{port_handling} plays no part.
#'   \itemize{
#'     \item \code{explicit-default-port} --- the port was written out and
#'       equals the scheme's default.
#'     \item \code{non-default-port} --- a port is present and is not the
#'       scheme's default (including any port on a scheme with no defined
#'       default).
#'     \item \code{port-out-of-integer-range} --- \code{"rfc3986"} only: the
#'       URL could not be read because its port is too large. See above.
#'   }
#'
#'   \strong{Input shape --- WHATWG cleanup.} All four are \code{"whatwg"}
#'   only.
#'   \itemize{
#'     \item \code{invalid-reverse-solidus} --- a literal \code{\\} was
#'       reinterpreted as \code{/} (special schemes only).
#'     \item \code{host-depends-on-parser} --- that \code{\\} ends the host,
#'       and an \code{@} follows it before the next \code{/}, \code{?} or
#'       \code{#}: \code{http://good.example\\@@evil.example/}. The WHATWG URL
#'       Standard reads host \code{good.example}; a parser that takes the
#'       \code{\\} for plain data, curl among them, reads \code{evil.example}.
#'       Absence proves nothing about what another parser reads.
#'     \item \code{control-char-stripped} --- an ASCII tab/LF/CR was removed
#'       from the interior of the input.
#'     \item \code{leading-trailing-stripped} --- a leading and/or trailing run
#'       of control characters or spaces was removed.
#'   }
#'
#'   \strong{Rules of one standard or one scheme.}
#'   \itemize{
#'     \item \code{invalid-URL-unit} --- WHATWG validation error: a malformed
#'       \code{\%}-escape or a non-URL code point. \code{"whatwg"} only.
#'     \item \code{invalid-credentials} --- WHATWG validation error:
#'       credentials (userinfo) are present. \code{"whatwg"} only.
#'     \item \code{unicode-outside-rfc3986-uri} --- \code{"rfc3986"} only:
#'       the URL could not be read because it holds non-ASCII characters. See
#'       above.
#'     \item \code{transform-skipped-ineligible-scheme} --- \emph{general};
#'       the scheme is not http or https, so the options for \code{www.},
#'       the trailing slash, the index page and the query don't work on it.
#'     \item \code{ws-fragment-forbidden} --- \emph{general}; a fragment on a
#'       \code{ws:}/\code{wss:} URL (RFC 6455).
#'     \item \code{ws-userinfo-forbidden} --- \emph{general}; userinfo on a
#'       \code{ws:}/\code{wss:} URL (RFC 6455).
#'     \item \code{mailto-fragment-discouraged} --- \emph{general}; a fragment
#'       on a \code{mailto:} URL (RFC 6068).
#'     \item \code{tel-missing-phone-context} --- \emph{general}; a local
#'       \code{tel:} number with no \code{phone-context} (RFC 3966).
#'     \item \code{data-missing-comma} --- \emph{general}; a \code{data:} URL
#'       with no \code{","} separator (RFC 2397).
#'     \item \code{file-non-absolute-path} --- \emph{general}; a
#'       non-absolute \code{file:} path under \code{"rfc3986"}.
#'     \item \code{file-userinfo-extension} --- \emph{general}; userinfo on a
#'       \code{file:} URL, permitted by RFC 8089 Appendix E.1's non-normative
#'       extended grammar.
#'     \item \code{file-component-outside-rfc8089} --- \emph{general}; a port,
#'       query or fragment on a \code{file:} URL, inherited from generic
#'       RFC 3986.
#'   }
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return For one URL, a character vector of codes, empty if there are none.
#'   For any other number of URLs, a list with such a vector for each.
#' @seealso [url_readings()] to see where the two standards read a URL
#'   differently, [get_host_type()], [check_hosts()].
#' @export
#' @examples
#' get_url_diagnostics("https://example.com/")
#' get_url_diagnostics("http://2130706433/")
#'
#' # Browsers go to good.example, curl goes to evil.example.
#' get_url_diagnostics("http://good.example\\@@evil.example/")
#'
#' # For several URLs the result is a list.
#' urls <- c("https://example.com/", "https://user:pw@@example.com/")
#' codes <- get_url_diagnostics(urls)
#' urls[lengths(codes) > 0]
get_url_diagnostics <- function(url, url_standard = "whatwg",
                                scheme_policy = c("require", "infer"),
                                scheme_acceptance = c("general", "web"),
                                scheme_relative_handling = "keep",
                                missing_scheme = NULL) {
  url <- .url_vector(url)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  opts <- .parse_options(url_standard = url_standard,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy, scheme_acceptance = scheme_acceptance,
    scheme_relative_handling = scheme_relative_handling)
  diagnostics <- ._url_metadata_vec(url, opts)$diagnostics
  # length-1 url -> the bare token vector; length-n (incl. 0) -> list of n.
  if (length(url) == 1L) {
    return(diagnostics[[1L]])
  }
  diagnostics
}

#' Tell web schemes from others
#'
#' WHATWG calls six schemes special and has its own rules for them: `http`,
#' `https`, `ws`, `wss`, `ftp` and `file`. This function says whether the scheme
#' of each URL is one of them.
#'
#' These are not the schemes that `scheme_acceptance = "web"` lets in. That
#' option takes `ftps`, which is not special, and leaves out `ws` and `wss`.
#'
#' @param url A character vector of URLs, or a factor.
#' @inheritParams safe_parse_url
#' @return A character vector, never `NA`: `"special"`, `"non-special"`, or
#'   `"missing-or-error"` for a URL without a scheme, one that can't be read or
#'   one that is not let in.
#' @seealso [get_scheme()], [check_schemes()]
#' @export
#' @examples
#' get_scheme_class(c(
#'   "https://example.com/", "mailto:jane@example.com", "example.com"
#' ))
get_scheme_class <- function(url, url_standard = "whatwg",
                             scheme_policy = c("require", "infer"),
                             scheme_acceptance = c("general", "web"),
                             missing_scheme = NULL) {
  url <- .url_vector(url)
  url_standard <- .validate_url_standard(url_standard)
  missing_scheme <- .missing_scheme()
  # As get_scheme() reads it, which would take the options passed on to it here
  # for ones that the caller named beside `missing_scheme`.
  scheme <- .extract_from_urls(url, "scheme",
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance,
    case_handling = "lower",
    url_standard = url_standard
  )
  .scheme_class_vec(scheme)
}

# The `.SCHEME_CLASSES` token of each parsed scheme.
.scheme_class_vec <- function(scheme) {
  out <- rep("non-special", length(scheme))
  out[is.na(scheme)] <- "missing-or-error"
  out[scheme %in% .WHATWG_SPECIAL_SCHEMES] <- "special"
  out
}

#' Count the query parameters in a list of URLs
#'
#' Shows which parameters your URLs carry, how often, and with which values. Use
#' it before you clean a list, to decide what to keep: the column `would_drop`
#' says whether `query_handling = "filter"` would remove the parameter.
#'
#' Letter case counts in a name, so `utm_source` and `UTM_SOURCE` get two rows.
#' `would_drop` ignores letter case unless `params_case_sensitive = TRUE`. It is
#' worked out for the first URL that has the parameter, and is `FALSE` for
#' schemes other than http and https, whose query is not filtered by default.
#'
#' URLs without a scheme, such as `example.com/?id=1`, are not counted.
#'
#' @param urls A character vector of URLs, or a factor.
#' @param level `"param"` (default) for one row per parameter name, or `"value"`
#'   for one row per name and value.
#' @param decode_plus `TRUE` reads a `+` in the value of a parameter as a space,
#'   as search pages write it. Default `FALSE`.
#' @inheritParams safe_parse_url
#' @return A data frame.
#'   * `level = "param"`: `param`, `n` (how often it occurs), `n_urls` (how many
#'     elements of `urls` have it), `example_value`, `example_url`,
#'     `would_drop`. The examples come from the first URL that has the
#'     parameter.
#'   * `level = "value"`: `param`, `value`, `n`, `n_urls`, `example_url`,
#'     `would_drop`.
#'
#'   It has no rows if no URL has a query.
#' @seealso [get_clean_url()], [get_query()]
#' @export
#' @examples
#' urls <- c(
#'   "https://example.com/?utm_source=news&id=42",
#'   "https://example.com/watch?v=abc&utm_source=x",
#'   "https://example.com/?id=99"
#' )
#' query_param_summary(urls)
#' query_param_summary(urls, level = "value")
#'
#' # What would go if you also dropped "id"?
#' query_param_summary(urls, params_drop = "id")
query_param_summary <- function(urls,
                                level = c("param", "value"),
                                params_keep = NULL,
                                params_drop = NULL,
                                params_case_sensitive = FALSE,
                                empty_param_handling = c("keep", "drop"),
                                decode_plus = FALSE) {
  level <- match.arg(level)
  empty_param_handling <- match.arg(empty_param_handling)
  .check_query_options(
    params_keep, params_drop, params_case_sensitive, decode_plus
  )
  urls <- .url_vector(urls, "urls")

  # Read the faithful raw query for every URL in one engine pass, then decompose
  # each into its ordered occurrences. would_drop is a FILTER-mode preview, so
  # it reads the decision the cleaner makes on each one, and the row fact that
  # says which URLs the cleaner filters at all.
  cols <- ._parse_urls_cached(urls, .parse_options(), with_clean_url = FALSE)
  raw <- cols$query
  eligible <- attr(cols, "semantic_transform_eligible")

  per_url <- lapply(seq_along(raw), function(i) {
    found <- ._query_occurrences(
      raw[i], "filter", params_keep, params_drop, params_case_sensitive,
      empty_param_handling, decode_plus
    )
    if (is.null(found)) {
      return(NULL)
    }
    list(
      url_idx = rep.int(i, length(found$dec_key)),
      param = found$dec_key, value = found$dec_value,
      would_drop = eligible[i] & !found$survives
    )
  })
  per_url <- per_url[!vapply(per_url, is.null, logical(1))]

  cols_param <- c("param", "n", "n_urls", "example_value", "example_url",
    "would_drop")
  cols_value <- c("param", "value", "n", "n_urls", "example_url", "would_drop")
  if (length(per_url) == 0L) {
    empty_cols <- if (level == "param") cols_param else cols_value
    return(.empty_query_summary(empty_cols))
  }

  url_idx <- unlist(lapply(per_url, `[[`, "url_idx"), use.names = FALSE)
  param <- unlist(lapply(per_url, `[[`, "param"), use.names = FALSE)
  value <- unlist(lapply(per_url, `[[`, "value"), use.names = FALSE)
  would_drop <- unlist(lapply(per_url, `[[`, "would_drop"), use.names = FALSE)

  # Group occurrences preserving first-seen order. At value level the group key
  # joins the numbers of the name and of the value, so the "." between them
  # can never collide.
  group_key <- if (level == "param") {
    param
  } else {
    paste(match(param, unique(param)), match(value, unique(value)), sep = ".")
  }
  groups <- .places_of_each(group_key)

  first <- vapply(groups, `[`, integer(1), 1L, USE.NAMES = FALSE)
  n <- unname(lengths(groups))
  n_urls <- vapply(
    groups, function(ix) length(unique(url_idx[ix])), integer(1),
    USE.NAMES = FALSE
  )

  out <- data.frame(
    param = param[first],
    n = as.integer(n),
    n_urls = n_urls,
    example_url = urls[url_idx[first]],
    would_drop = would_drop[first],
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  if (level == "param") {
    out$example_value <- value[first]
    return(out[, cols_param])
  }
  out$value <- value[first]
  out[, cols_value]
}

# A zero-row query-summary data.frame with the given columns typed to match a
# populated result (character/integer/logical), so callers get a stable shape
# even when no URL carries a query.
.empty_query_summary <- function(cols) {
  proto <- list(
    param = character(0), value = character(0), n = integer(0),
    n_urls = integer(0), example_value = character(0),
    example_url = character(0), would_drop = logical(0)
  )
  data.frame(proto[cols], stringsAsFactors = FALSE)
}
