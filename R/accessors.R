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
# - opts: the finished options (.parse_options()).
# - field: name of the result column to return, or NULL to hand the whole
#   column list to `transform` (used by the multi-column accessors, which
#   combine several columns vectorized and are responsible for their own
#   null-row handling).
# - null_value: written into the rows that failed to parse (the engine already
#   fills those with each field's default; this pins the accessor's contract
#   exactly regardless of the column default).
# - transform: applied (vectorized) to the extracted column, or to the whole
#   column list when field=NULL.
.extract_from_urls <- function(url, field, opts, null_value = NA_character_,
                               transform = identity) {
  url <- .url_vector(url)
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
#' `missing_scheme = "http"`, which reads it as `http://example.com:8080/a`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#'   A host with another suffix gets a warning.
#' @return A character vector:
#'   * `"ok"`; `"ok-ftp"` for ftp and ftps; `"ok-scheme-relative"` for `//host`
#'     under RFC 3986.
#'   * `"warning-no-tld"`: the host has no public suffix, such as `localhost`.
#'     `"warning-invalid-tld"`: its ending is not on the list, or pslr doesn't
#'     accept the name, as pslr 1.2.2 with the `_` of `my_shop.example.com`.
#'     `"warning-public-suffix"`: the host is itself a suffix, such as `co.uk`.
#'     The URL is read in all three cases.
#'   * `"warning-userinfo"`: a string such as `user@example.com`, read with
#'     `missing_scheme`.
#'   * `"error"`: could not be read.
#' @seealso [get_parse_verdicts()], [safe_parse_urls()]
#' @export
#' @examples
#' get_parse_status(c("https://example.com/", "http://localhost/", "not a url"))
#'
#' # No scheme: an error, unless you say how to read it.
#' get_parse_status("example.com/a")
#' get_parse_status("example.com/a", missing_scheme = "http")
get_parse_status <- function(url,
                             ...,
                             missing_scheme = NULL,
                             tld_source = c("all", "private", "icann"),
                             url_standard = "whatwg") {
  opts <- .call_options(
    "get_parse_status", list(...), missing_scheme = missing_scheme,
    tld_source = tld_source, url_standard = url_standard
  )
  .extract_from_urls(url, "parse_status", opts, null_value = "error")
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
#'   such rows give `NA`. [tidy_url()] has one option for both.
#' * Add `path_encoding = "decode"` if paths hold accents, or `"encode"` for the
#'   form that browsers request. Without one of them `/café` and `/caf%C3%A9`
#'   stay two URLs.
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
#' @param protocol_handling **Cleaning.** The scheme of the clean URL. It has no
#'   effect in a function that doesn't return one. `"keep"` (default) leaves it
#'   as read. `"https"` or `"http"` writes that scheme on every http and https
#'   URL, and `"strip"` leaves it off them. `"none"` leaves off only the scheme
#'   that rurl added to `example.com/a`. Other schemes, such as `ftp:`, stay.
#'   Under RFC 3986, `https:example.com/a` has no host, and `"strip"` leaves it
#'   as it is. With `"strip"`, a host with a port can look like a scheme: with
#'   `port_handling = "keep"`, `https://tel:123/a` and `tel:123/a` both give
#'   `tel:123/a`.
#' @param www_handling **Cleaning.** The `www.` of the clean URL, and numbered
#'   ones such as `www2.`. `"none"` (default) leaves it, `"strip"` removes it,
#'   `"add"` adds it, and `"if_no_subdomain"` adds it to a bare domain such as
#'   `example.com` only. `"add"` writes `www2.` as `www.`, and leaves an IP
#'   address alone. A `www.` that belongs to the registrable domain, as in
#'   `www.de`, always stays, and none is added where it would name another
#'   site, as in front of `co.uk`.
#' @param case_handling **Cleaning.** The letter case of the clean URL.
#'   `"lower_host"` (default) writes the scheme and host in lower case and
#'   leaves the path. `"lower"` and `"upper"` change the path too, but not the
#'   query. `"keep"` needs `profile = "rfc-syntax"`.
#' @param trailing_slash_handling **Cleaning.** The slash at the end of the
#'   path. `"none"` (default) leaves it, `"strip"` removes it, also from
#'   `https://example.com/`, and `"add"` adds a missing one, also after a file
#'   name: `/a/b.html/`, which many sites don't serve.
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
#'   Its clean URL starts with `http://` all the same.
#'   `"error"` refuses it under both standards.
#' @param subdomain_levels_to_keep **Cleaning.** How many subdomains the clean
#'   URL keeps, counted from the registrable domain. `NULL` (default) keeps all,
#'   `0` none, and `1` turns `a.b.example.com` into `b.example.com`. A `www.` in
#'   front is not counted; `www_handling` decides about it.
#' @param host_encoding **Display.** How to write an international host, in the
#'   clean URL and in the host, domain and suffix columns. `"keep"` (default) is
#'   the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @param path_encoding **Display.** How to write escapes in the path. `"keep"`
#'   (default) leaves them. `"decode"` makes the path readable, except where
#'   that would change its meaning: `%2F` stays. `"encode"` writes the path as
#'   the WHATWG standard does: accents, spaces and the characters `"`, `<`, `>`,
#'   `^`, `` ` ``, `{` and `}` become escapes, so `/über` and `/%C3%BCber` are
#'   one. Escapes that are there stay as written, letter case included, so
#'   `/%c3%bcber` stays apart. `"decode"` joins all three as `/über`.
#' @param query_handling **Cleaning.** The query of the clean URL, for http and
#'   https (see `scheme_acceptance` for others). `"drop"` (default) removes it.
#'   `"filter"` drops known trackers, such as `utm_source` and `gclid`, and
#'   keeps the rest. `"allow"` keeps only the parameters named in `params_keep`.
#'   `"keep"` keeps all, except a bare `?`.
#' @param params_keep **Cleaning.** Parameter names, where `*` stands for any
#'   text. With `"allow"`, the only ones to keep. With `"filter"`, trackers to
#'   keep after all.
#' @param params_drop **Cleaning.** More parameter names for `"filter"` to drop,
#'   such as `"ref*"`.
#' @param sort_params **Cleaning.** `TRUE` sorts the parameters by name. Those
#'   with the same name keep their order, so `?a=1&a=2` and `?a=2&a=1` stay
#'   apart. Default `FALSE`.
#' @param empty_param_handling **Cleaning.** `"drop"` removes parameters without
#'   a value, such as `?ref=`. `"keep"` is the default.
#' @param params_case_sensitive **Cleaning.** `TRUE` makes the case of parameter
#'   names count in `params_keep`, `params_drop` and the list of trackers.
#'   Default `FALSE`.
#' @param decode_plus **Cleaning.** `TRUE` reads a `+` in the value of a
#'   parameter as a space, as search pages write it, and the clean URL has `%20`
#'   there. `FALSE` (default) leaves the `+`.
#' @param port_handling **Cleaning.** The port of the clean URL. `"exclude"`
#'   (default) and `"strip_all"` remove every port, so that
#'   `https://example.com:8080/` and `https://example.com/` become one although
#'   they are two sites. `"strip_default"` removes only a port that the scheme
#'   implies, such as `:443` on https. `"keep"` keeps the port.
#'   With `profile = "seo"`, an http URL that shows a port stays http, unless
#'   you name `protocol_handling` too.
#' @param scheme_policy **What to let in.** What to do with `example.com/a`,
#'   which has no scheme. `"require"` (default) reads it as the standard does:
#'   WHATWG refuses it, and RFC 3986 finds a path and no host. `"infer"` reads
#'   it as `http://example.com/a`.
#' @param scheme_acceptance **What to let in.** `"general"` (default) reads
#'   every scheme, `mailto:` and `tel:` included. `"web"` reads only http,
#'   https, ftp, ftps and file, and refuses the rest. The cleaning options for
#'   `www.`, subdomains, the trailing slash, the index page and the query, which
#'   otherwise work on http and https only, then work on all five. WHATWG reads
#'   no domain in an ftps URL, so its `www.` and subdomains stay.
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
#' @param url_standard **Standard.** `"whatwg"` (default) reads a URL as
#'   browsers do. `"rfc3986"` follows the older general grammar. `NULL` means
#'   `"whatwg"`. See `vignette("url-standard")`.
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
  url <- .url_vector(url)
  given <- .named_args(setdiff(names(formals()), "url"), environment())
  opts <- do.call(.parse_options, .caller_args(given))
  .extract_from_urls(url, "clean_url", opts)
}

#' Get the registrable domain
#'
#' The part of the host that somebody registered: `example.co.uk` for
#' `https://www.blog.example.co.uk/`. The Public Suffix List says where it
#' starts.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Options you will rarely need, by their full name:
#'   `scheme_acceptance` and `engine`. [rurl_options] explains them.
#' @param host_encoding How to write an international host. `"keep"` (default)
#'   is the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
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
                       ...,
                       missing_scheme = NULL,
                       tld_source = c("all", "private", "icann"),
                       host_encoding = c("keep", "idna", "unicode"),
                       url_standard = "whatwg") {
  opts <- .call_options(
    "get_domain", list(...), missing_scheme = missing_scheme,
    tld_source = tld_source, host_encoding = host_encoding,
    url_standard = url_standard
  )
  .extract_from_urls(url, "domain", opts)
}

#' Get the scheme
#'
#' The part before the first colon, in lower case: `https`, `mailto` and so on.
#' It is always the scheme of the URL you gave.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return A character vector, without the colon. `NA` for a URL that can't be
#'   read or is not let in.
#' @seealso [check_schemes()] to test schemes against a list of allowed ones.
#' @export
#' @examples
#' get_scheme(c("HTTPS://example.com", "mailto:jane@example.com"))
#' get_scheme("mailto:jane@example.com", scheme_acceptance = "web")
get_scheme <- function(url, ..., missing_scheme = NULL,
                       url_standard = "whatwg") {
  opts <- .call_options(
    "get_scheme", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .extract_from_urls(url, "scheme", opts)
}

#' Get the host
#'
#' The full host name, such as `www.example.com`, read as a browser reads it.
#' For the registrable domain alone use [get_domain()].
#'
#' If you check the host before a download, pass on the string that
#' [serialize_url()] returns, not the original: another program can read another
#' host in the original. See "Check the URL you download" in
#' `vignette("url-standard")`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @param host_encoding How to write an international host. `"keep"` (default)
#'   is the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @inheritParams safe_parse_url
#' @return A character vector. `NA` for a URL without a host, such as
#'   `mailto:jane@example.com`, and for one that can't be read. An IPv6 address
#'   has its brackets, as in the URL: `[::1]`. The examples show how to take
#'   them off for a function that reads bare addresses.
#' @seealso [get_domain()], [get_subdomain()], [get_host_type()],
#'   [check_hosts()]. [url_readings()] shows where RFC 3986 finds another host.
#' @export
#' @examples
#' get_host("https://user:pw@Sub.Example.com:8080/path")
#'
#' # A misleading user name, and an IP address in disguise.
#' get_host(c("https://example.com@evil.example/", "http://0x7f.1/"))
#'
#' # An IPv6 address without its brackets.
#' url <- c("http://[::1]/", "https://example.com/")
#' sub("^\\[(.*)\\]$", "\\1", get_host(url))
#'
#' # A cleaned host is a matter for get_clean_url().
#' get_clean_url("http://www.two.one.example.com/", www_handling = "strip",
#'   subdomain_levels_to_keep = 1)
get_host <- function(url,
                     ...,
                     missing_scheme = NULL,
                     host_encoding = c("keep", "idna", "unicode"),
                     url_standard = "whatwg") {
  opts <- .call_options(
    "get_host", list(...), missing_scheme = missing_scheme,
    host_encoding = host_encoding, url_standard = url_standard
  )
  .extract_from_urls(url, "host", opts)
}

#' Get the path
#'
#' The part between the host and the `?`, such as `/shop/shoes`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @param path_encoding How to write escapes in the path. `"keep"` (default)
#'   leaves them. `"decode"` makes the path readable, except where that would
#'   change its meaning: `%2F` stays. `"encode"` escapes accents and spaces,
#'   which `"keep"` does too under WHATWG.
#' @inheritParams safe_parse_url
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
get_path <- function(url,
                     ...,
                     missing_scheme = NULL,
                     path_encoding = c("keep", "encode", "decode"),
                     url_standard = "whatwg") {
  opts <- .call_options(
    "get_path", list(...), missing_scheme = missing_scheme,
    path_encoding = path_encoding, url_standard = url_standard
  )
  .extract_from_urls(url, "path", opts)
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
#' The options for the query are those of [tidy_url()], but here nothing is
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
#' @param ... Options you will rarely need, by their full name:
#'   * `query`, `params_keep` and `params_drop` choose the parameters, as in
#'     [tidy_url()]: `params_keep = "id"` gives `id` alone, and
#'     `query = "drop_trackers"` all but known trackers. By default all stay;
#'   * `sort_params`, `empty_param_handling`, `params_case_sensitive` and
#'     `decode_plus`, explained in [rurl_options]. In the string form
#'     `decode_plus = TRUE` writes a space for `+`, but `%20` stays `%20`, so
#'     compare values in the list form;
#'   * `scheme_acceptance`, to read web, ftp and file addresses only.
#' @inheritParams safe_parse_url
#' @param format `"string"` (default) for one string per URL, or `"list"` for a
#'   list per URL with one element per parameter name.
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
#' get_query(u, query = "drop_trackers")
#' get_query(u, params_keep = "id")
#'
#' # As it stands in the URL.
#' get_query("https://example.com/?q=caf%C3%A9")
#' get_query("https://example.com/?q=caf%C3%A9", decode = FALSE)
get_query <- function(url,
                      ...,
                      format = c("string", "list"),
                      decode = TRUE,
                      missing_scheme = NULL,
                      url_standard = "whatwg") {
  format <- match.arg(format)
  decode <- .validate_flag(decode, "decode")
  opts <- .query_options(.call_args(
    "get_query", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard, beside = list(format = format, decode = decode)
  ))
  url <- .url_vector(url)
  render <- if (.query_engine_active(opts$query_handling, opts$sort_params,
                                     opts$empty_param_handling,
                                     opts$decode_plus)) {
    .render_filtered_query
  } else {
    .render_whole_query
  }
  if (format == "list") {
    raw <- .extract_from_urls(url, "query", opts)
  } else {
    # A bare `?` reads as "" in the string form, as any present query does
    # under "drop". The list form gives list() either way.
    raw <- .component_with_empty_presence(url, "query", opts)
  }
  render(raw, format, decode, opts)
}

# The finished options of a call of get_query(). Beside the old name
# `query_handling` its lists keep their old meaning, in which `params_keep`
# spares a tracker from "filter" (#106).
.query_options <- function(args) {
  if (is.null(args[["query_handling"]])) {
    rule <- .query_rule(
      args[["query"]], args$params_keep, args$params_drop, names(args),
      default = "keep"
    )
    args[names(rule$options)] <- rule$options
    args["denylist_source"] <- list(rule$denylist_source)
  }
  do.call(.parse_options, args[setdiff(names(args), "query")])
}

.query_engine_active <- function(query_handling, sort_params,
                                 empty_param_handling, decode_plus) {
  !(identical(query_handling, "keep") &&
    !sort_params &&
    identical(empty_param_handling, "keep") &&
    !decode_plus)
}

# The queries in `raw` as the URLs have them.
.render_whole_query <- function(raw, format, decode, opts) {
  if (format == "list") {
    return(.map_distinct_queries(raw, function(distinct) {
      lapply(
        distinct, ._parse_query_string, decode = decode,
        url_standard = opts$url_standard
      )
    }))
  }
  if (decode) .decode_raw_query_strings(raw) else raw
}

# Stage A maps absent and empty queries and fragments to NA (ADR 0012 D2).
# The string accessors tell the two apart by the kind the parser recorded.
.component_with_empty_presence <- function(url, field, opts) {
  .extract_from_urls(url, NULL, opts, transform = function(cols) {
    value <- cols[[field]]
    null_row <- attr(cols, "null_row")
    value[null_row] <- NA_character_
    value[.is(
      .recorded_presence(attr(cols, "parse_state"), field), "empty"
    )] <- ""
    value
  })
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

# The queries in `raw` with the parameters that the options leave.
.render_filtered_query <- function(raw, format, decode, opts) {
  one <- if (format == "list") .filtered_query_list else .filtered_query_string
  matchers <- .option_matchers(opts)
  .map_distinct_queries(raw, function(distinct) {
    rendered <- lapply(
      distinct, one, decode = decode, opts = opts, matchers = matchers
    )
    if (format == "list") rendered else unlist(rendered)
  })
}

.surviving_pairs <- function(query, opts, matchers) {
  ._query_surviving_pairs(
    query, opts$query_handling, matchers, opts$sort_params,
    opts$empty_param_handling, opts$decode_plus, opts$url_standard
  )
}

.filtered_query_string <- function(query, decode, opts, matchers) {
  if (is.na(query)) {
    return(NA_character_)
  }
  if (!decode) {
    return(._filter_query_params(
      query,
      query_handling = opts$query_handling,
      matchers = matchers,
      sort_params = opts$sort_params,
      empty_param_handling = opts$empty_param_handling,
      decode_plus = opts$decode_plus,
      url_standard = opts$url_standard
    ))
  }
  if (identical(opts$query_handling, "drop")) {
    return("")
  }
  sp <- .surviving_pairs(query, opts, matchers)
  if (is.null(sp)) {
    return("")
  }
  key <- .query_readable_tokens(sp$raw_key, FALSE, opts$decode_plus)
  val <- .query_readable_tokens(sp$raw_value, TRUE, opts$decode_plus)
  .join_query_pairs(key, val, sp$has_eq)
}

.filtered_query_list <- function(query, decode, opts, matchers) {
  if (is.na(query) || identical(opts$query_handling, "drop")) {
    return(list())
  }
  sp <- .surviving_pairs(query, opts, matchers)
  if (is.null(sp)) {
    return(list())
  }
  if (decode) {
    .group_query_pairs(sp$dec_key, sp$dec_value)
  } else {
    .group_query_pairs(sp$raw_key, sp$raw_value)
  }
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

#' Get the fragment
#'
#' The part after the `#`. A browser uses it on the page and doesn't send it to
#' the server.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return A character vector, never decoded: under WHATWG, characters that
#'   don't belong in a fragment are escaped. `""` for a URL that ends in a bare
#'   `#`. `NA` for a URL without a fragment or one that can't be read.
#' @export
#' @examples
#' get_fragment("https://example.com/path#section")
#' get_fragment(c("https://example.com/#", "https://example.com/"))
get_fragment <- function(url, ..., missing_scheme = NULL,
                         url_standard = "whatwg") {
  opts <- .call_options(
    "get_fragment", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .component_with_empty_presence(url, "fragment", opts)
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
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return An integer vector. `NA` for a URL without a port or one that can't be
#'   read. Under RFC 3986 a port above 2147483647, R's largest integer, makes
#'   the whole URL unreadable.
#' @export
#' @examples
#' get_port(c("https://example.com:8080/", "https://example.com:443/"))
#' get_port("https://example.com:443/", url_standard = "rfc3986")
get_port <- function(url, ..., missing_scheme = NULL,
                     url_standard = "whatwg") {
  opts <- .call_options(
    "get_port", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .extract_from_urls(
    url, "port", opts, null_value = NA_integer_, transform = as.integer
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
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return A character vector, never decoded: under WHATWG, characters that
#'   don't belong in a user name are escaped. `NA` for a URL without a user name
#'   or one that can't be read. For `file:` under RFC 3986 the password comes
#'   with it, as `user:password`, because RFC 8089 has no password there.
#' @seealso [get_password()], [get_userinfo()]
#' @export
#' @examples
#' get_user("ftp://user:password@ftp.example.com/file.txt")
#' get_user("mailto:jane@example.com")
get_user <- function(url, ..., missing_scheme = NULL,
                     url_standard = "whatwg") {
  opts <- .call_options(
    "get_user", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .extract_from_urls(url, "user", opts)
}

#' Get the password
#'
#' The password in a URL such as `ftp://user:password@example.com/`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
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
get_password <- function(url, ..., missing_scheme = NULL,
                         url_standard = "whatwg") {
  opts <- .call_options(
    "get_password", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .extract_from_urls(url, "password", opts)
}

#' Get the user name and password together
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return A character vector: `user`, `user:password`, or `:password` for a URL
#'   with a password and no user name. `NA` for a URL with neither, or one that
#'   can't be read.
#' @seealso [get_user()], [get_password()]
#' @export
#' @examples
#' get_userinfo("ftp://user:password@ftp.example.com/file.txt")
#' get_userinfo("ftp://user@ftp.example.com/file.txt")
get_userinfo <- function(url, ..., missing_scheme = NULL,
                         url_standard = "whatwg") {
  opts <- .call_options(
    "get_userinfo", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .extract_from_urls(url, NULL, opts, transform = function(cols) {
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
  })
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
  # triplet hides the registrable domain.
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
#' The part of the host before the registrable domain: `blog` for
#' `https://blog.example.co.uk/`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Options you will rarely need, by their full name:
#'   `scheme_acceptance` and `engine`. [rurl_options] explains them.
#' @param host_encoding How to write an international host. `"keep"` (default)
#'   is the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @inheritParams safe_parse_url
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @param include_www `FALSE` (default) ignores a `www.`, or a numbered one such
#'   as `www2.`, that is the only subdomain. One before another subdomain is
#'   always kept. `TRUE` keeps both.
#' @param format `"string"` (default) for one string per URL, or `"labels"` for
#'   a list that holds the parts between the dots.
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
                          ...,
                          include_www = FALSE,
                          format = c("string", "labels"),
                          missing_scheme = NULL,
                          tld_source = c("all", "private", "icann"),
                          host_encoding = c("keep", "idna", "unicode"),
                          url_standard = "whatwg") {
  format <- match.arg(format)
  include_www <- .validate_flag(include_www, "include_www")
  opts <- .call_options(
    "get_subdomain", list(...), missing_scheme = missing_scheme,
    tld_source = tld_source, host_encoding = host_encoding,
    url_standard = url_standard,
    beside = list(include_www = include_www, format = format)
  )

  # One engine pass, then vectorized label derivation. field = NULL hands the
  # column list to the transform, which returns the per-row label list.
  results <- .extract_from_urls(url, NULL, opts, transform = function(cols) {
    .subdomain_labels_vec(cols$host, cols$domain, cols$is_ip_host, include_www)
  })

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
#' @param ... Options you will rarely need, by their full name:
#'   `scheme_acceptance` and `engine`. [rurl_options] explains them.
#' @param host_encoding How to write an international host. `"keep"` (default)
#'   is the standard's own form: `xn--mnchen-3ya.de` under WHATWG. `"unicode"`
#'   gives `münchen.de`, and `"idna"` the `xn--` form. A host with no valid
#'   Unicode form stays as it is: `xn--evil-.test` never becomes `evil.test`.
#' @param tld_source **Domain list.** Which suffixes of the Public Suffix List
#'   count: `"all"` (default), `"icann"` (public ones such as `co.uk`) or
#'   `"private"` (those of companies, such as `github.io`).
#' @inheritParams safe_parse_url
#' @return A character vector. `NA` where [get_domain()] gives it, except for a
#'   host that is itself a suffix, such as `co.uk`.
#' @seealso [get_domain()]
#' @export
#' @examples
#' get_tld(c("https://example.com/", "https://www.example.co.uk/"))
#'
#' get_tld("https://user.github.io/")
#' get_tld("https://user.github.io/", tld_source = "icann")
get_tld <- function(url,
                    ...,
                    missing_scheme = NULL,
                    tld_source = c("all", "private", "icann"),
                    host_encoding = c("keep", "idna", "unicode"),
                    url_standard = "whatwg") {
  opts <- .call_options(
    "get_tld", list(...), missing_scheme = missing_scheme,
    tld_source = tld_source, host_encoding = host_encoding,
    url_standard = url_standard
  )
  .extract_from_urls(url, "tld", opts)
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
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
#' @inheritParams safe_parse_url
#' @return A character vector:
#'   * `"domain"`: a name with a registrable domain, such as `www.example.com`.
#'   * `"reg-name"`: any other name, such as `localhost`, and every name under
#'     a scheme that the standard has no host rules for, as in
#'     `ssh://example.com/`.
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
get_host_type <- function(url, ..., missing_scheme = NULL,
                          url_standard = "whatwg") {
  opts <- .call_options(
    "get_host_type", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  ._url_metadata_vec(.url_vector(url), opts)$host_type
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
#' A URL that can't be read has no codes, with two exceptions that say why.
#' Both exist under RFC 3986 only, and always come alone:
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
#'     \item \code{ipv4-non-dotted} --- the whole host is one decimal number,
#'       such as \code{2130706433}.
#'     \item \code{ipv4-short-form} --- fewer than four dotted parts.
#'     \item \code{ipv4-non-decimal} --- hex or octal notation participated in
#'       IPv4 parsing.
#'     \item \code{ipv4-octal} --- a part with a leading zero, which many
#'       programs read as octal: \code{010.0.0.1} is then \code{8.0.0.1}.
#'       WHATWG reads it so. RFC 3986 reads no number, and has the code too.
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
#'       as one, and you asked for one with \code{missing_scheme}. In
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
#'     \item \code{invalid-credentials} --- WHATWG validation error: a user
#'       name or password that isn't empty. \code{"whatwg"} only. The bare
#'       \code{@} of \code{http://@example.com/} has no code.
#'     \item \code{unicode-outside-rfc3986-uri} --- \code{"rfc3986"} only:
#'       the URL could not be read because it holds non-ASCII characters. See
#'       above.
#'     \item \code{transform-skipped-ineligible-scheme} --- \emph{general};
#'       the scheme is not http or https, so the options for \code{www.},
#'       the trailing slash, the index page and the query don't work on it.
#'     \item \code{ws-fragment-forbidden} --- \emph{general}; a fragment on a
#'       \code{ws:}/\code{wss:} URL (RFC 6455). \code{"whatwg"} only.
#'     \item \code{ws-userinfo-forbidden} --- \emph{general}; userinfo on a
#'       \code{ws:}/\code{wss:} URL (RFC 6455). \code{"whatwg"} only.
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
#'       extended grammar. \code{"rfc3986"} only.
#'     \item \code{file-component-outside-rfc8089} --- \emph{general}; a port,
#'       query or fragment on a \code{file:} URL, inherited from generic
#'       RFC 3986. \code{"rfc3986"} only.
#'   }
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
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
get_url_diagnostics <- function(url, ..., missing_scheme = NULL,
                                url_standard = "whatwg") {
  opts <- .call_options(
    "get_url_diagnostics", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  url <- .url_vector(url)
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
#' @param ... Rarely needed: `scheme_acceptance`, by its full name. `"web"`
#'   reads only http, https, ftp, ftps and file. See [rurl_options].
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
get_scheme_class <- function(url, ..., missing_scheme = NULL,
                             url_standard = "whatwg") {
  opts <- .call_options(
    "get_scheme_class", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  .scheme_class_vec(.extract_from_urls(url, "scheme", opts))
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
#' says whether [tidy_url()] would remove the parameter if you gave it the same
#' options.
#'
#' Letter case counts in a name, so `utm_source` and `UTM_SOURCE` get two rows.
#' `would_drop` ignores letter case unless `params_case_sensitive = TRUE`. It is
#' worked out for the first URL that has the parameter, and is `FALSE` for
#' schemes other than http and https, whose query is not filtered by default.
#'
#' URLs without a scheme, such as `example.com/?id=1`, are not counted unless
#' you name a `missing_scheme`.
#'
#' @param urls A character vector of URLs, or a factor.
#' @param level `"param"` (default) for one row per parameter name, or `"value"`
#'   for one row per name and value.
#' @param decode_plus `TRUE` reads a `+` in the value of a parameter as a space,
#'   as search pages write it. Default `FALSE`.
#' @param params_keep,params_drop,query What you plan to do with the query in
#'   [tidy_url()], with the same meaning: `would_drop` shows the effect. Without
#'   them, or with `query = "drop_trackers"`, it marks the known trackers.
#' @param params_case_sensitive `TRUE` makes the case of names count in
#'   `params_keep`, `params_drop` and the list of trackers. Default `FALSE`.
#' @param empty_param_handling `"drop"` also marks parameters without a value,
#'   such as `?ref=`. `"keep"` is the default.
#' @param missing_scheme How to read `example.com/a` and `//example.com/a`,
#'   which lack the `https://`. `"https"` or `"http"` reads them as if that
#'   stood in front of them. `NULL` (default) leaves them out of the count.
#' @return A data frame.
#'   * `level = "param"`: `param`, `n` (how often it occurs), `n_urls` (how many
#'     elements of `urls` have it), `example_value`, `example_url`,
#'     `would_drop`. The examples come from the first URL that has the
#'     parameter.
#'   * `level = "value"`: `param`, `value`, `n`, `n_urls`, `example_url`,
#'     `would_drop`.
#'
#'   It has no rows if no URL has a query.
#' @seealso [tidy_url()], [get_query()]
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
#' query_param_summary(urls, query = "drop_trackers", params_drop = "id")
query_param_summary <- function(urls,
                                level = c("param", "value"),
                                params_keep = NULL,
                                params_drop = NULL,
                                params_case_sensitive = FALSE,
                                empty_param_handling = c("keep", "drop"),
                                decode_plus = FALSE,
                                query = c("drop_trackers", "drop", "keep"),
                                missing_scheme = NULL) {
  level <- match.arg(level)
  if (missing(query)) {
    query <- NULL
  }
  # The rules of tidy_url(), so that a list means the same in both (#106).
  rule <- .query_rule(
    query, params_keep, params_drop, character(), default = "drop_trackers"
  )
  opts <- do.call(.parse_options, c(rule$options, list(
    params_case_sensitive = params_case_sensitive,
    empty_param_handling = empty_param_handling, decode_plus = decode_plus,
    denylist_source = rule$denylist_source, missing_scheme = missing_scheme
  )))
  urls <- .url_vector(urls, "urls")

  # Read the faithful raw query for every URL in one engine pass, then decompose
  # each into its ordered occurrences. would_drop reads the decision the cleaner
  # makes on each one, and the row fact that says which URLs the cleaner filters
  # at all.
  cols <- ._parse_urls_cached(urls, opts, with_clean_url = FALSE)
  raw <- cols$query
  eligible <- attr(cols, "semantic_transform_eligible")

  matchers <- .param_matchers(
    params_keep, params_drop, params_case_sensitive, opts$denylist_source
  )
  per_url <- lapply(seq_along(raw), function(i) {
    found <- ._query_occurrences(
      raw[i], opts$query_handling, matchers, opts$empty_param_handling,
      decode_plus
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
