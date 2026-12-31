#' @keywords internal
#'
#' @details
#' Start with the function for your task:
#'
#' * One tidy address per page: [tidy_url()].
#' * One part of a URL: [get_host()], [get_domain()], [get_path()],
#'   [get_query()] and others. All parts as a data frame: [safe_parse_urls()].
#' * The whole URL as the standard writes it, also to compare rurl with another
#'   parser: [serialize_url()].
#' * The same URL in two spellings: [get_url_key()]. Join tables on it:
#'   [url_left_join()] and its family.
#' * A relative link to a full URL: [resolve_url()].
#' * Which URLs can't be read: [get_parse_status()].
#' * A URL to show to a person: [format_url()].
#' * Where the two URL standards disagree: [url_readings()].
#' * Which query parameters a set of URLs has: [query_param_summary()].
#'
#' [rurl_options] explains the options. `vignette("getting-started")` goes
#' through the tasks with examples.
#'
#' The \pkg{pslr} package reads the Public Suffix List for rurl,
#' \pkg{punycoder} converts international names, and \pkg{raddr} reads IP
#' addresses.
#'
#' @examples
#' urls <- c(
#'   "https://www.Example.co.uk/Blog/index.html?utm_source=nl&id=7#top",
#'   "http://sub.example.com:8080/a/./b/../c"
#' )
#' tidy_url(urls)
#' tidy_url(urls, query = "drop_trackers")
#'
#' get_domain(urls)
#' safe_parse_urls(urls)[c("scheme", "host", "port", "path")]
#' serialize_url(urls)
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

#' The options of rurl, by group
#'
#' [get_clean_url()], [safe_parse_urls()] and [safe_parse_url()] take the same
#' options. The other functions show those that matter for their question and
#' take the rare ones by name. Most tasks need none.
#'
#' rurl works in three steps: it decides what to let in, reads the URL by one
#' standard, and builds each result from that reading. The groups follow those
#' steps.
#'
#' * Profile: `profile` sets several options at once.
#' * What to let in: `missing_scheme` and `scheme_acceptance` decide which
#'   strings are read at all, and so do the older `scheme_policy` and
#'   `scheme_relative_handling`.
#' * Standard: `url_standard` decides how a URL is read.
#' * Cleaning: three groups, for the scheme and host, the path and the query.
#'   They change only the clean URL.
#' * Display: `host_encoding` and `path_encoding` decide how names and paths are
#'   spelled.
#' * Domain list: `tld_source` and `engine` decide the domain, the suffix and
#'   the status.
#'
#' @section Profile:
#' A profile is a named set of options. An option you name yourself wins over
#' it, also if you set it to `NULL`: that means the option's own default, not
#' the profile's. [url_profile()] lists what each one sets.
#'
#' * `"seo"`, or `"canonical"`: one tidy URL per page.
#' * `"browser"`: also reads `example.com/a`, `//example.com/a` and
#'   `/etc/hosts`, about as an address bar does.
#' * `"whatwg"`: the default reading, by name.
#' * `"rfc-syntax"`: reads by RFC 3986 and leaves letter case and `.` and `..`
#'   steps as written, in the parts too.
#'
#' A profile for [get_clean_url()] says how the URL is read and cleaned. The
#' result is still a clean URL. For the whole URL use [serialize_url()].
#'
#' @section What to let in:
#' \describe{
#'   \item{`missing_scheme`}{What to do with `example.com/a` and
#'     `//example.com/a`. `"https"` and `"http"` read both as if that scheme
#'     stood in front of them. `NULL` (default) leaves the two to the next two
#'     options. It reads every string that looks like a host, `localhost`,
#'     `example.com:8080` and also `tel:123`, so use it only for a list of web
#'     addresses. RFC 3986 still reads the last two as a scheme and a path.
#'     [get_clean_url()] doesn't take it, and naming one of the next two options
#'     too is an error.}
#'   \item{`scheme_policy`}{For [get_clean_url()], [safe_parse_url()] and
#'     [safe_parse_urls()]. What to do with `example.com/a`. `"require"`
#'     (default) leaves it as it is: WHATWG refuses it, and RFC 3986 reads a
#'     path without a host. `"infer"` puts `http://` in front of a string that
#'     looks like a host, as `missing_scheme` does. With `profile = "seo"` the
#'     clean URL then has `https`, unless it shows a port.}
#'   \item{`scheme_relative_handling`}{For the same three functions. What to do
#'     with `//example.com/a`.
#'     `"keep"` (default) supplies no scheme, so WHATWG refuses the string and
#'     RFC 3986 reads the host. `"http"` and `"https"` supply that scheme, and
#'     `"error"` refuses the string. To read a link from a page, use
#'     [resolve_url()] instead.}
#'   \item{`scheme_acceptance`}{`"general"` (default) reads every scheme.
#'     `"web"` reads only http, https, ftp, ftps and file. Note that both let in
#'     `file:`, which names a file on your computer or on a server. rurl never
#'     opens a URL. Before another program does, check [get_scheme()].}
#' }
#'
#' @section Standard:
#' `url_standard = "whatwg"` (default) reads a URL as browsers do, and
#' `"rfc3986"` by the older general grammar. `vignette("url-standard")` shows
#' where they differ and helps you choose.
#'
#' Text in the encoding `"latin1"` is converted. Text without a mark is read as
#' UTF-8 in every session. So if you read a Latin-1 file, name its encoding, as
#' in `read.csv(file, fileEncoding = "latin1")`.
#'
#' The standard also settles the letter case of the host and the `.` and `..`
#' steps of the path. `case_handling` and `path_normalization` can therefore
#' change only the clean URL, and a value that would need more is an error.
#' Under `"rfc3986"` every value but the standard's own is an error.
#' `profile = "rfc-syntax"` takes all values and applies them to the parts too.
#'
#' @section Cleaning, scheme and host:
#' These change the clean URL and nothing else, so the functions for one part,
#' such as [get_host()], don't take them. For the host of the clean URL, write
#' `get_host(get_clean_url(x, www_handling = "strip"))`.
#'
#' The options for `www.`, subdomains, the trailing slash, the index page and
#' the query work on http and https URLs. With `scheme_acceptance = "web"`,
#' which `profile = "seo"` sets, they also work on ftp, ftps and file.
#' \describe{
#'   \item{`protocol_handling`}{`"keep"` (default), `"https"`, `"http"`,
#'     `"strip"` (no scheme in front of a host) or `"none"` (no scheme where
#'     `scheme_policy = "infer"` added it). Only http and https URLs change.}
#'   \item{`www_handling`}{`"none"` (default) leaves `www.` alone. `"strip"`
#'     removes it, `"add"` adds it, and `"if_no_subdomain"` adds it to a bare
#'     domain only. Numbered ones such as `www2.` count as `www.`.
#'     `"if_no_subdomain"` also writes `www2.example.com` as `www.example.com`.
#'     With `"strip"`, a host without a known suffix, such as `www.intranet`,
#'     loses its `www.` too. IP addresses stay as they are. So do hosts such as
#'     `www.de`, where `www.` belongs to the registrable domain, and `kobe.jp`
#'     and `www.kobe.jp`, which are two sites, since the second is a public
#'     suffix.}
#'   \item{`subdomain_levels_to_keep`}{`NULL` (default) keeps all subdomains,
#'     `0` none, `1` the one next to the registrable domain. A `www.` or `www2.`
#'     in front is no level: it stays, for `www_handling` to decide, which works
#'     on the host that is left. Where a level goes, `www2.` becomes `www.`.
#'     A host in which rurl finds no registrable domain, such as
#'     `a_b.example.com`, keeps its subdomains, and `"if_no_subdomain"` adds no
#'     `www.` to it.}
#'   \item{`port_handling`}{`"exclude"` (default) and `"strip_all"` remove every
#'     port. `"strip_default"` removes only the one that the scheme you gave
#'     implies, so `:8080` stays, and so does `:443` on an http URL. `"keep"`
#'     keeps the port. `example.com:8080` can be another site than
#'     `example.com`. With `profile = "seo"`, an http URL that shows a port
#'     stays http, unless you name `protocol_handling`.}
#'   \item{`credential_handling`}{`"strip"` (default) removes a user name and
#'     password. `"reject"` gives `NA` for a URL that has them, because
#'     `https://bank.example@evil.example/` is sometimes a trick.}
#'   \item{`case_handling`}{`"lower_host"` (default), `"lower"`, `"upper"` or
#'     `"keep"`. The case of a path can matter to the server, and the query
#'     never changes. `"lower"` and `"upper"` also change letters that are
#'     written as escapes: `/%41`, an escaped `A`, becomes `/%61`. They write
#'     all accented letters of the path that way: `/ÉTÉ` and `/%C3%89T%C3%89`
#'     both become `/%C3%A9t%C3%A9`, or `/été` with `path_encoding = "decode"`.
#'     The path changes on http, https and ftp URLs with a host. On an ftps,
#'     file, ws or wss URL that depends on the other options, and on all others
#'     it stays. Where it changes, every escape in it gets capital hex digits,
#'     also with `path_encoding = "encode"`: `/a%2fb` becomes `/a%2Fb`.}
#' }
#'
#' WHATWG doesn't read the host of an ftps URL as a domain name, so its `www.`
#' and subdomains stay.
#'
#' @section Cleaning, path:
#' \describe{
#'   \item{`trailing_slash_handling`}{`"none"` (default), `"strip"` or `"add"`,
#'     which adds a missing slash, also after a file name: `/a/b.html/` is
#'     often an address that doesn't open. `"strip"` removes every slash at the
#'     end, and turns `https://example.com/` into `https://example.com`.}
#'   \item{`index_page_handling`}{`"strip"` removes an index page at the end of
#'     the path, and leaves the slash in front of it to
#'     `trailing_slash_handling`. An index page before a last slash, as in
#'     `/a/index.html/`, goes too. An index page is `index` or `default` with
#'     one of these endings, in any letter case: `html`, `htm`, `xhtml`,
#'     `shtml`, `php`, `php3` to `php8`, `phtml`, `asp`, `aspx`, `jsp`, `jsf`,
#'     `do`, `cfm`, `cgi`, `pl` or `py`. Files such as `index.xml` and
#'     `index.js` stay.}
#'   \item{`path_normalization`, `path_normalisation`}{`"both"` writes `//` in
#'     the path as `/`. The other values are for `profile = "rfc-syntax"`:
#'     `"dot_segments"` resolves `.` and `..`, `"collapse_slashes"` treats
#'     repeated slashes, and `"none"` does neither.}
#' }
#'
#' @section Cleaning, query:
#' [tidy_url()], [get_query()] and [query_param_summary()] choose the parameters
#' with `query`, and there `params_keep` and `params_drop` mean exactly what
#' they list: see "The query" in [tidy_url()]. In the three functions with the
#' older options:
#' \describe{
#'   \item{`query_handling`}{`"drop"` (default) removes the query, `"filter"`
#'     the known trackers ([list](
#'     https://gitlab.com/bart-turczynski/rurl/-/blob/main/R/query-denylist.R
#'     )), `"allow"` all but the names in `params_keep`, and `"keep"` nothing
#'     but a bare `?`.}
#'   \item{`params_keep`, `params_drop`}{Parameter names, where `*` stands for
#'     any text. `params_drop` adds to the trackers that `"filter"` drops.
#'     `params_keep` saves a name from `"filter"`, and is the whole list for
#'     `"allow"`.}
#' }
#'
#' These work the same in all of them:
#' \describe{
#'   \item{`params_case_sensitive`}{Whether the case of names counts in these
#'     lists. Default `FALSE`.}
#'   \item{`empty_param_handling`}{`"drop"` removes `?ref=`, but not a name that
#'     `params_keep` saves under `"filter"`.}
#'   \item{`sort_params`}{`TRUE` sorts by name. Parameters with the same name
#'     keep their order.}
#'   \item{`decode_plus`}{`TRUE` reads `+` as a space, as search pages write it:
#'     `?q=red+shoes` becomes `?q=red%20shoes`. Default `FALSE`: the `+` stays.}
#' }
#'
#' A parameter that isn't dropped is written as the standard writes it: `?a=1,2`
#' and `?a=1%2C2` stay apart, and so do `?flag` and `?flag=`. If you filter or
#' sort, empty parts such as the one in `?a=1&&b=2` go. Schemes that these
#' options don't cover, such as `mailto:` and `ftp:`, keep their whole query.
#'
#' @section Display:
#' \describe{
#'   \item{`host_encoding`}{An international host has two spellings:
#'     `münchen.de` and `xn--mnchen-3ya.de`. `"unicode"` gives the first and
#'     `"idna"` the second. `"keep"` (default) gives the second under WHATWG,
#'     and leaves the host as it is under RFC 3986. The clean URL, host, domain
#'     and suffix follow it.}
#'   \item{`path_encoding`}{`"keep"` (default) leaves escapes as the standard
#'     writes them. The `path` part is then always escaped, while the clean URL
#'     shows readable letters if you gave readable letters. `"decode"` shows
#'     letters, digits, `-`, `.`, `_`, `~` and non-English text without escapes.
#'     An escape that has a meaning, such as `%2F`, stays. The text can then
#'     hold invisible characters, so escape it before you put it in a page or a
#'     log. `"encode"` writes the path of the clean URL as the WHATWG
#'     standard does: accents, spaces and the characters `"`, `<`, `>`, `^`,
#'     `` ` ``, `{` and `}` become escapes, so `/über` and `/%C3%BCber` are one.
#'     Escapes that are there stay as written, letter case included, so
#'     `/%c3%bcber` stays apart. `"decode"` joins all three as `/über`. None of
#'     the values changes the query.}
#' }
#'
#' RFC 3986 allows only ASCII, so under it `"unicode"` and `"decode"` give text
#' to show, not a URL to read again.
#'
#' @section Domain list:
#' \describe{
#'   \item{`tld_source`}{Which suffixes count: `"all"` (default),
#'     `"icann"` or `"private"`. For `user.github.io` the domain is
#'     `user.github.io` with `"all"` and `github.io` with `"icann"`. It also
#'     decides whether the status is a warning. In [get_clean_url()]
#'     the argument is `source`.}
#'   \item{`engine`}{Another Public Suffix List, from `pslr::psl_engine()`.
#'     Create it in the R process that uses it: it can't be saved or sent to a
#'     parallel worker.}
#' }
#'
#' @section Old names:
#' Before rurl 4.0.0 most functions had more arguments, and some had other
#' names. [get_clean_url()], [safe_parse_url()] and [safe_parse_urls()] still
#' take all of them. In the other functions:
#'
#' \describe{
#'   \item{`scheme_policy = "infer"`}{Write `missing_scheme = "http"`, which
#'     also reads `//example.com/a`. The old name works until rurl 5.0.0.}
#'   \item{`scheme_relative_handling = "https"`}{Write
#'     `missing_scheme = "https"`, which also reads `example.com/a`. The old
#'     name works until rurl 5.0.0 in [get_scheme()], [get_url_diagnostics()]
#'     and [get_parse_verdicts()].}
#'   \item{`source`}{Write `tld_source`. The old name works until rurl 5.0.0,
#'     but not in [get_host()], where it changed nothing.}
#'   \item{`standard`}{Write `url_standard`. The old name works until rurl
#'     5.0.0 in [serialize_url()] and [url_key_policy()].}
#'   \item{`query_handling` in [get_query()]}{Write `query = "drop_trackers"`
#'     for `"filter"`, and `params_keep = "id"` alone for `"allow"` with that
#'     list. The old name works until rurl 5.0.0.}
#'   \item{`form = "normalized"` in [resolve_url()]}{Use it in
#'     [serialize_url()], on the result. It works until rurl 5.0.0.}
#'   \item{`output` in [resolve_url()]}{Leave `"serialized"` out: it works until
#'     rurl 5.0.0 and changes nothing. For `"clean"` and the cleaning options,
#'     which are an error now, write `get_clean_url(resolve_url(link, page))`.}
#'   \item{`protocol_handling`, `www_handling`, `case_handling` and the other
#'     cleaning options in a function for one part}{Leave them out, or ask for
#'     the part of the clean URL:
#'     `get_path(get_clean_url(x, trailing_slash_handling = "strip"))`. They are
#'     an error now.}
#' }
#'
#' The warnings and errors name the call to write.
#'
#' @seealso [tidy_url()], [get_clean_url()], [safe_parse_urls()],
#'   [url_profile()], `vignette("getting-started")`.
#' @name rurl_options
#' @examples
#' u <- "http://www.blog.Example.com:8080/a//index.html?utm_source=x&id=7"
#'
#' get_clean_url(u)
#' get_clean_url(u, profile = "seo")
#'
#' # One option on top of the profile.
#' get_clean_url(u, profile = "seo", query_handling = "filter")
#' get_clean_url(u, profile = "seo", subdomain_levels_to_keep = 0)
#' get_clean_url(u, profile = "seo", path_normalization = "both")
#'
#' # What to let in.
#' get_clean_url("example.com/a", profile = "seo")
#' get_clean_url("example.com/a", profile = "seo", scheme_policy = "infer")
#'
#' # Display.
#' get_host("https://xn--mnchen-3ya.de/")
#' get_host("https://xn--mnchen-3ya.de/", host_encoding = "unicode")
NULL
