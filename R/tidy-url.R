# tidy_url(): one tidy address per page (#105, design/prd/simpler-options.md).
#
# It writes the clean URL of `profile = "seo"`, through the same options and the
# same code as get_clean_url(). What is its own: a short list of options that
# say what to keep, the rare ones behind `...`, and two messages about what the
# defaults threw away.

#' Get one tidy address per page
#'
#' Gives each URL one short form, for a report, for grouping or for a list of
#' pages: `https://`, no `www.` or `www2.`, no slash at the end, no index page
#' such as `index.html`, no query, no port and no `#` part. Two pages can get
#' the same address; see below.
#'
#' For another question use another function:
#'
#' * The exact address, to open, store or download it: [serialize_url()].
#' * Whether two URLs are the same, or two tables joined by URL: [get_url_key()]
#'   and [url_left_join()].
#'
#' @section Different pages can get the same address:
#' A tidy address is a label. It may not open the page, and two pages, or even
#' two sites, can get the same one:
#'
#' * **The port.** `example.com:8080` can be another site than `example.com`.
#'   Both become `https://example.com`. Keep the port with `keep = "port"` if
#'   your list has such sites.
#' * **The query.** In many shops `?variant=42` or `?page=2` is a page of its
#'   own. Name those parameters in `params_keep`. [query_param_summary()] shows
#'   which parameters your URLs have.
#' * **The `#` part** always goes, also on a site that uses it for pages, as in
#'   `example.com/#/shoes`. So do a user name and a password.
#' * https, no `www.`, no slash at the end and no index page are guesses that
#'   hold for most sites. Use `keep` where they don't.
#'
#' @section One page can still get two addresses:
#' * `/Shoes` and `/shoes` stay apart, as they are two pages on many sites, and
#'   so do `m.example.com` and `example.com`.
#' * `/café` and `/caf%C3%A9` stay apart. `path_encoding = "decode"` makes them
#'   one, in readable letters, and `"encode"` in the form that browsers request.
#' * In a query that stays, `?a=1&b=2` and `?b=2&a=1` stay apart.
#'   `sort_params = TRUE` makes them one.
#'
#' @section The query:
#' `?id=1&utm_source=2&ref=3` becomes:
#'
#' | Call | Result |
#' |---|---|
#' | no option | no query, and a message if that may matter |
#' | `query = "drop"` | no query, and no message |
#' | `query = "drop_trackers"` | `id=1&ref=3` |
#' | `query = "keep"` | `id=1&utm_source=2&ref=3` |
#' | `params_keep = "id"` | `id=1` |
#' | `params_drop = "ref"` | `id=1&utm_source=2` |
#' | `params_drop = "ref", query = "drop_trackers"` | `id=1` |
#'
#' A list means exactly the parameters in it: `params_keep` keeps only those,
#' and `params_drop` drops only those. In a name, `*` stands for any text, as in
#' `"ref*"`, and upper and lower case are the same. `would_drop` in
#' [query_param_summary()] shows which parameters are known trackers.
#'
#' What stays is written as it stands in the address, so `?flag` and `?flag=`
#' stay apart.
#'
#' @section Messages:
#' `tidy_url()` tells you, once per call, about two things it dropped:
#'
#' * Parameters that are not known trackers, if you name none of `query`,
#'   `params_keep` and `params_drop`. `query = "drop"` hides the message.
#' * Ports other than 80, 443 and the usual one of the scheme.
#'   `suppressMessages(tidy_url(x), classes = "rurl_port_dropped")` hides that
#'   message and nothing else. The class of the first is `rurl_query_dropped`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param ... Options you will rarely need, by their full name. [rurl_options]
#'   explains them:
#'   * for the address: `subdomain_levels_to_keep`, `case_handling`,
#'     `path_normalization` and `credential_handling`;
#'   * for the spelling of names and paths: `host_encoding` and `path_encoding`.
#'     Names come out in readable letters, as in `bücher.example`, and
#'     `host_encoding = "idna"` gives `xn--bcher-kva.example`;
#'   * for a query that stays: `sort_params`, `empty_param_handling`,
#'     `params_case_sensitive` and `decode_plus`;
#'   * for reading the URL: `scheme_acceptance`, `tld_source` and `engine`.
#'     `scheme_acceptance = "general"` lets in every scheme, and cleans the
#'     query of http and https URLs only.
#' @param keep What to leave as it is, one or more of:
#'   * `"http"`: an http URL stays http.
#'   * `"www"`: `www.` stays where it is.
#'   * `"port"`: a port stays, unless it is the usual one of the scheme, such as
#'     443 for https. An http URL that keeps its port also stays http.
#'   * `"trailing_slash"`: `/a/` stays `/a/`, and `/a` stays `/a`.
#'     `/a/index.html` becomes `/a/`.
#'   * `"index_page"`: `/a/index.html` stays.
#' @param query What happens to the query, the part after the `?`:
#'   * `"drop"` (default) removes all of it.
#'   * `"drop_trackers"` removes known trackers, such as `utm_source` and
#'     `gclid`, and keeps the rest.
#'   * `"keep"` keeps all of it.
#' @param params_keep The only parameters to keep, such as
#'   `c("variant", "page")`: one name per string, without the `=`. For a name
#'   that holds a `=`, `&`, `?` or `,` use [get_clean_url()].
#' @param params_drop The only parameters to drop. With
#'   `query = "drop_trackers"`, these and the known trackers.
#' @param missing_scheme How to read `example.com/a` and `//example.com/a`,
#'   which lack the `https://`. `"https"` or `"http"` reads them as if that
#'   stood in front of them. `NULL` (default) gives `NA` for them. Use it for a
#'   list of web addresses only: `tel:123` would become the host `tel`, and
#'   `index.html` a host as well. A path from a log file, such as `/shoes`,
#'   needs its site: `paste0("https://example.com", path)`.
#' @param url_standard `"whatwg"` (default) reads a URL as browsers do.
#'   `"rfc3986"` follows the older general grammar. See
#'   `vignette("url-standard")`.
#' @return A character vector with one address per element of `url`, in the same
#'   order. An ftp or file address keeps its scheme. `NA` for a URL that can't
#'   be read, and for one that is no web, ftp or file address, such as
#'   `mailto:jane@example.com`, unless `scheme_acceptance` lets it in. There is
#'   no message about them: look with `url[is.na(tidy_url(url))]`. For a list of
#'   pages without repeats, use `unique()` on the result.
#' @seealso [query_param_summary()] to see which parameters your URLs have,
#'   [rurl_options] for the rare options. [get_clean_url()] cleans URLs in other
#'   ways: it can also add `www.` or a slash, or write http.
#' @export
#' @examples
#' tidy_url(c(
#'   "HTTP://www.Example.com/shoes/index.html#top",
#'   "https://example.com/shoes/?utm_source=news",
#'   "https://example.com:443/shoes"
#' ))
#'
#' # In a shop, some parameters are pages of their own. A message says so.
#' x <- c(
#'   "https://shop.example.com/shoes?variant=42&utm_source=news",
#'   "https://shop.example.com/shoes?page=2"
#' )
#' tidy_url(x)
#' tidy_url(x, params_keep = c("variant", "page"))
#' tidy_url(x, query = "drop_trackers")
#'
#' # Leave some things as they are.
#' tidy_url("http://www.example.com/a/", keep = c("www", "trailing_slash"))
#'
#' # Two sites, one address, unless you keep the port.
#' y <- c("http://example.com:8080/a", "http://example.com/a")
#' tidy_url(y)
#' tidy_url(y, keep = "port")
#'
#' # Addresses that people typed, without the https://.
#' tidy_url(c("example.com/a", "//example.com/b"), missing_scheme = "https")
tidy_url <- function(url,
                     ...,
                     keep = NULL,
                     query = c("drop", "drop_trackers", "keep"),
                     params_keep = NULL,
                     params_drop = NULL,
                     missing_scheme = NULL,
                     url_standard = "whatwg") {
  shown <- setdiff(names(formals()), c("url", "..."))
  rare <- .checked_dots(list(...), "tidy_url", shown, .TIDY_RARE, .TIDY_INSTEAD)
  .check_tidy_keep(keep)
  if (missing(query)) {
    query <- NULL
  }
  rule <- .query_rule(query, params_keep, params_drop, names(rare))
  opts <- .tidy_options(
    c(.tidy_kept(keep), rule$options, rare),
    denylist_source = rule$denylist_source, missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  url <- .url_vector(url)

  cols <- ._parse_urls_cached(url, opts)
  tidy <- cols$clean_url
  tidy[attr(cols, "null_row")] <- NA_character_
  written <- !is.na(tidy)
  if (rule$unnamed) {
    dropped <- written & attr(cols, "semantic_transform_eligible")
    .tell_dropped_params(
      cols$query[dropped], opts$url_standard, opts$missing_scheme
    )
  }
  if (!"port" %in% keep) {
    .tell_dropped_ports(cols$port[written], cols$scheme[written], keep)
  }
  unname(tidy)
}

# --- The options -------------------------------------------------------------

# The options of `tidy_url()` that stand behind `...`.
.TIDY_RARE <- c(
  "subdomain_levels_to_keep", "case_handling", "path_normalization",
  "credential_handling", "host_encoding", "path_encoding", "sort_params",
  "empty_param_handling", "params_case_sensitive", "decode_plus",
  "scheme_acceptance", "tld_source", "engine"
)

# What each value of `keep` says in the options of get_clean_url().
.TIDY_KEEP <- list(
  http = list(protocol_handling = "keep"),
  www = list(www_handling = "none"),
  port = list(port_handling = "strip_default"),
  trailing_slash = list(trailing_slash_handling = "none"),
  index_page = list(index_page_handling = "keep")
)

# What to write in place of an option of get_clean_url() that `tidy_url()`
# doesn't have. It holds whatever value the option was given.
.TIDY_INSTEAD <- c(
  profile = paste0(
    "tidy_url() always cleans as `profile = \"seo\"` does. Leave it out, or ",
    "use get_clean_url() for another profile."
  ),
  protocol_handling = paste0(
    "tidy_url() writes https. To leave http as it is, use `keep = \"http\"`."
  ),
  www_handling = paste0(
    "tidy_url() removes `www.`. To leave it as it is, use `keep = \"www\"`."
  ),
  trailing_slash_handling = paste0(
    "tidy_url() removes the slash at the end. To leave it as it is, use ",
    "`keep = \"trailing_slash\"`."
  ),
  index_page_handling = paste0(
    "tidy_url() removes index pages. To leave them, use ",
    "`keep = \"index_page\"`."
  ),
  port_handling = paste0(
    "tidy_url() removes the port. To leave it, use `keep = \"port\"`."
  ),
  query_handling = paste0(
    "It is called `query` here, and `\"filter\"` is `\"drop_trackers\"`. To ",
    "keep only some parameters, name them in `params_keep`."
  ),
  scheme_policy = paste0(
    "`missing_scheme = \"https\"` reads `example.com/a` and `//example.com/a`."
  ),
  scheme_relative_handling = paste0(
    "`missing_scheme = \"https\"` reads `example.com/a` and `//example.com/a`."
  ),
  source = "It is called `tld_source` here.",
  standard = "It is called `url_standard`.",
  path_normalisation = "It is spelled `path_normalization` here."
)

# The options in `dots`, a list(...), that the call sets: an option that is NULL
# is as good as left out.
.checked_dots <- function(dots, fn, shown, rare, instead = character()) {
  .check_dot_names(dots, fn, shown, rare, instead = instead)
  dots[!vapply(dots, is.null, NA)]
}

# An error unless every option in `dots`, a list(...), has a name that `fn`
# takes. Everything behind the input has to be named, in full and once, since R
# would take a shortened name for no name at all here. `shown` are the options
# in the argument list of `fn`, `rare` those behind its `...`, `old` the names
# that it still knows but no message offers, and `instead` the advice for a name
# from another function.
.check_dot_names <- function(dots, fn, shown, rare, old = character(),
                             instead = character()) {
  named <- .if_null(names(dots), rep("", length(dots)))
  if (!all(nzchar(named))) {
    stop(
      "Write the name of every option of ", fn, "(), as in `", shown[[1L]],
      " = ...`. It takes ", toString(paste0("`", shown, "`")),
      ". See ?rurl_options for the rare ones.",
      call. = FALSE
    )
  }
  if (anyDuplicated(named) > 0L) {
    stop("`", named[anyDuplicated(named)], "` is in the call twice.",
         call. = FALSE)
  }
  unknown <- setdiff(named, c(shown, rare, old))
  if (length(unknown) > 0L) {
    stop(
      "`", unknown[[1L]], "` is not an option of ", fn, "(). ",
      .other_name(unknown[[1L]], c(shown, rare), instead),
      call. = FALSE
    )
  }
}

# What to say about an option name that a function doesn't have.
.other_name <- function(name, known, instead) {
  if (name %in% names(instead)) {
    return(instead[[name]])
  }
  near <- known[startsWith(known, name)]
  if (length(near) == 0L) {
    away <- utils::adist(name, known, ignore.case = TRUE)[1L, ]
    near <- known[away == min(away) & away <= 3L]
  }
  if (length(near) == 0L) {
    return("See ?rurl_options for the options.")
  }
  paste0("Did you mean ", toString(paste0("`", near, "`")), "?")
}

.check_tidy_keep <- function(keep) {
  can <- names(.TIDY_KEEP)
  if (!is.null(keep) && !(is.character(keep) && all(keep %in% can))) {
    stop(
      "`keep` takes one or more of ", toString(dQuote(can, FALSE)),
      ". For parameters use `params_keep`.",
      call. = FALSE
    )
  }
}

.tidy_kept <- function(keep) {
  do.call(c, unname(.TIDY_KEEP[unique(keep)]))
}

# What `query`, `params_keep` and `params_drop` say together, in the options of
# get_clean_url(). NULL is an option that the call leaves out, and `more` holds
# the names of the rare ones. A list means exactly itself: with `params_drop`
# alone the trackers stay, so the filter gets no list of them. `default` is what
# the function does with the query if the call says nothing about it.
.query_rule <- function(query, params_keep, params_drop, more,
                        default = "drop") {
  query <- .check_query_words(query)
  .check_query_lists(query, params_keep, params_drop)
  has_list <- !is.null(params_keep) || !is.null(params_drop)
  words <- if (!is.null(query)) query else if (has_list) "keep" else default
  .check_query_rare(words, has_list, more)

  handling <- if (!is.null(params_keep)) {
    "allow"
  } else if (!is.null(params_drop) || words == "drop_trackers") {
    "filter"
  } else {
    words
  }
  list(
    options = list(
      query_handling = handling, params_keep = params_keep,
      params_drop = params_drop
    ),
    denylist_source = if (words == "drop_trackers") "builtin",
    unnamed = is.null(query) && !has_list
  )
}

# `query`, or NULL where a wrapper passes on all three values, its own default.
.check_query_words <- function(query) {
  can <- c("drop", "drop_trackers", "keep")
  if (is.null(query) || (length(query) == 3L && setequal(query, can))) {
    return(NULL)
  }
  if (!(is.character(query) && length(query) == 1L && query %in% can)) {
    stop(
      "`query` must be one of ", toString(dQuote(can, FALSE)), ".",
      call. = FALSE
    )
  }
  can[[match(query, can)]]
}

# What `params_keep` and `params_drop` take for a mistake, not for a name:
# `"variant,page"` or `"variant=42"` would match nothing and so, without a word,
# drop what the caller wants to keep.
.NOT_IN_A_NAME <- "[=&?,]"

.check_param_names <- function(names, arg) {
  if (!is.character(names)) {
    return(invisible(NULL))
  }
  names <- .latin1_input_to_utf8(names)
  if (any(Encoding(names) == "bytes") || !all(validUTF8(names))) {
    stop(
      "`", arg, "` takes names as text, in UTF-8 or marked as Latin-1. One ",
      "of them holds other bytes.",
      call. = FALSE
    )
  }
  wrong <- names[!is.na(names) & .bytes_detect(names, .NOT_IN_A_NAME)]
  if (length(wrong) > 0L) {
    stop(
      "`", arg, "` takes one name per string, as in `", arg,
      " = c(\"variant\", \"page\")`, not ",
      dQuote(.shown_name(wrong[[1L]]), FALSE),
      ". For a name that holds a `=`, `&`, `?` or `,` use get_clean_url().",
      call. = FALSE
    )
  }
}

.check_query_lists <- function(query, params_keep, params_drop) {
  .check_param_names(params_keep, "params_keep")
  .check_param_names(params_drop, "params_drop")
  if (!is.null(params_keep) && !is.null(params_drop)) {
    stop(
      "Use `params_keep`, the only parameters to keep, or `params_drop`, the ",
      "ones to drop, not both.",
      call. = FALSE
    )
  }
  if (!is.null(params_keep) && identical(query, "drop_trackers")) {
    stop(
      "`params_keep` keeps only the parameters in it, so the trackers go ",
      "anyway. Leave `query` out. To drop the trackers but one, use ",
      "get_clean_url().",
      call. = FALSE
    )
  }
  if (!is.null(params_drop) && identical(query, "drop")) {
    stop(
      "`query = \"drop\"` drops every parameter. Leave `query` out to drop ",
      "only those in `params_drop`.",
      call. = FALSE
    )
  }
}

# The rare options for the query, where there is none left for them to change.
.check_query_rare <- function(words, has_list, more) {
  more <- intersect(more, c(
    "sort_params", "empty_param_handling", "params_case_sensitive",
    "decode_plus"
  ))
  if (has_list || words == "drop_trackers" || length(more) == 0L) {
    return(invisible(NULL))
  }
  if ("params_case_sensitive" %in% more) {
    stop(
      "`params_case_sensitive` needs names to compare. Add `params_keep`, ",
      "`params_drop` or `query = \"drop_trackers\"`.",
      call. = FALSE
    )
  }
  if (words == "drop") {
    stop(
      "`", more[[1L]], "` needs a query, and this call drops it. Add ",
      "`query = \"keep\"`, `query = \"drop_trackers\"` or `params_keep`.",
      call. = FALSE
    )
  }
}

# The finished options: `given`, by the names of get_clean_url(), on top of the
# "seo" profile.
.tidy_options <- function(given, denylist_source, missing_scheme,
                          url_standard) {
  given$url_standard <- .validate_url_standard(url_standard)
  for (name in names(given)) {
    given[name] <- list(.option_value(name, given[[name]]))
  }
  .check_tidy_governed(given)
  bundle <- .resolve_profile("seo", given[names(given) %in% .PROFILE_KNOBS])
  own <- given[setdiff(names(given), names(bundle$opts))]
  args <- .merge_profile_args(c(bundle$opts, own), bundle)
  args$missing_scheme <- .validate_missing_scheme(missing_scheme)
  if (is.null(args$missing_scheme)) {
    # RFC 3986 reads `//example.com/a` without a scheme. A tidy address has one,
    # and nobody named it, so the row is NA, as under WHATWG.
    args$scheme_relative_handling <- "error"
  }
  do.call(
    .parse_options, c(args, list(denylist_source = denylist_source))
  )
}

# The standard decides about the letter case of the host and the `.` and `..`
# steps of the path. The general check says so too, but advises a profile, which
# `tidy_url()` doesn't have.
.check_tidy_governed <- function(given) {
  own <- .URL_STANDARD_PROFILES[[given$url_standard]]
  for (name in intersect(names(.url_standard_governed_choices), names(given))) {
    can <- c(own[[name]], if (.is_whatwg(given$url_standard)) {
      .WHATWG_CLEAN_ONLY_VALUES[[name]]
    })
    if (!given[[name]] %in% can) {
      stop(
        "tidy_url() can't use `", name, " = \"", given[[name]], "\"`: under ",
        "`url_standard = \"", given$url_standard, "\"` it takes ",
        toString(dQuote(can, FALSE)), ".",
        call. = FALSE
      )
    }
  }
}

# --- The messages ------------------------------------------------------------

# How many names or ports a message shows, and how long a name may be.
.TOLD_AT_MOST <- 5L
.TOLD_NAME_LENGTH <- 40L

# Say which parameters went with the query, if they may have mattered: those
# that the built-in list of trackers doesn't know. `query` has one element per
# URL that lost its query, NA where it had none.
.tell_dropped_params <- function(query, url_standard, missing_scheme) {
  names <- .untracked_params(query, url_standard)
  if (length(names) == 0L) {
    return(invisible(NULL))
  }
  told <- utils::head(names, .TOLD_AT_MOST)
  shown <- .shown_name(told)
  # A quoted name can't pass for two names or for the end of the sentence.
  open <- !nzchar(shown) | .bytes_detect(shown, "[ ,;:()]")
  # A name goes into the advice only if it works there as it stands.
  usable <- told[shown == told & nzchar(told) &
                   !grepl("*", told, fixed = TRUE) &
                   !.bytes_detect(told, .NOT_IN_A_NAME)]
  others <- length(names) - length(told)
  .tell("rurl_query_dropped", paste0(
    "Dropped the query, including: ",
    .told_list(ifelse(open, dQuote(shown, FALSE), shown), others), ".\n",
    if (others > 0L) paste0(.counts_params(missing_scheme), "\n"),
    if (length(usable) > 0L) {
      paste0("To keep some: params_keep = ", .as_r_code(usable), ". ")
    },
    "To hide this message: query = \"drop\"."
  ))
}

.counts_params <- function(missing_scheme) {
  if (is.null(missing_scheme)) {
    return("query_param_summary() counts all parameters.")
  }
  paste0(
    "query_param_summary(x, missing_scheme = \"", missing_scheme,
    "\") counts all parameters."
  )
}

# The decoded names of the parameters in `query` that are no known trackers:
# those in the most elements first, then in the order they come. What counts as
# a parameter and as a tracker is query_param_summary()'s rule, asked here for
# all queries at once.
.untracked_params <- function(query, url_standard) {
  query <- query[!is.na(query) & nzchar(query)]
  distinct <- unique(query)
  times <- tabulate(match(query, distinct), length(distinct))
  parts <- .bytes_split_fixed(distinct, "&", keep_trailing_empty = FALSE)
  from <- rep(seq_along(parts), lengths(parts))
  parts <- unlist(parts, use.names = FALSE)
  real <- nzchar(parts)
  if (!any(real)) {
    return(character())
  }
  from <- from[real]
  written <- .bytes_replace(parts[real], "(?s)=.*", "")

  spelled <- unique(written)
  text <- .decode_query_tokens(spelled, FALSE, FALSE, url_standard)
  known <- .param_matches(
    text, .compile_param_matcher(.resolve_query_denylist(), FALSE)
  )
  names <- unique(text[!known])
  # The name of each parameter, by its place in `names`. A name that a query
  # has twice counts once.
  at <- match(text, names)
  at[known] <- NA
  at <- at[match(written, spelled)]
  once <- which(!is.na(at) & !duplicated(from * (length(names) + 1) + at))
  urls <- vapply(
    split(times[from[once]], factor(at[once], seq_along(names))), sum, 0
  )
  names[order(-urls)]
}

# Say which ports went, if one may have named another site: any but 80, 443 and
# the scheme's own.
.tell_dropped_ports <- function(port, scheme, keep) {
  other <- !is.na(port) & !port %in% c(80L, 443L) &
    !.is(port == .scheme_default_port_vec(scheme), TRUE)
  if (!any(other)) {
    return(invisible(NULL))
  }
  port <- port[other]
  ports <- unique(port)
  ports <- ports[order(-tabulate(match(port, ports)))]
  told <- utils::head(ports, .TOLD_AT_MOST)
  .tell("rurl_port_dropped", paste0(
    "Dropped ports: ", .told_list(told, length(ports) - length(told)),
    ". To keep them: keep = ", .as_r_code(unique(c(keep, "port"))), "."
  ))
}

# A message of its own class, so that a caller can hide this one alone.
.tell <- function(class, text) {
  message(structure(
    class = c(class, "message", "condition"),
    list(message = paste0(text, "\n"), call = NULL)
  ))
}

.told_list <- function(x, others) {
  if (others == 0L) {
    return(toString(x))
  }
  paste(toString(x), "and", others, if (others > 1L) "others" else "other")
}

.as_r_code <- function(x) {
  if (length(x) == 0L) {
    return("character()")
  }
  code <- toString(vapply(x, .r_string, ""))
  if (length(x) > 1L) paste0("c(", code, ")") else code
}

# What stands for itself in no string of R code. The backslash goes first.
.R_ESCAPES <- c(
  "\\" = "\\\\", "\"" = "\\\"", "\n" = "\\n", "\r" = "\\r", "\t" = "\\t"
)

# `x` as a string of R code. The code has to work when it is copied, so in a
# session that isn't UTF-8 a letter beyond ASCII stands there as `\U{e9}`.
.r_string <- function(x) {
  for (i in seq_along(.R_ESCAPES)) {
    x <- gsub(names(.R_ESCAPES)[[i]], .R_ESCAPES[[i]], x, fixed = TRUE)
  }
  if (!l10n_info()[["UTF-8"]]) {
    code <- utf8ToInt(x)
    x <- paste(
      ifelse(code < 128L, intToUtf8(code, multiple = TRUE),
             sprintf("\\U{%x}", code)),
      collapse = ""
    )
  }
  dQuote(x, FALSE)
}

# A parameter name as a message shows it. Somebody else may have written it, so
# it is shortened, and what is invisible, breaks the line or ends a string shows
# as a token, by the rule of format_url().
.shown_name <- function(x) {
  long <- nchar(x, "chars") > .TOLD_NAME_LENGTH
  x[long] <- paste0(substr(x[long], 1L, .TOLD_NAME_LENGTH - 3L), "...")
  x <- .format_escape(x, delims = integer(), decode = FALSE)
  for (mark in c("\"", "'", "`", "\\")) {
    x <- gsub(mark, .format_token(utf8ToInt(mark)), x, fixed = TRUE)
  }
  x
}
