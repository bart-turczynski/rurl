# The older option names in the functions for one part, a table, a key or a
# resolved link (#106): 27 stop, 28 warn and 6 work in silence.

oo_url <- c(
  "http://WWW.b.Example.com:80/A//x/../index.html?b=2&utm_source=n#f",
  "https://www.example.co.uk/a/", "//example.com/p", "example.com/q", NA
)

oo_call <- function(fn, args, x = oo_url) do.call(fn, c(list(x), args))

oo_message <- function(expr, class) {
  tryCatch({
    expr
    NA_character_
  }, error = function(e) {
    if (class == "error") conditionMessage(e) else stop(e)
  }, deprecatedWarning = function(w) {
    if (class == "deprecatedWarning") conditionMessage(w) else stop(w)
  })
}

# The call that a message advises, or NA. It ends with the sentence.
oo_advised <- function(message) {
  code <- regmatches(message, regexec(
    paste0("(?:[Uu]se|Clean the result:) ((?:to(?:upper|lower)|get_|safe_|",
           "serialize_).*?\\)(?:\\$[a-z]+)?)(?:\\.(?: `|$)|, or)"),
    message, perl = TRUE
  ))[[1L]]
  if (length(code) == 2L) code[[2L]] else NA_character_
}

oo_run <- function(code, ...) {
  expect_no_warning(eval(str2lang(code), list(x = oo_url, ...), globalenv()))
}

oo_values <- list(
  protocol_handling = list("https", "strip", "none"),
  www_handling = list("strip", "add", "if_no_subdomain"),
  subdomain_levels_to_keep = list(0, 1L),
  case_handling = list("lower", "upper", "keep", "lower_host"),
  trailing_slash_handling = list("strip", "add"),
  index_page_handling = list("strip"),
  path_normalization = list("both", "none", "collapse_slashes", "dot_segments"),
  path_normalisation = list("both", "none"),
  engine = list("any"),
  source = list("icann", "private"),
  scheme_policy = list("infer", "require"),
  scheme_relative_handling = list("http", "https", "keep", "error"),
  query_handling = list("filter", "allow", "drop", "keep")
)

oo_pairs <- function(what) {
  pairs <- lapply(names(.OLD_OPTIONS), function(name) {
    fns <- .OLD_OPTIONS[[name]][[what]]
    data.frame(fn = fns, name = rep(name, length(fns)))
  })
  do.call(rbind, pairs)
}

test_that("the table has the names that the design counts", {
  expect_identical(nrow(oo_pairs("stop")), 27L)
  expect_identical(nrow(oo_pairs("warn")), 28L)
  expect_identical(nrow(oo_pairs("silent")), 6L)
  every <- rbind(oo_pairs("stop"), oo_pairs("warn"), oo_pairs("silent"))
  expect_false(anyDuplicated(every) > 0L)
  # None of them is in an argument list.
  shown <- mapply(function(fn, name) name %in% names(formals(fn)),
                  every$fn, every$name)
  expect_false(any(shown))
})

test_that("a name that can't change the answer stops, and its advice runs", {
  pairs <- oo_pairs("stop")
  for (i in seq_len(nrow(pairs))) {
    fn <- pairs$fn[[i]]
    name <- pairs$name[[i]]
    for (value in oo_values[[name]]) {
      told <- oo_message(oo_call(fn, stats::setNames(list(value), name)),
                         "error")
      info <- paste(fn, name, value)
      expect_match(told, paste0("`", name, "` is not an option of ", fn, "()"),
                   fixed = TRUE, info = info)
      code <- oo_advised(told)
      expect_true(
        !is.na(code) || grepl("Leave it out", told, fixed = TRUE), info = info
      )
      if (!is.na(code)) oo_run(code)
    }
  }
})

test_that("the advice of an error gives what the option asked for", {
  advised <- function(...) {
    eval(str2lang(oo_advised(oo_message(..., "error"))), list(x = oo_url[1:2]))
  }
  expect_identical(
    advised(get_host(oo_url, www_handling = "strip")),
    c("b.example.com", "example.co.uk")
  )
  expect_identical(
    advised(get_host(oo_url, www_handling = "strip", case_handling = "upper",
                     subdomain_levels_to_keep = 0)),
    c("EXAMPLE.COM", "EXAMPLE.CO.UK")
  )
  expect_identical(
    advised(get_host(oo_url, case_handling = "keep")),
    c("WWW.b.Example.com", "www.example.co.uk")
  )
  expect_identical(
    advised(get_path(oo_url, trailing_slash_handling = "strip",
                     index_page_handling = "strip")),
    c("/A", "/a")
  )
  expect_identical(
    advised(get_path(oo_url, path_normalization = "none")),
    c("/A//x/../index.html", "/a/")
  )
  expect_identical(
    advised(get_path(oo_url, path_normalisation = "both")),
    c("/A/index.html", "/a/")
  )
  expect_identical(
    advised(get_path(oo_url, case_handling = "lower")),
    c("/a//index.html", "/a/")
  )
  expect_identical(
    advised(get_scheme(oo_url, protocol_handling = "https")),
    c("https", "https")
  )
})

test_that("the advice keeps the other options of the call", {
  told <- oo_message(get_host(
    "example.com/a", www_handling = "add", missing_scheme = "https",
    host_encoding = "unicode", scheme_acceptance = "web",
    url_standard = "rfc3986"
  ), "error")
  expect_identical(oo_advised(told), paste0(
    "get_host(get_clean_url(serialize_url(x, missing_scheme = \"https\", ",
    "url_standard = \"rfc3986\"), www_handling = \"add\", url_standard = ",
    "\"rfc3986\"), scheme_acceptance = \"web\", host_encoding = \"unicode\", ",
    "url_standard = \"rfc3986\")"
  ))
  oo_run(oo_advised(told))
  told <- oo_message(get_domain(
    "example.com/a", www_handling = "strip", scheme_policy = "infer",
    source = "icann"
  ), "error")
  expect_identical(oo_advised(told), paste0(
    "get_domain(get_clean_url(serialize_url(x, missing_scheme = \"http\"), ",
    "www_handling = \"strip\", source = \"icann\"), tld_source = \"icann\")"
  ))
  oo_run(oo_advised(told))
})

test_that("a name with a better way warns once and keeps its meaning", {
  pairs <- oo_pairs("warn")
  pairs <- pairs[!pairs$fn %in% c("url_key_policy", "resolve_url"), ]
  for (i in seq_len(nrow(pairs))) {
    fn <- pairs$fn[[i]]
    name <- pairs$name[[i]]
    for (value in oo_values[[name]]) {
      info <- paste(fn, name, value)
      old <- stats::setNames(list(value), name)
      warned <- capture_warnings(got <- oo_call(fn, old))
      expect_length(warned, 1L)
      expect_match(warned[[1L]], "rurl 5.0.0", fixed = TRUE, info = info)
      expect_warning(oo_call(fn, old), class = "deprecatedWarning")
      code <- oo_advised(warned[[1L]])
      if (!is.na(code)) oo_run(code)
      if (name == "source") {
        expect_identical(got, oo_call(fn, list(tld_source = value)),
                         info = info)
      }
      if (name == "scheme_policy") {
        x <- oo_url[c(1L, 2L, 4L)]
        new <- if (value == "infer") list(missing_scheme = "http") else list()
        expect_identical(
          suppressWarnings(oo_call(fn, list(scheme_policy = value), x)),
          oo_call(fn, new, x), info = info
        )
      }
    }
  }
})

test_that("`scheme_policy` still leaves a `//` address alone", {
  expect_identical(
    suppressWarnings(get_host(oo_url[3:4], scheme_policy = "infer")),
    c(NA, "example.com")
  )
  expect_identical(get_host(oo_url[3:4], missing_scheme = "http"),
                   rep("example.com", 2L))
  expect_identical(
    suppressWarnings(get_scheme(
      oo_url[3:4], scheme_policy = "infer", scheme_relative_handling = "https"
    )),
    c("https", "http")
  )
})

test_that("`query_handling` keeps its meaning beside the lists", {
  u <- "http://a.example/?id=1&utm_source=2&ref=3"
  old <- function(...) suppressWarnings(get_query(u, ...))
  told <- function(...) oo_message(get_query(u, ...), "deprecatedWarning")
  expect_identical(
    old(query_handling = "filter", params_keep = "utm_source"),
    "id=1&utm_source=2&ref=3"
  )
  expect_identical(old(query_handling = "filter", params_drop = "ref"), "id=1")
  expect_identical(old(query_handling = "allow", params_keep = "id"), "id=1")
  expect_identical(old(query_handling = "keep", params_keep = "id"),
                   "id=1&utm_source=2&ref=3")
  expect_identical(old(query_handling = "drop"), "")
  # What the warnings advise gives the same.
  expect_identical(get_query(u, query = "drop_trackers", params_drop = "ref"),
                   "id=1")
  expect_identical(get_query(u, params_keep = "id"), "id=1")
  expect_identical(get_query(u, query = "drop"), "")
  expect_match(told(query_handling = "keep", params_keep = "id"),
               "Leave `query_handling` and `params_keep` out",
               fixed = TRUE)
  expect_match(told(query_handling = "allow", params_keep = "id"),
               "Leave `query_handling` out", fixed = TRUE)
  expect_match(told(query_handling = "filter"),
               "`query = \"drop_trackers\"`", fixed = TRUE)
  code <- oo_advised(told(
    query_handling = "filter", params_keep = "utm_source", decode = FALSE
  ))
  expect_identical(eval(str2lang(code), list(x = u)), "id=1&utm_source=2&ref=3")
  expect_error(get_query(u, query_handling = "keep", query = "keep"),
               "old name of `query`", fixed = TRUE)
})

test_that("the advice fits the other options for the query", {
  u <- "http://a.example/?b=1&A=2"
  told <- function(...) oo_message(get_query(u, ...), "deprecatedWarning")
  expect_match(
    told(query_handling = "drop", sort_params = TRUE, decode_plus = TRUE),
    "use `query = \"drop\"` without `sort_params` and `decode_plus`.",
    fixed = TRUE
  )
  expect_match(
    told(query_handling = "keep", params_case_sensitive = TRUE),
    "Leave `query_handling` and `params_case_sensitive` out", fixed = TRUE
  )
  # A name goes into the advice as a string of R code.
  odd <- c("a\"b", "c\\n", "d\ne")
  code <- oo_advised(told(query_handling = "filter", params_keep = odd))
  expect_identical(as.list(str2lang(code)[[2L]])$params_keep,
                   as.call(c(quote(c), as.list(odd))))
  expect_identical(.as_r_code(character()), "character()")
})

test_that("an old value works as a part of the word, and so does its advice", {
  told <- function(...) oo_message(..., "deprecatedWarning")
  x <- "a.example"
  expect_identical(suppressWarnings(get_scheme(x, scheme_policy = "i")), "http")
  expect_match(told(get_scheme(x, scheme_policy = "i")),
               "use `missing_scheme = \"http\"`", fixed = TRUE)
  expect_match(told(get_query(x, query_handling = "f")),
               "use `query = \"drop_trackers\"`", fixed = TRUE)
  expect_match(
    told(resolve_url("a", "http://b.example/", form = "n",
                     url_standard = "rfc3986")),
    "form = \"normalized\"", fixed = TRUE
  )
  expect_error(resolve_url(character(), x, form = "bogus"), "should be one of")
})

test_that("a wrapper may pass on the choices of its own argument list", {
  # rurl 3.1.0 had "infer" first.
  x <- "a.example"
  choices <- c("infer", "require")
  expect_identical(suppressWarnings(get_host(x, scheme_policy = choices)), x)
  expect_identical(get_clean_url(x, scheme_policy = choices),
                   get_clean_url(x, scheme_policy = "infer"))
  expect_identical(get_clean_url(x, scheme_policy = rev(choices)),
                   NA_character_)
})

test_that("a scheme that the URL doesn't have stays NA in the advice", {
  code <- oo_advised(oo_message(
    get_scheme("x", scheme_policy = "infer", protocol_handling = "none"),
    "error"
  ))
  expect_identical(code, "get_scheme(x)")
})

test_that("the six names that packages on CRAN pass work in silence", {
  expect_no_warning(got <- get_parse_verdicts(
    oo_url, scheme_policy = "infer", scheme_relative_handling = "http",
    protocol_handling = "keep"
  ))
  expect_identical(got, get_parse_verdicts(oo_url, missing_scheme = "http"))
  expect_no_warning(got <- get_url_diagnostics(oo_url, scheme_policy = "infer"))
  expect_identical(got[-3L],
                   get_url_diagnostics(oo_url, missing_scheme = "http")[-3L])
  expect_no_warning(got <- serialize_url(oo_url, standard = "rfc3986"))
  expect_identical(got, serialize_url(oo_url, url_standard = "rfc3986"))
  expect_no_warning(
    got <- resolve_url("?a", oo_url[[2L]], output = "serialized")
  )
  expect_identical(got, "https://www.example.co.uk/a/?a")
})

test_that("an option and its old name are an error together", {
  expect_error(get_domain(oo_url, source = "icann", tld_source = "icann"),
               "`source` is the old name of `tld_source`", fixed = TRUE)
  expect_error(get_host(oo_url, scheme_policy = "infer",
                        missing_scheme = "http"),
               "Use `missing_scheme` without `scheme_policy`", fixed = TRUE)
  expect_error(safe_parse_urls(oo_url, scheme_policy = "infer",
                               missing_scheme = "http"),
               "Use `missing_scheme` without `scheme_policy`", fixed = TRUE)
  expect_error(serialize_url(oo_url, standard = "whatwg",
                             url_standard = "whatwg"),
               "`standard` is the old name of `url_standard`", fixed = TRUE)
  expect_error(url_key_policy("whatwg", standard = "whatwg"),
               "`standard` is the old name of `url_standard`", fixed = TRUE)
})

test_that("url_key_policy() and resolve_url() warn about one name each", {
  expect_warning(got <- url_key_policy(standard = "rfc3986"),
                 "`standard` is now called `url_standard`",
                 class = "deprecatedWarning")
  expect_identical(got, url_key_policy("rfc3986"))

  expect_warning(
    got <- resolve_url("%7ea", "http://A.example/b", form = "normalized",
                       url_standard = "rfc3986"),
    class = "deprecatedWarning"
  )
  expect_identical(got, "http://a.example/~a")
  told <- oo_message(resolve_url("%7ea", "http://A.example/b",
                                 form = "normalized",
                                 url_standard = "rfc3986"), "deprecatedWarning")
  expect_identical(eval(str2lang(oo_advised(told)),
                        list(link = "%7ea", page = "http://A.example/b")), got)
  expect_warning(
    expect_identical(
      resolve_url("%7ea", "http://A.example/b", form = "normalized"),
      "http://a.example/%7ea"
    ),
    "Leave `form` out", class = "deprecatedWarning"
  )
})

test_that("resolve_url() says how to clean its result", {
  clean <- function(..., link = "../c/?q=1",
                    page = "http://www.a.example/b/d") {
    told <- oo_message(resolve_url(link, page, ...), "error")
    expect_match(told, "is not an option of resolve_url()", fixed = TRUE)
    eval(str2lang(oo_advised(told)), list(link = link, page = page))
  }
  expect_identical(clean(output = "clean"), "http://www.a.example/c/")
  expect_identical(clean(www_handling = "strip"), "http://a.example/c/")
  expect_identical(clean(profile = "seo"), "https://a.example/c")
  expect_identical(clean(output = "clean", query_handling = "keep"),
                   "http://www.a.example/c/?q=1")
  expect_identical(
    clean(www_handling = "strip", url_standard = "rfc3986"),
    "http://a.example/c/"
  )
  # A profile that reads by RFC 3986 resolves by it too: `\` is no slash there.
  expect_identical(clean(profile = "rfc-syntax", link = "e\\f"), NA_character_)
  # A page without its scheme is no base.
  expect_identical(
    clean(scheme_policy = "infer", page = "a.example/b/d"),
    "http://a.example/c/"
  )
  expect_error(resolve_url("a", "http://a.example/", output = "raw"),
               "takes only \"serialized\"", fixed = TRUE)
})

test_that("an option needs its full name, once", {
  expect_error(get_domain(oo_url, "keep"), "Write the name of every option")
  expect_error(safe_parse_urls(oo_url, "https"),
               "Write the name of every option")
  expect_error(resolve_url("a", "http://a.example/", "rfc3986"),
               "Write the name of every option")
  expect_error(safe_parse_urls(oo_url, www = "strip"),
               "Did you mean `www_handling`?", fixed = TRUE)
  expect_error(get_host(oo_url, host = "idna"),
               "Did you mean `host_encoding`?", fixed = TRUE)
  twice <- list(oo_url, "web", "web")
  names(twice) <- c("", "scheme_acceptance", "scheme_acceptance")
  expect_error(do.call(get_host, twice), "twice")
  expect_error(get_port(oo_url, no_such = 1), "is not an option of get_port()",
               fixed = TRUE)
  # NULL is as good as left out.
  expect_identical(get_host(oo_url, subdomain_levels_to_keep = NULL),
                   get_host(oo_url))
  # The arguments whose place didn't change.
  expect_identical(check_schemes(oo_url, "https"),
                   check_schemes(oo_url, allowed_schemes = "https"))
  expect_identical(is_valid_host(oo_url, "dns"),
                   is_valid_host(oo_url, rule = "dns"))
  expect_named(check_hosts(oo_url, "dns"),
               c("url", "host", "host_type", "dns", "reasons"))
})

test_that("the parse functions take every older option without a word", {
  # `path_normalization = "none"` is no longer what the standard does.
  old <- setdiff(names(formals(get_clean_url)),
                 c("url", "source", "path_normalization"))
  given <- lapply(formals(get_clean_url)[old], eval)
  expect_no_warning(
    got <- do.call(safe_parse_urls, c(list(oo_url), given))
  )
  expect_identical(got, safe_parse_urls(oo_url))
  expect_identical(
    safe_parse_url(oo_url[[1L]], path_normalisation = "both",
                   tld_source = "icann")$clean_url,
    "http://www.b.example.com/A/index.html"
  )
})

test_that("rurl uses no old name in its own calls", {
  mail <- "mailto:a@example.com"
  expect_no_warning({
    get_mailto_recipients(c(mail, oo_url), missing_scheme = "http")
    url_readings(oo_url)
    resolve_url("a", oo_url, url_standard = "rfc3986")
    get_url_key(oo_url, url_key_policy("rfc3986"))
    format_url(oo_url)
    query_param_summary(oo_url)
    tidy_url(oo_url, query = "drop", missing_scheme = "https")
  })
})

test_that("query_param_summary() reads its lists as tidy_url() does", {
  x <- c("https://shop.example/s?variant=42&utm_source=n&id=7",
         "https://shop.example/s?ref=a", "shop.example/s?late=1")
  dropped <- function(...) {
    got <- query_param_summary(x, ...)
    got$param[got$would_drop]
  }
  expect_identical(dropped(), "utm_source")
  expect_identical(dropped(query = "drop_trackers"), "utm_source")
  expect_identical(dropped(params_keep = "variant"),
                   c("utm_source", "id", "ref"))
  expect_identical(dropped(params_drop = "id"), "id")
  expect_identical(dropped(params_drop = "id", query = "drop_trackers"),
                   c("utm_source", "id"))
  expect_identical(dropped(query = "keep"), character())
  expect_identical(dropped(query = "drop"),
                   c("variant", "utm_source", "id", "ref"))
  expect_true("late" %in%
                query_param_summary(x, missing_scheme = "https")$param)
  expect_false("late" %in% query_param_summary(x)$param)
  expect_error(query_param_summary(x, params_keep = "a", params_drop = "b"),
               "not both")
})
