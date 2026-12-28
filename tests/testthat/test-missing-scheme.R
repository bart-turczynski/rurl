# `missing_scheme` (#105): one setting for a URL without a scheme, whichever of
# the two ways it is written.

bare <- c("example.com/a", "//example.com/a")

# Every exported function that takes the option.
takers <- Filter(function(name) {
  "missing_scheme" %in% names(formals(getExportedValue("rurl", name)))
}, getNamespaceExports("rurl"))

test_that("every function that reads URLs takes it", {
  expect_setequal(setdiff(rurl:::.OLD_OPTIONS$scheme_policy$warn, takers),
                  character())
  expect_true(all(c(
    "serialize_url", "safe_parse_url", "safe_parse_urls", "tidy_url",
    "get_parse_verdicts", "get_url_diagnostics", "query_param_summary"
  ) %in% takers))
  # get_clean_url() keeps its argument list.
  expect_false("get_clean_url" %in% takers)
})

test_that("it reads both forms as URLs of that scheme", {
  for (scheme in c("http", "https")) {
    full <- paste0(scheme, "://example.com/a")
    read <- safe_parse_urls(bare, missing_scheme = scheme)
    twin <- safe_parse_urls(c(full, full))
    expect_identical(read[-1L], twin[-1L])
    expect_identical(serialize_url(bare, missing_scheme = scheme),
                     c(full, full))
    expect_identical(get_scheme(bare, missing_scheme = scheme),
                     c(scheme, scheme))
  }
})

test_that("each function answers as it does for the full URL", {
  one_url <- "safe_parse_url"
  with_input <- c("check_hosts", "check_schemes", "safe_parse_urls")
  for (name in setdiff(takers, one_url)) {
    f <- getExportedValue("rurl", name)
    x <- paste0(c("", "//"), "www.example.co.uk:8080/a?q=1#f")
    full <- rep("https://www.example.co.uk:8080/a?q=1#f", 2L)
    got <- f(x, missing_scheme = "https")
    want <- f(full)
    if (name %in% with_input) {
      got <- got[-1L]
      want <- want[-1L]
    }
    # Shown as it stands in the text.
    if (name == "query_param_summary") {
      expect_identical(got$example_url, x[c(1L, 1L)][seq_len(nrow(got))])
      got$example_url <- want$example_url <- NULL
    }
    # These two also say that the scheme isn't in the text (#139).
    if (name == "check_schemes") {
      got$reasons <- lapply(got$reasons, setdiff, "scheme-inferred")
    } else if (name == "get_url_diagnostics") {
      got <- lapply(got, setdiff, "scheme-inferred")
    }
    expect_identical(got, want, info = name)
  }
  expect_identical(
    safe_parse_url("example.com/a", missing_scheme = "https")[-1L],
    safe_parse_url("https://example.com/a")[-1L]
  )
})

test_that("http is what the two options it replaces give", {
  x <- c(bare, "localhost", "example.com:80", "//example.com:443/", "?q", "/a",
         "tel:123", "user@example.com", "\\\\h.com\\p",
         "https://example.com:443/", "mailto:a@example.com", NA)
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      safe_parse_urls(x, missing_scheme = "http", url_standard = standard),
      safe_parse_urls(x, scheme_policy = "infer",
                      scheme_relative_handling = "http",
                      url_standard = standard)
    )
  }
})

test_that("the default port is the one of the supplied scheme", {
  x <- c("example.com:80/", "example.com:443/")
  expect_identical(get_port(x, missing_scheme = "http"), c(NA, 443L))
  expect_identical(get_port(x, missing_scheme = "https"), c(80L, NA))
  # The parses are cached per scheme, so the order of the calls is no matter.
  expect_identical(get_port(x, missing_scheme = "http"), c(NA, 443L))
  expect_identical(
    serialize_url(x, missing_scheme = "https"),
    c("https://example.com:80/", "https://example.com/")
  )
})

test_that("a URL with a scheme of its own is left alone", {
  x <- c("http://example.com/", "ftp://example.com/", "mailto:a@example.com",
         "urn:isbn:1", "file:///a")
  expect_identical(serialize_url(x, missing_scheme = "https"), serialize_url(x))
  expect_identical(safe_parse_urls(x, missing_scheme = "https"),
                   safe_parse_urls(x))
})

test_that("serialize_url() writes a URL that reads as the string was read", {
  x <- c("Example.com:8080/a b?q#f", "\\\\example.com\\p", " example.com ",
         "example.com/a/../b", "[::1]/x", "0x7f.1", "?q", "a b", "")
  for (standard in c("whatwg", "rfc3986")) {
    read <- safe_parse_urls(x, missing_scheme = "https",
                            url_standard = standard)
    written <- serialize_url(x, missing_scheme = "https",
                             url_standard = standard)
    again <- safe_parse_urls(written, url_standard = standard)
    parts <- c("scheme", "host", "port", "path", "query", "fragment")
    expect_identical(again[parts], read[parts], info = standard)
  }
  expect_identical(
    serialize_url(c("Example.com/%7ea", "Example.com", "u@[::1]:80/a/../b"),
                  url_standard = "rfc3986", form = "normalized",
                  missing_scheme = "http"),
    c("http://example.com/~a", "http://example.com/", "http://u@[::1]/b")
  )
})

test_that("RFC 3986 still reads a colon behind the first name as a scheme", {
  expect_identical(
    get_scheme(c("example.com:8080/x", "tel:123", "example.com/x"),
               missing_scheme = "https", url_standard = "rfc3986"),
    c("example.com", "tel", "https")
  )
  expect_identical(
    get_host(c("example.com:8080/x", "tel:123"), missing_scheme = "https"),
    c("example.com", "tel")
  )
})

test_that("it wins over a profile", {
  for (profile in c("browser", "whatwg", "rfc-syntax", "seo")) {
    read <- safe_parse_urls(bare, missing_scheme = "https", profile = profile)
    expect_identical(read$scheme, c("https", "https"), info = profile)
  }
  # The browser profile alone says http.
  expect_identical(safe_parse_urls(bare, profile = "browser")$scheme,
                   c("http", "http"))
})

test_that("NULL leaves the older options as they were", {
  expect_warning(
    host <- get_host(bare, missing_scheme = NULL, scheme_policy = "infer"),
    class = "deprecatedWarning"
  )
  expect_identical(host, c("example.com", NA))
  expect_identical(serialize_url(bare, missing_scheme = NULL),
                   c(NA_character_, NA_character_))
})

test_that("naming it beside an option it replaces is an error", {
  value <- list(scheme_policy = "infer", scheme_relative_handling = "http")
  for (option in names(value)) {
    old <- unlist(rurl:::.OLD_OPTIONS[[option]], use.names = FALSE)
    for (name in c(old, "safe_parse_url", "safe_parse_urls", "get_clean_url")) {
      args <- c(list(bare[1L], missing_scheme = "https"), value[option])
      # get_clean_url() has no such option.
      message <- if (name == "get_clean_url") {
        "unused argument"
      } else {
        paste0("without `", option, "`")
      }
      expect_error(do.call(getExportedValue("rurl", name), args), message,
                   fixed = TRUE, info = name)
    }
  }
  # Its default value counts as named too.
  expect_error(get_host(bare, missing_scheme = "https",
                        scheme_policy = "require"), "missing_scheme")
})

test_that("a value it does not know is an error, whatever the input", {
  wrong <- list("ftp", "HTTPS", "", NA, NA_character_, c("http", "https"), TRUE,
                character())
  for (value in wrong) {
    expect_error(get_host(character(), missing_scheme = value),
                 "missing_scheme must be")
    expect_error(serialize_url(character(), missing_scheme = value),
                 "missing_scheme must be")
    expect_error(safe_parse_urls(character(), missing_scheme = value),
                 "missing_scheme must be")
  }
})
