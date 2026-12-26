# One name for the standard and for the domain list, and the whole address from
# resolve_url() (#105, step 3 of design/prd/simpler-options.md). The old names
# stay accepted, without a word, until step 4.

suffix_urls <- c(
  "https://a.user.github.io/", "https://www.example.co.uk/", "http://co.uk/",
  "http://localhost/", "http://127.0.0.1/", "mailto:a@example.com", NA
)

test_that("`tld_source` is the domain list, and `source` its old name", {
  functions <- list(
    get_domain = get_domain, get_subdomain = get_subdomain, get_tld = get_tld,
    get_parse_status = get_parse_status
  )
  for (name in names(functions)) {
    f <- functions[[name]]
    for (list in c("all", "private", "icann")) {
      expect_identical(
        f(suffix_urls, source = list), f(suffix_urls, tld_source = list),
        info = paste(name, list)
      )
    }
    expect_identical(f(suffix_urls), f(suffix_urls, tld_source = "all"))
    expect_identical(f(suffix_urls, source = NULL), f(suffix_urls))
    # A wrapper hands its own arguments on, given or not.
    wrapper <- function(u, source) f(u, source = source)
    expect_identical(wrapper(suffix_urls), f(suffix_urls))
    expect_identical(
      wrapper(suffix_urls, "icann"), f(suffix_urls, tld_source = "icann")
    )
    choices <- function(u, source = c("all", "private", "icann")) {
      f(u, source = source)
    }
    expect_identical(choices(suffix_urls), f(suffix_urls))
    expect_error(
      f(suffix_urls, tld_source = "icann", source = "icann"),
      "`source` is the old name of `tld_source`. Use `tld_source` alone.",
      fixed = TRUE, info = name
    )
    expect_error(f(suffix_urls, tld_source = "both"), "should be one of")
    expect_error(f(suffix_urls, source = "both"), "should be one of")
  }
  expect_identical(get_domain(suffix_urls[1L], tld_source = "icann"),
                   "github.io")
  # Its place in the call is the old one.
  expect_identical(get_tld(suffix_urls, "icann"),
                   get_tld(suffix_urls, tld_source = "icann"))
})

test_that("`url_standard` is the standard, and `standard` its old name", {
  x <- c("HTTP://Example.com:80/a|b", "http://example.com/%7Ea", "/a", NA)
  for (standard in c("whatwg", "rfc3986")) {
    for (form in c("source", "normalized")) {
      expect_identical(
        serialize_url(x, standard = standard, form = form),
        serialize_url(x, url_standard = standard, form = form)
      )
    }
    expect_identical(serialize_url(x, standard),
                     serialize_url(x, url_standard = standard))
    expect_identical(serialise_url(x, url_standard = standard),
                     serialize_url(x, url_standard = standard))
    expect_identical(url_key_policy(standard = standard),
                     url_key_policy(url_standard = standard))
    expect_identical(url_key_policy(standard),
                     url_key_policy(url_standard = standard))
  }
  expect_false(identical(serialize_url(x),
                         serialize_url(x, url_standard = "rfc3986")))
  expect_false(identical(url_key_policy(),
                         url_key_policy(url_standard = "rfc3986")))

  calls <- list(
    function(...) serialize_url(x, ...), function(...) serialise_url(x, ...),
    url_key_policy
  )
  for (f in calls) {
    # NULL is "whatwg" under the new name (ADR 0020 D4), an error under the old.
    expect_identical(f(url_standard = NULL), f())
    expect_error(f(standard = NULL), "`standard` must be named")
    # As a wrapper passes on its own defaults.
    expect_identical(f(url_standard = NULL, standard = NULL), f())
    # The default list of a wrapper that was written for the old name.
    expect_identical(f(standard = c("whatwg", "rfc3986")), f())
    expect_error(
      f(url_standard = "whatwg", standard = "whatwg"),
      "`standard` is the old name of `url_standard`. Use `url_standard` alone.",
      fixed = TRUE
    )
    expect_error(f(url_standard = "html"), "url_standard must be")
    expect_error(f(standard = "html"), "url_standard must be")
  }
  # An old name that is NULL, its default, counts as left out.
  expect_identical(serialize_url(x, url_standard = "rfc3986", standard = NULL),
                   serialize_url(x, url_standard = "rfc3986"))
  expect_identical(
    get_domain(suffix_urls, tld_source = "icann", source = NULL),
    get_domain(suffix_urls, tld_source = "icann")
  )
  expect_error(url_key_policy(scheme_equality = NULL),
               "`scheme_equality` must be named")
})

test_that("a wrapper may pass on the older default, or a shortened name", {
  both <- c("whatwg", "rfc3986")
  x <- "HTTP://example.com:80/%7Ea"
  wrapper <- function(x, standard = both) serialize_url(x, standard)
  expect_identical(wrapper(x), serialize_url(x))
  expect_identical(wrapper(x, "r"), serialize_url(x, url_standard = "rfc3986"))
  expect_identical(serialize_url(x, standard = both), serialize_url(x))
  expect_identical(url_key_policy(both), url_key_policy())
  expect_identical(url_key_policy("rfc"), url_key_policy("rfc3986"))
  for (wrong in list("x", "", NA, NA_character_, 1, rev(both), character())) {
    expect_error(serialize_url(x, wrong), "url_standard must be")
    expect_error(url_key_policy(standard = wrong), "url_standard must be")
  }
})
