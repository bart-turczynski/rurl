# `host-depends-on-parser` (#77): under whatwg a "\" ends the host and an "@"
# follows it before the next "/", "?" or "#", so a parser to which "\" is plain
# data reads the host behind the "@".

flagged <- function(url, ...) {
  tokens <- get_url_diagnostics(c(url, "http://x.com/"), ...)
  vapply(
    tokens[seq_along(url)], function(d) "host-depends-on-parser" %in% d, NA
  )
}

expect_flag <- function(url, value, ...) {
  expect_identical(flagged(url, ...), rep(value, length(url)))
}

test_that("an @ behind a backslash that ends the host is flagged", {
  url <- c(
    "http://good.com\\@evil.com/", "HTTPS://good.com\\@evil.com",
    "ftp://good.com\\@evil.com/", "ws://good.com\\@evil.com/",
    "http:good.com\\@evil.com/", "http:\\\\good.com\\@evil.com/",
    "http://good.com:80\\@evil.com:81/", "http://u:p@good.com\\@evil.com",
    "http://good.com\\@a@b@evil.com/", "http://good.com\\\\x\\y@evil.com/",
    "http://good.com\t\\\n@evil.com/", " http://good.com\\@evil.com/",
    "http://1.2.3.4\\@evil.com", "http://[::1]\\@evil.com",
    "http://b\u00fccher.de\\@evil.com/", "file://good.com\\@evil.com/"
  )
  expect_flag(url, TRUE)
  expect_true(all(vapply(
    get_url_diagnostics(url), function(d) "invalid-reverse-solidus" %in% d, NA
  )))
})

test_that("a scheme rurl supplies is flagged as a written one is", {
  bare <- c("good.com\\@evil.com/", "good.com:80\\@evil.com/",
            "u@good.com\\@evil.com")
  expect_flag(bare, TRUE, scheme_policy = "infer")
  expect_flag("good.com\\x@y/..", TRUE, scheme_policy = "infer")
  expect_flag(c("//good.com\\@evil.com/", "//good.com:81\\@evil.com/"), TRUE,
              scheme_relative_handling = "https")
  # No scheme, so no URL and no host.
  expect_flag(c(bare[[1L]], "//good.com\\@evil.com/"), FALSE)
})

test_that("a backslash that leaves the host alone is not flagged", {
  expect_flag(c(
    "http://good.com/x\\y", "http://good.com\\x", "http://good.com/\\@x",
    "http://good.com%5C@evil.com/", "http://good.com\\/@evil.com",
    "http://good.com\\?@evil.com", "http://good.com\\#@evil.com",
    "http://good.com?\\@evil.com", "http://good.com#\\@evil.com",
    "http://\\@evil.com/", "http:\\\\u@good.com/", "http://u@good.com/",
    # A `file:` path and an opaque path have no host in front of the "\".
    "file:///p\\@q", "file:\\p\\@q", "file://C:\\@q", "foo://good.com\\@q",
    "foo:good.com\\@q", "http://good com\\@evil.com/", NA
  ), FALSE)
  # RFC 3986 has no raw backslash at all.
  expect_flag("http://good.com\\@evil.com/", FALSE, url_standard = "rfc3986")
})
