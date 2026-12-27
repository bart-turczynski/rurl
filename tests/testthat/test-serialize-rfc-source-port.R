# RURL-zrvhcsud (standards audit finding 15, RUL-035): under
# `serialize_url(standard = "rfc3986", form = "source")` the port is written as
# the source spelled it. RFC 3986 section 5.3 recomposes the authority as
# written; dropping leading zeros or an empty port's ":" is normalization
# (section 3.2.3 lets "URI producers and normalizers" omit the ":"), which the
# source form disclaims. The parsed integer port column does not move.

test_that("rfc3986 source form keeps the port as written", {
  x <- c(
    "http://example.com:080/", "http://example.com:/", "foo://host:/",
    "http://example.com:0000/"
  )
  expect_identical(
    serialize_url(x, url_standard = "rfc3986", form = "source"), x
  )
})

test_that("rfc3986 source form keeps the port spelling in other authorities", {
  x <- c(
    "http://[::1]:080/p", "http://[::1]:/p", "http://u:p@h:00443/p?q#f",
    "foo://u@h:/p", "HTTP://Example.COM:0080/a/../%7e", "http://h:65535/"
  )
  expect_identical(
    serialize_url(x, url_standard = "rfc3986", form = "source"), x
  )
})

test_that("rfc3986 source form controls stay as written", {
  x <- c("http://example.com:8080/", "HTTP://Example.COM/a/../%7e")
  expect_identical(
    serialize_url(x, url_standard = "rfc3986", form = "source"), x
  )
})

test_that("the normalized form and whatwg still render the parsed port", {
  x <- c(
    "http://example.com:080/", "http://example.com:/", "foo://host:/",
    "http://example.com:0000/", "foo://host:0080/"
  )
  expect_identical(
    serialize_url(x, url_standard = "rfc3986", form = "normalized"),
    c(
      "http://example.com/", "http://example.com/", "foo://host/",
      "http://example.com:0/", "foo://host:80/"
    )
  )
  expect_identical(
    serialize_url(x, url_standard = "whatwg"),
    c(
      "http://example.com/", "http://example.com/", "foo://host/",
      "http://example.com:0/", "foo://host:80/"
    )
  )
})

test_that("the parsed port column stays an integer under rfc3986", {
  p <- safe_parse_urls(
    c("http://example.com:080/", "http://example.com:/", "foo://host:0080/"),
    url_standard = "rfc3986", scheme_policy = "require",
    scheme_acceptance = "general"
  )
  expect_identical(p$port, c(80L, NA_integer_, 80L))
})

# A port holding an undecodable byte is a row that does not parse. Under a UTF-8
# LC_CTYPE, the port comparison threw out of the whole call instead (#34).
test_that("an undecodable port byte loses its own row only", {
  utf8 <- hi_utf8_locale()
  skip_if(is.na(utf8), "no UTF-8 LC_CTYPE is available")
  bad <- c("https://ex.com:80\xe9/a", "foo://[::1]:\xe9/a")
  Encoding(bad) <- "UTF-8"
  x <- c("http://h:080/a", bad, "http://h/b")
  # The key's payload, then why each row has one or not.
  key_of <- function(u) {
    k <- get_url_key(u, url_key_policy("rfc3986"))
    c(as.vector(unclass(k)), attr(k, "keyability"))
  }
  good <- key_of(x[c(1L, 4L)])
  expect_false(anyNA(good))
  surfaces <- list(
    source = list(
      f = function() serialize_url(x, url_standard = "rfc3986",
                                   form = "source"),
      want = c("http://h:080/a", NA, NA, "http://h/b")
    ),
    normalized = list(
      f = function() serialize_url(x, url_standard = "rfc3986",
                                   form = "normalized"),
      want = c("http://h/a", NA, NA, "http://h/b")
    ),
    key = list(
      f = function() key_of(x),
      want = c(
        good[1L], NA, NA, good[2L],
        "ok", "invalid-parse", "invalid-parse", "ok"
      )
    )
  )
  for (loc in c(utf8, "C")) {
    for (nm in names(surfaces)) {
      expect_identical(
        hi_in_ctype(loc, surfaces[[nm]]$f()), surfaces[[nm]]$want,
        label = paste(nm, loc)
      )
    }
  }
})
