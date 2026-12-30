# A "www." or "www2." that starts the registrable domain is no prefix (#90):
# `www.de` is a site of its own, and `de` is a public suffix. No standard has a
# rule for `www`; this one is rurl's.

own <- c(
  "www.de", "www2.com", "www.co.uk", "www.github.io", "WWW.De", "www.de.",
  "www.xn--p1ai"
)

test_that("www_handling leaves a registrable domain that starts with www", {
  url <- paste0("http://", own, "/x")
  kept <- paste0("http://", rurl:::.ascii_tolower(own), "/x")
  for (standard in c("whatwg", "rfc3986")) {
    for (www in c("strip", "keep", "if_no_subdomain")) {
      for (source in c("all", "icann", "private")) {
        expect_identical(
          get_clean_url(
            url, www_handling = www, source = source, url_standard = standard
          ),
          kept, info = paste(standard, www, source)
        )
      }
      expect_identical(
        get_clean_url(
          url, www_handling = www, subdomain_levels_to_keep = 0,
          url_standard = standard
        ),
        kept, info = paste(standard, www)
      )
    }
  }
  expect_identical(
    get_clean_url(c("http://www.de/", "http://www2.com/x"), profile = "seo"),
    c("https://www.de", "https://www2.com/x")
  )
})

test_that("a www in front of such a name is still a prefix", {
  url <- paste0(
    "http://", c("www.www.de", "www3.www2.com", "a.www.de", "www.example.de")
  )
  strip <- c("www.de", "www2.com", "a.www.de", "example.de")
  expect_identical(
    get_clean_url(url, www_handling = "strip"), paste0("http://", strip, "/")
  )
  expect_identical(
    get_clean_url(url, www_handling = "keep"),
    paste0(
      "http://",
      c("www.www.de", "www.www2.com", "www.a.www.de", "www.example.de"), "/"
    )
  )
})

test_that("a host without a known suffix is cleaned as before", {
  host <- c("www.test", "www2.shop.test", "www.localhost")
  url <- paste0("http://", host, "/")
  expect_identical(
    get_clean_url(url, www_handling = "strip"),
    c("http://test/", "http://shop.test/", "http://localhost/")
  )
})

test_that("cleaning makes no file on another machine a local one", {
  url <- c(
    "file://www.localhost/a", "file://WWW2.LocalHost/a", "file://www.h.test/a"
  )
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      get_clean_url(url, profile = "seo", url_standard = standard),
      c("file://www.localhost/a", "file://www2.localhost/a", "file://h.test/a")
    )
  }
})

test_that("a www that is all of the host, or stands before an address, stays", {
  url <- c("http://www./a", "http://www2./a", "file://www./a", "http://www../a")
  for (standard in c("whatwg", "rfc3986")) {
    for (www in c("strip", "keep", "if_no_subdomain")) {
      expect_identical(
        get_clean_url(url, www_handling = www, url_standard = standard), url,
        info = paste(standard, www)
      )
      expect_identical(
        safe_parse_urls(url, www_handling = www, url_standard = standard)$host,
        c("www.", "www2.", "www.", "www.."), info = paste(standard, www)
      )
    }
    expect_identical(
      get_clean_url("file://www./a", profile = "seo", url_standard = standard),
      "file://www./a"
    )
  }
  # `www.1.2.3.4` is a name under RFC 3986, and WHATWG refuses it.
  address <- "http://www.1.2.3.4/"
  for (www in c("strip", "keep", "if_no_subdomain")) {
    expect_identical(
      get_clean_url(address, www_handling = www, url_standard = "rfc3986"),
      address
    )
  }
})

test_that("a local file: URL gets no www. either", {
  url <- c("file://localhost/a", "file://%6cocalhost/a")
  expect_identical(
    get_clean_url(
      url, url_standard = "rfc3986", scheme_acceptance = "web",
      www_handling = "keep"
    ),
    get_clean_url(url, url_standard = "rfc3986", scheme_acceptance = "web")
  )
})

test_that("a percent-encoded Unicode suffix under rfc3986 is a suffix", {
  # %D1%80%D1%84 is the Russian top-level domain.
  url <- "http://www.%D1%80%D1%84/x"
  for (www in c("strip", "keep", "if_no_subdomain")) {
    expect_identical(
      get_clean_url(url, url_standard = "rfc3986", www_handling = www), url
    )
  }
})

test_that("a percent-encoded file: host under rfc3986 is read the same way", {
  url <- paste0(
    "file://www.", c("%6cocalhost", "%64e", "%31.2.3.4", "h.%64e"), "/a"
  )
  expect_identical(
    get_clean_url(url, url_standard = "rfc3986", profile = "seo"),
    paste0(
      "file://",
      c("www.localhost", "www.de", "www.1.2.3.4", "h.de"), "/a"
    )
  )
})
