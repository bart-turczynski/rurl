# A label that starts with "xn--" and holds a letter beyond ASCII is no A-label
# and has no ASCII form (UTS #46 section 4 step 4, RFC 3490 section 4.1 step 5),
# so no spelling of a host may put the prefix in front of it again (#102).
# rurl 3.1.0 gave `xn--xn--zz-8ya` for the host "xn--zz\u00fc".

label <- c("xn--zz\u00fc", "%78n--zz\u00fc", "XN--zz\u00fc", "xn--zzu\u0308")
octets <- c("xn--zz%C3%BC", "%78n--zz%C3%BC", "XN--zz%C3%BC", "xn--zzu%CC%88")
stop_octets <- c("%E3%80%82", "%EF%BC%8E", "%EF%BD%A1")

test_that("a host with such a label is refused, or stays as it is written", {
  for (encoding in c("keep", "idna", "unicode")) {
    host <- function(x, standard) {
      get_host(
        paste0("http://", x, ".test/"), url_standard = standard,
        host_encoding = encoding
      )
    }
    # WHATWG refuses the label. RFC 3986 refuses a raw letter beyond ASCII.
    for (x in list(label, octets)) {
      expect_identical(host(x, "whatwg"), rep(NA_character_, 4L))
    }
    expect_identical(host(label, "rfc3986"), rep(NA_character_, 4L))
    expect_identical(
      host(octets, "rfc3986"),
      paste0(c(rep("xn--zz%C3%BC", 3L), "xn--zzu%CC%88"), ".test")
    )
  }
})

test_that("no output holds the prefix twice", {
  part <- c(label, octets, paste0("a", stop_octets, "xn--zz%C3%BC"))
  url <- c(
    paste0("http://", part, ".test/"), paste0("http://www.", part, ".test/"),
    paste0("http://b.", part, ".co.uk/"), paste0("foo://", part, ".test/")
  )
  out <- c(
    serialize_url(url, url_standard = "rfc3986"),
    serialize_url(url, url_standard = "rfc3986", form = "normalized"),
    get_url_key(url, url_key_policy("rfc3986"))
  )
  for (standard in c("whatwg", "rfc3986")) {
    for (encoding in c("keep", "idna", "unicode")) {
      row <- safe_parse_urls(
        url, url_standard = standard, host_encoding = encoding,
        www_handling = "strip"
      )
      out <- c(out, row$clean_url, row$host, row$domain, row$tld)
    }
  }
  expect_false(any(grepl("xn--xn--", out, ignore.case = TRUE)))
})
