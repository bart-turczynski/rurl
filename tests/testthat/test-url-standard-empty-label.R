# Empty labels in a host that is not ASCII (#1). The WHATWG domain parser runs
# with beStrict false, so UTS #46 ToASCII runs with VerifyDnsLength false, and
# section 4.2 step 4 looks for empty labels only with VerifyDnsLength. The
# expected URLs are Node 26.15.1's.
#
# rurl leaves that call to punycoder, whose releases up to 1.3.0 refuse an empty
# label under every setting. `punycoder_keeps_empty_labels()`
# (helper-punycoder.R) tells the two apart, and both answers are pinned: the
# standard's, and a failed parse, never another host.

# Two vectors, not one with names: R turns a name into a symbol, which under
# LC_ALL=C cannot hold these characters.
empty_label_urls <- c(
  "http://a..b\u00fccher.example/", "http://.b\u00fccher.example/",
  "http://b\u00fccher.example../",
  # A code point that UTS #46 ignores leaves an empty label behind.
  "http://\ufeff\u3002com/", "file://\ufeff..", "http://\u200b\u3002com/",
  "file://\u200b..", "http://a.b.\u200b/", "http://a.b%E3%80%82%C2%AD/"
)
empty_label_hrefs <- c(
  "http://a..xn--bcher-kva.example/", "http://.xn--bcher-kva.example/",
  "http://xn--bcher-kva.example../",
  "http://.com/", "file://../", "http://.com/",
  "file://../", "http://a.b./", "http://a.b./"
)

test_that("whatwg keeps an empty label of a host that is not ASCII", {
  url <- empty_label_urls
  expected <- empty_label_hrefs
  if (!punycoder_keeps_empty_labels()) {
    expected[] <- NA_character_
  }
  expect_identical(serialize_url(url), expected)
  expect_identical(
    get_host(url), sub("^[a-z]+://([^/]*)/$", "\\1", expected)
  )
  expect_identical(get_parse_status(url) == "error", is.na(expected))
  expect_identical(resolve_url(url, "http://base.test/",
                               output = "clean"), expected)
})

test_that("an empty label of an ASCII host parses with every punycoder", {
  url <- c(
    "http://a..b.example/", "http://.b.example/", "http://b.example../",
    "http://a..xn--bcher-kva.example/", "file://../"
  )
  expect_identical(serialize_url(url), url)
})

test_that("rfc3986 refuses the raw spellings and keeps the escaped one", {
  # RFC 3986 section 3.2.2: a reg-name holds no raw non-ASCII, and its escapes
  # are data. punycoder has no part in either.
  expect_identical(
    get_host(empty_label_urls, url_standard = "rfc3986"),
    c(rep(NA_character_, 8L), "a.b%E3%80%82%C2%AD")
  )
})
