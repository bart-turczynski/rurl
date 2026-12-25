# "<" and ">" are forbidden in a WHATWG host, but the standard asks after
# "domain to ASCII", whose NFC step (UTS #46 section 4) writes either one and a
# U+0338 behind it as one character that is allowed: U+226E or U+226F (#117).
# The expected values are those of Node 26.

# The hosts are values, no names: under LC_ALL=C R writes a name that is not
# ASCII as `<U+0338>`.
joined_hosts <- matrix(ncol = 2L, byrow = TRUE, c(
  "a>\u0338b.test", "xn--ab-wjv.test",
  "a\u226fb.test", "xn--ab-wjv.test",
  "a%3E%CC%B8b.test", "xn--ab-wjv.test",
  "a%3e\u0338b.test", "xn--ab-wjv.test",
  ">\u0338", "xn--hdh",
  "<\u0338", "xn--gdh",
  "%3c%cc%b8", "xn--gdh",
  "=\u0338", "xn--1ch",
  # A mark, or a character that the mapping drops, may stand between them.
  "a>\u0316\u0338b.test", "xn--ab-1vb3123a.test",
  "a>\u00ad\u0338.com", "xn--a-pgo.com",
  "a\uff1e\u0338.com", "xn--a-pgo.com",
  "a\u3002>\u0338.com", "a.xn--hdh.com",
  # A name now, no address.
  "1.2.3.4>\u0338", "1.2.3.xn--4-pgo"
))

test_that("whatwg reads a host whose < or > the mapping joins to a character", {
  for (scheme in c("http", "https", "ftp", "ws", "file")) {
    urls <- paste0(scheme, "://", joined_hosts[, 1L], "/x")
    expected <- joined_hosts[, 2L]
    expect_identical(get_host(urls), expected, info = scheme)
    expect_identical(
      serialize_url(urls), paste0(scheme, "://", expected, "/x"), info = scheme
    )
  }
  urls <- paste0("http://", joined_hosts[, 1L], "/x")
  expect_identical(get_clean_url(urls), serialize_url(urls))
  # One host, two spellings: the same name, key and domain.
  two <- c("http://a>\u0338.com/x", "http://a\u226f.com/x")
  expect_identical(get_domain(two), rep("xn--a-pgo.com", 2L))
  expect_identical(duplicated(get_url_key(two)), c(FALSE, TRUE))
  expect_identical(
    get_host(two, host_encoding = "unicode"), rep("a\u226f.com", 2L)
  )
})

test_that("whatwg still refuses a < or > that nothing joins", {
  hosts <- c(
    "a>b", "a%3Eb", "a>b\u4e2d.test", "a<x\u0338.com", "a>.\u0338com",
    "a>\u0338>.test", "a<b>\u0338.test", "a>\u0338\uff0f.test",
    "a|\u0338.test", "\u0338>.test", "xn--a>\u0338.com", "[>\u0338]"
  )
  for (scheme in c("http", "ws", "file")) {
    urls <- paste0(scheme, "://", hosts, "/x")
    expect_identical(
      get_parse_status(urls), rep("error", length(hosts)), info = scheme
    )
  }
})

test_that("rfc3986 is as before: an escape stays, and the raw text fails", {
  # RFC 3986 section 3.2.2: `reg-name` holds escapes, and ASCII only.
  expect_identical(
    get_host(c("http://%3E%CC%B8.com/", "http://>\u0338.com/"),
             url_standard = "rfc3986"),
    c("%3E%CC%B8.com", NA)
  )
})
