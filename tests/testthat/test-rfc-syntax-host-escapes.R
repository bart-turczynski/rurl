# RFC 3986 section 3.2.2 admits pct-encoded in reg-name. Hex folding and
# decoding unreserved octets are normalization (sections 6.2.2.1 and 6.2.2.2).
test_that("rfc-syntax keeps host triplets on both parser routes", {
  x <- c(
    "https://%61/", "https://%2f/", "foo://%61/", "https://a/",
    "https://%43%7C/", "https://n.pr%2ee.gg"
  )
  hosts <- c("%61", "%2f", "%61", "a", "%43%7C", "n.pr%2ee.gg")
  expect_identical(safe_parse_urls(x, profile = "rfc-syntax")$host, hosts)
  for (i in seq_along(x)) {
    expect_identical(safe_parse_url(x[i], profile = "rfc-syntax")$host,
                     hosts[i])
  }
  expect_identical(serialize_url(x, url_standard = "rfc3986", form = "source"),
                   x)
  expect_identical(
    serialize_url(x, url_standard = "rfc3986", form = "normalized"),
    c("https://a/", "https://%2F/", "foo://a/", "https://a/",
      "https://c%7C/", "https://n.pr.e.gg/")
  )
  key <- get_url_key(x, url_key_policy(url_standard = "rfc3986"))
  expect_false(anyNA(key[c(1, 4)]))
  expect_false(identical(key[1], key[4]))
  browser_key <- get_url_key(x, url_key_policy(url_standard = "whatwg"))
  expect_identical(browser_key[1], browser_key[4])
  expect_identical(
    safe_parse_urls(x, profile = "whatwg")$host,
    c("a", NA, "%61", "a", NA, "n.pr.e.gg")
  )
})

test_that("host escapes stay inside the authority and survive cache hits", {
  x <- c(
    "http://u:p@Ex%41.%2f%3a%40%3F%23.test:0080/a%61?x=%61#%61",
    "ftp://%7e%2D.Example:/", "ftps://%c3%a9.example:99/",
    "https://a%00%25.test/", "http://[::1]:90/%2f", "https://A.test/%61"
  )
  hosts <- c("Ex%41.%2f%3a%40%3F%23.test", "%7e%2D.Example",
             "%c3%a9.example", "a%00%25.test", "[::1]", "A.test")
  p <- safe_parse_urls(x, profile = "rfc-syntax")
  expect_identical(p$host, hosts)
  expect_identical(p$port, c(80L, NA, 99L, NA, 90L, NA))
  expect_identical(p$path[1], "/a%61")
  expect_identical(p$query[1], "x=%61")
  expect_identical(p$fragment[1], "%61")
  expect_identical(serialize_url(x, url_standard = "rfc3986", form = "source"),
                   x)
  expect_identical(
    safe_parse_urls(x, profile = "rfc-syntax", scheme_acceptance = "web")$host,
    hosts
  )
  expect_identical(
    safe_parse_url("//%61.test/", profile = "rfc-syntax")$host, "%61.test"
  )
  bad <- c("http://a%/", "https://%2/", "https://%GG/", "http://%61:x/")
  rejected <- safe_parse_urls(bad, profile = "rfc-syntax")
  expect_true(all(rejected$parse_status == "error"))
  expect_true(all(is.na(rejected$host)))
})

test_that("escaped numeric reg-names are distinct from literal IPv4", {
  x <- c("http://%31.2.3.4/", "http://1%2e2.3.4/", "http://1.2.3.4/")
  p <- safe_parse_urls(x, profile = "rfc-syntax")
  expect_identical(p$host, c("%31.2.3.4", "1%2e2.3.4", "1.2.3.4"))
  expect_identical(p$is_ip_host, c(FALSE, FALSE, TRUE))
  expect_true(all(safe_parse_urls(x, url_standard = "rfc3986")$is_ip_host))
  expect_true(all(safe_parse_urls(x, profile = "whatwg")$is_ip_host))
})

test_that("only the unmodified RFC host presentation keeps source escapes", {
  x <- c("https://%61/", "https://%2f/", "https://MiX%45d.com/")
  normalized <- c("a", "%2F", "mixed.com")
  expect_identical(safe_parse_urls(x, url_standard = "rfc3986")$host,
                   normalized)
  syntax <- function(...) safe_parse_urls(x, profile = "rfc-syntax", ...)$host
  expect_identical(syntax(case_handling = "lower_host"), normalized)
  expect_identical(syntax(host_encoding = "unicode")[1:2], c("a", "%2F"))
  expect_identical(syntax(host_encoding = "idna")[1:2], c("a", "%2F"))
  expect_identical(syntax(url_standard = "whatwg"), c("a", NA, "mixed.com"))
  expect_identical(syntax(url_standard = NULL), safe_parse_urls(x)$host)
  expect_identical(
    syntax(url_standard = "rfc3986", host_encoding = "keep"),
    c("%61", "%2f", "MiX%45d.com")
  )
  expect_identical(safe_parse_urls(x, url_standard = "rfc3986")$host,
                   normalized)
})
