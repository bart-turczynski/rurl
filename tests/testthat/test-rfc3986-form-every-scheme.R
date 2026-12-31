skip_on_cran()

# RFC 3986 sections 6.2.2.1 and 6.2.2.2 name no scheme: the letter case of the
# scheme and the host, and the escapes of unreserved characters, mean the same
# under each one. The normalizing reading writes them in one form (#160), and
# `rfc-syntax` leaves them as written (#161).

rfc_forms_schemes <- c("http", "ftps", "ws", "file", "ssh", "foo")

test_that("the host is in its normal form for every scheme with an authority", {
  hosts <- c("EX%41MPLE.%74est", "a%2fB%c3%a9", "%31.2.3.4", "[2001:DB8::A]")
  normal <- c("example.test", "a%2Fb%C3%A9", "1.2.3.4", "[2001:db8::a]")
  for (scheme in rfc_forms_schemes) {
    x <- paste0(scheme, "://", hosts, "/%50")
    p <- safe_parse_urls(x, url_standard = "rfc3986")
    expect_identical(p$host, normal, info = scheme)
    expect_identical(p$is_ip_host, c(FALSE, FALSE, TRUE, TRUE), info = scheme)
    expect_identical(
      p$clean_url, paste0(scheme, "://", normal, "/P"), info = scheme
    )
    expect_identical(
      get_host(x, url_standard = "rfc3986"), normal, info = scheme
    )
  }
})

test_that("web acceptance gives a file host the same form", {
  p <- safe_parse_urls(
    c("file://1.2.3.%34/x", "FILE://EX%41mple.com/x"),
    url_standard = "rfc3986", scheme_acceptance = "web"
  )
  expect_identical(p$host, c("1.2.3.4", "example.com"))
  expect_identical(p$is_ip_host, c(TRUE, FALSE))
  expect_identical(p$domain, c(NA, "example.com"))
  expect_identical(p$clean_url, c("file://1.2.3.4/x", "file://example.com/x"))
})

test_that("the companions read the same host under every scheme", {
  for (scheme in c("ws", "file", "foo")) {
    x <- paste0(scheme, "://", c("1.2.3.%34", "EXAMPLE.test"), "/")
    expect_identical(
      get_host_type(x, url_standard = "rfc3986"), c("ipv4", "reg-name"),
      info = scheme
    )
    expect_identical(
      check_hosts(x, url_standard = "rfc3986")$host,
      c("1.2.3.4", "example.test"), info = scheme
    )
  }
})

test_that("a scheme outside the web gets the normal form and no more", {
  x <- c("ws://WWW.b%C3%BCcher.de/", "foo://A.%77ww.0x7F.1/index.html")
  p <- safe_parse_urls(
    x, url_standard = "rfc3986", host_encoding = "unicode",
    www_handling = "strip", index_page_handling = "strip"
  )
  expect_identical(p$host, c("www.b%C3%BCcher.de", "a.www.0x7f.1"))
  expect_identical(
    p$clean_url, c("ws://www.b%C3%BCcher.de/", "foo://a.www.0x7f.1/index.html")
  )
  expect_identical(p$domain, c(NA_character_, NA_character_))
  expect_identical(p$parse_status, c("ok", "ok"))
})

test_that("a URL without a host has none to write", {
  x <- c("mailto:A%42@C.d", "foo:///A", "file:///A", "FOO:A")
  p <- safe_parse_urls(x, url_standard = "rfc3986")
  expect_identical(p$host, rep(NA_character_, 4))
  expect_identical(p$path, c("AB@C.d", "/A", "/A", "A"))
})

test_that("the source form and the key keep the host as written", {
  x <- c("ws://EX%41MPLE.test/", "file://1.2.3.%34/x")
  expect_identical(serialize_url(x, url_standard = "rfc3986"), x)
  key <- get_url_key(
    c(x, "ws://example.test/"), url_key_policy(url_standard = "rfc3986")
  )
  expect_identical(anyDuplicated(key), 0L)
})

test_that("rfc-syntax leaves the scheme as written, whatever the scheme", {
  x <- c(
    "HTTP://a/", "HTTP:///a", "Https:x", "FTPS://a/", "WS://a/", "FILE:///a",
    "File://a/", "MAILTO:a@b.c", "http://a/"
  )
  written <- sub(":.*", "", x)
  p <- safe_parse_urls(x, profile = "rfc-syntax")
  expect_identical(p$scheme, written)
  expect_identical(p$clean_url, x)
  # The other settings of the case are the caller's own.
  expect_identical(
    safe_parse_urls(
      x, profile = "rfc-syntax", case_handling = "lower_host"
    )$scheme,
    .ascii_tolower(written)
  )
  expect_identical(
    safe_parse_urls(x, url_standard = "rfc3986")$scheme, .ascii_tolower(written)
  )
  web <- x[c(1, 4, 7)]
  expect_identical(
    safe_parse_urls(
      web, profile = "rfc-syntax", scheme_acceptance = "web"
    )$scheme,
    written[c(1, 4, 7)]
  )
})

test_that("rfc-syntax invents no spelling for a scheme nobody wrote", {
  p <- safe_parse_urls(
    c("H.com/p", "H.com:80/p", "//H.com/p", "HTTP://H.com:80/p"),
    profile = "rfc-syntax", scheme_acceptance = "web", scheme_policy = "infer"
  )
  # `H.com:80/p` is a scheme and a path, which "web" refuses (#163).
  expect_identical(p$scheme, c("http", NA, NA, "HTTP"))
  expect_identical(
    get_clean_url(
      c("HTTP://h.com/", "WS://h.com/"), profile = "rfc-syntax",
      protocol_handling = "https"
    ),
    c("https://h.com/", "WS://h.com/")
  )
})

# The clean URL of a web row decodes the host's needless escapes, as before:
# `HTTP://EX%41MPLE.com/` has `HTTP://EXAMPLE.com/`.
test_that("rfc-syntax leaves a host outside the web as written everywhere", {
  x <- c("ws://EX%41MPLE.%2f/", "file://1.2.3.%34/x", "foo://[2001:DB8::A]/")
  p <- safe_parse_urls(x, profile = "rfc-syntax")
  expect_identical(p$host, c("EX%41MPLE.%2f", "1.2.3.%34", "[2001:DB8::A]"))
  expect_identical(p$is_ip_host, c(FALSE, FALSE, TRUE))
  expect_identical(p$clean_url, x)
})

test_that("the default standard keeps a host outside the web as it is", {
  x <- c("ssh://EX%41MPLE.test/", "ftps://1.2.3.%34/", "WS://EX%41MPLE.test/")
  expect_identical(
    get_host(x), c("EX%41MPLE.test", "1.2.3.%34", "example.test")
  )
})
