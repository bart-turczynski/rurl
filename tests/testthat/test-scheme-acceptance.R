test_that("RFC DNS host display and host cleaning have separate masks", {
  x <- "ftps://blog.xn--bcher-kva.de/"
  p <- safe_parse_urls(x, url_standard = "rfc3986", host_encoding = "unicode",
                       subdomain_levels_to_keep = 0)
  expect_identical(p$host, "blog.b\u00fccher.de")
  expect_identical(p$domain, "b\u00fccher.de")
  expect_identical(p$clean_url, "ftps://blog.b\u00fccher.de/")
  expect_identical(get_subdomain(x, url_standard = "rfc3986",
                                 host_encoding = "unicode"), "blog")
  expect_identical(get_host(x, host_encoding = "unicode"),
                   "blog.xn--bcher-kva.de")
})

test_that("general WHATWG cleaning keeps non-HTTP root paths", {
  x <- c("foo:/", "foo://host/", "foo:/a/..", "https://example.com/")
  expect_identical(get_clean_url(x, trailing_slash_handling = "strip"),
                   c(x[1:2], "foo:/", "https://example.com"))
})

test_that("skipping query cleaning retains an empty query delimiter", {
  x <- c("wss://example.com/socket?", "ftp://example.com/p?#f",
         "file:///p?", "ws://example.com/p#?", "https://example.com/p?",
         "foo:/p?", NA_character_)
  expected <- c(x[1], "ftp://example.com/p?", x[3], "ws://example.com/p",
                "https://example.com/p", x[6:7])
  for (std in c("whatwg", "rfc3986")) {
    p <- safe_parse_urls(x, url_standard = std)
    expect_identical(p$clean_url, expected)
    expect_true(all(is.na(p$query)))
  }
  expect_identical(get_clean_url(x[2], scheme_acceptance = "web"),
                   "ftp://example.com/p")
})

test_that("WHATWG opaque hosts bypass IPv4 detection (URL §3.5)", {
  x <- c("ssh://127.0.0.1/", "ws://127.0.0.1/", "ssh://[::1]/")
  expect_identical(safe_parse_urls(x)$is_ip_host, c(FALSE, TRUE, TRUE))
  expect_identical(get_host_type(x), c("reg-name", "ipv4", "ipv6"))
  expect_identical(get_host_type(x, url_standard = "rfc3986"),
                   c("ipv4", "ipv4", "ipv6"))
})

test_that("RFC HTTP query handling includes hostless URLs (ADR 0012 D2)", {
  x <- c("http:/p?utm_source=x", "https:p?id=1&utm_source=x",
         "http:/p?", "foo:/p?utm_source=x", "https://example.com/p?id=1")
  expect_identical(get_clean_url(x, url_standard = "rfc3986"),
                   c("http:/p", "https:p", "http:/p", x[4],
                     "https://example.com/p"))
  p <- safe_parse_urls(x, url_standard = "rfc3986", query_handling = "filter")
  expect_identical(p$clean_url, c("http:/p", "https:p?id=1", x[3:5]))
  expect_identical(p$query[1:2], c("utm_source=x", "id=1&utm_source=x"))
  expect_identical(serialize_url(x, url_standard = "rfc3986"), x)
  expect_identical(safe_parse_url("http://?", profile = "rfc-syntax")$clean_url,
                   "http://")
  expect_identical(serialize_url("http://?", url_standard = "rfc3986"),
                   "http://?")
})

test_that("general admission protects WebSocket endpoints (ADR 0012 D2)", {
  x <- c("ws://example.com/index.html", "wss://example.com/s/",
         "ws://example.com/", "https://example.com/index.html")
  p <- safe_parse_urls(x, index_page_handling = "strip",
                       trailing_slash_handling = "strip")
  expect_identical(p$clean_url, c(x[1:3], "https://example.com"))
  expect_identical(p$path, c("/index.html", "/s/", "/", "/index.html"))
  expect_identical(get_clean_url("wss://example.com/s",
                                 trailing_slash_handling = "keep"),
                   "wss://example.com/s")
  expect_identical(get_clean_url("ws://example.com/a//index.html",
                                 path_normalization = "both",
                                 index_page_handling = "strip"),
                   "ws://example.com/a/index.html")
  ftp <- "ftp://example.com/index.html"
  expect_identical(get_clean_url(ftp, index_page_handling = "strip"), ftp)
  expect_identical(get_clean_url(ftp, index_page_handling = "strip",
                                 scheme_acceptance = "web"),
                   "ftp://example.com/")
})

# WHATWG URL §4.4 (scheme state) and RFC 3986 §3.1 admit scheme
# tokens independently of the web allowlist (ADR 0012, 4.0 amendment).
test_that("general admission is the default across the parse surface", {
  x <- c("mailto:a@b.com", "ws://h/", "foo://h/p", "data:,x")
  expect_identical(safe_parse_urls(x)$parse_status,
                   c("ok", "warning-no-tld", "ok", "ok"))
  expect_identical(get_scheme(x), c("mailto", "ws", "foo", "data"))
  expect_identical(get_scheme_class(x),
                   c("non-special", "special", "non-special", "non-special"))
  expect_identical(safe_parse_urls(x, url_standard = NULL), safe_parse_urls(x))
  for (std in c("whatwg", "rfc3986")) {
    parsed <- safe_parse_urls(x, url_standard = std)
    expect_false(any(parsed$parse_status == "error"))
    expect_identical(parsed, safe_parse_urls(
      x, url_standard = std, scheme_acceptance = "general"
    ))
    expect_identical(get_parse_status(x, url_standard = std),
                     parsed$parse_status)
    expect_identical(get_clean_url(x, url_standard = std), parsed$clean_url)
    expect_identical(serialize_url(x, url_standard = std), x)
    expect_identical(get_parse_status(x, url_standard = std,
                                      scheme_acceptance = "web"),
                     rep("error", length(x)))
  }
})

test_that("profiles retain their own admission and honor overrides", {
  x <- "mailto:a@b.com"
  for (p in c("whatwg", "rfc-syntax", "browser")) {
    expect_identical(safe_parse_url(x, profile = p)$scheme, "mailto")
    expect_null(safe_parse_url(x, profile = p, scheme_acceptance = "web"))
  }
  expect_null(safe_parse_url(x, profile = "seo"))
  expect_identical(safe_parse_url(
    x, profile = "seo", scheme_acceptance = "general"
  )$scheme, "mailto")
})

test_that("general with url_standard = NULL reads it as whatwg", {
  # ADR 0020 D4: NULL means "whatwg", so general always has a standard.
  opts <- rurl:::.parse_options(scheme_acceptance = "general",
                                url_standard = NULL)
  expect_identical(opts$url_standard, "whatwg")
  expect_identical(
    rurl:::.parse_options(scheme_acceptance = "general")$url_standard,
    "whatwg"
  )
})

test_that("general composes with either governed standard", {
  for (std in c("whatwg", "rfc3986")) {
    opts <- rurl:::.parse_options(
      scheme_acceptance = "general", url_standard = std
    )
    expect_identical(opts$scheme_acceptance, "general")
    expect_identical(opts$url_standard, std)
  }
})

test_that("web remains available with either standard", {
  expect_identical(rurl:::.parse_options()$scheme_acceptance, "general")
  expect_identical(
    rurl:::.parse_options(scheme_acceptance = "web")$scheme_acceptance, "web"
  )
  # "web" needs no url_standard and never conflicts with one.
  for (std in list(NULL, "rfc3986", "whatwg")) {
    opts <- rurl:::.parse_options(scheme_acceptance = "web", url_standard = std)
    expect_identical(opts$scheme_acceptance, "web")
  }
})

test_that("match.arg rejects a bogus scheme_acceptance", {
  expect_error(rurl:::.parse_options(scheme_acceptance = "bogus"))
})

test_that("Stage-A cache key differs when only scheme_acceptance differs", {
  opts_web <- rurl:::.parse_options(
    scheme_acceptance = "web", url_standard = "whatwg"
  )
  opts_general <- rurl:::.parse_options(
    scheme_acceptance = "general", url_standard = "whatwg"
  )
  key_web <- rurl:::.parse_cache_keys("http://x.com", opts_web)
  key_general <- rurl:::.parse_cache_keys("http://x.com", opts_general)
  expect_false(identical(key_web, key_general))
})

test_that("explicit web rejects ws under any protocol_handling", {
  for (ph in c("keep", "none", "strip", "http", "https")) {
    d <- safe_parse_urls("ws://example.com/s", protocol_handling = ph,
                         scheme_acceptance = "web")
    expect_identical(
      d$parse_status, "error",
      info = paste("protocol_handling =", ph)
    )
    expect_true(is.na(d$clean_url), info = paste("protocol_handling =", ph))
  }
})

test_that("Option B does not demote a supported scheme under strip", {
  d <- safe_parse_urls("http://example.com/p", protocol_handling = "strip")
  expect_identical(d$parse_status, "ok")
  expect_false(is.na(d$clean_url))
})

test_that("RFC 3986 reads a scheme in tel:123 under inference too", {
  # Section 3.1. "web" takes neither of these schemes, so there is no URL to
  # clean, and two numbers stay two (#163).
  url <- c("tel:123", "tel:124", "example.com:8080/a", "localhost:3000")
  clean <- function(...) {
    get_clean_url(url, url_standard = "rfc3986", scheme_policy = "infer", ...)
  }
  none <- rep(NA_character_, 4L)
  expect_identical(clean(scheme_acceptance = "web"), none)
  expect_identical(clean(profile = "seo"), none)
  expect_identical(clean(), url)
  # The same verdict as without inference: a valid URL that is not let in.
  verdict <- function(policy) {
    get_parse_verdicts(url, url_standard = "rfc3986", scheme_policy = policy,
                       scheme_acceptance = "web")
  }
  expect_identical(verdict("infer"), verdict("require"))
  diagnosed <- function(policy) {
    get_url_diagnostics(url, url_standard = "rfc3986", scheme_policy = policy,
                        scheme_acceptance = "web")
  }
  expect_identical(diagnosed("infer"), diagnosed("require"))
  # WHATWG inference still reads a host (ADR 0010).
  expect_identical(
    get_clean_url(url[3:4], scheme_policy = "infer", scheme_acceptance = "web"),
    c("http://example.com/a", "http://localhost/")
  )
})
