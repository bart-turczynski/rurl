# `ftps` is no special scheme in WHATWG, so its host is opaque (WHATWG URL
# sections 3.5 and 4.4). Web acceptance decides whether such a URL is admitted,
# never what it names (#66, #70). Expected hosts are Node's.

ftps_web <- function(url, ...) {
  safe_parse_urls(url, url_standard = "whatwg", scheme_acceptance = "web", ...)
}

test_that("web acceptance reads an ftps: host as general acceptance does", {
  url <- c(
    "ftps://0x7f.1/", "ftps://1.2.3/", "ftps://good%2ecom/",
    "ftps://GOOD.com/", "ftps://good.com%2f/", "ftps://1.2.3.4/",
    "ftps://[::1]:990/", "ftps://u:p@h.com:990/a/../b?q#f", "FTPS://a!b.com",
    "ftps://xn--bcher-kva.de/", "ftps://www.good.com/a%2e/%2e%2e/b"
  )
  host <- c(
    "0x7f.1", "1.2.3", "good%2ecom", "GOOD.com", "good.com%2f", "1.2.3.4",
    "[::1]", "h.com", "a!b.com", "xn--bcher-kva.de", "www.good.com"
  )
  web <- ftps_web(url)
  expect_identical(web$host, host)
  expect_identical(unique(web$parse_status), "ok-ftp")
  # An opaque host is no DNS name, and nothing respells it.
  expect_true(all(is.na(web$domain)))
  expect_true(all(is.na(web$tld)))
  expect_identical(web$is_ip_host, host == "[::1]")
  expect_identical(
    ftps_web(url, host_encoding = "unicode")$host, host
  )
  same <- setdiff(names(web), "clean_url")
  expect_identical(web[same], safe_parse_urls(url)[same])
  expect_identical(
    get_url_diagnostics(url, scheme_acceptance = "web"),
    lapply(get_url_diagnostics(url), setdiff,
           "transform-skipped-ineligible-scheme")
  )
  expect_identical(
    get_host_type(url, scheme_acceptance = "web"), get_host_type(url)
  )
})

test_that("the seo profile leaves an opaque ftps: host as written", {
  got <- safe_parse_urls(
    c("ftps://WWW.good.com/a/index.html", "ftps://h.com/a/"), profile = "seo"
  )
  expect_identical(got$host, c("WWW.good.com", "h.com"))
  expect_true(all(startsWith(got$clean_url, paste0("ftps://", got$host))))
})

test_that("clean_url escapes a space or control character in the path", {
  # A space left at the end would be gone when the clean URL is parsed again.
  path <- c("/a ?q", "/a\001?q", "/a /index.html", "/a b", "/a\177?q")
  want <- c("/a%20", "/a%01", "/a%20", "/a%20b", "/a%7F")
  expect_identical(
    get_clean_url(paste0("ftps://h.com", path), profile = "seo"),
    paste0("ftps://h.com", want)
  )
  expect_identical(
    get_clean_url(paste0("file://h.com", path), index_page_handling = "strip",
                  trailing_slash_handling = "strip", query_handling = "drop",
                  scheme_acceptance = "web"),
    paste0("file://h.com", want)
  )
})

test_that("web acceptance declines an ftps: URL without a host", {
  # Valid syntax, so the setting refuses it and not the standard (RUL-043).
  answer <- function(url, policy) {
    v <- get_parse_verdicts(url, scheme_acceptance = "web",
                            scheme_policy = policy)
    status <- get_parse_status(url, scheme_acceptance = "web",
                               scheme_policy = policy)
    paste(status, v$layer1_syntax_verdict, v$layer2_policy_verdict)
  }
  hostless <- c("ftps:h.com/x", "ftps:/h", "ftps:80?q", "ftps:///h.com/p",
                "ftps://", "ftps://?q", "ftps://#f", "ftps:////h")
  numeric <- c("ftps:80/x", "ftps:80", "ftps:1234567")
  expect_identical(get_parse_status(c(hostless, numeric)),
                   rep("ok", length(c(hostless, numeric))))
  expect_identical(unique(answer(c(hostless, numeric), "require")),
                   "error pass rejected-scheme")
  expect_identical(unique(answer(hostless[-3L], "infer")),
                   "error pass rejected-scheme")
  # Inference reads the digits as the port of a host named "ftps" (RUL-040).
  expect_identical(
    ftps_web(numeric[1:2], scheme_policy = "infer")$host, rep("ftps", 2L)
  )
  # An authority the standard refuses is the URL's own fault.
  expect_identical(
    unique(answer(c("ftps://u@/x", "ftps://:80/", "ftps://a b/",
                    "ftps://h.com\\x"), "require")),
    "error fail admitted"
  )
})

test_that("rfc3986 keeps the domain of an ftps: host under web acceptance", {
  got <- safe_parse_urls("ftps://www.GOOD.com/", url_standard = "rfc3986",
                         scheme_acceptance = "web")
  expect_identical(got$domain, "good.com")
})
