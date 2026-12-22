# WHATWG special-scheme metadata never widens the explicit web policy.
test_that("web rejects ws and wss just as it rejects ssh", {
  x <- c("ssh://example.com", "ws://example.com", "wss://example.com/chat")
  expect_identical(safe_parse_urls(x)$parse_status, rep("ok", length(x)))
  web <- safe_parse_urls(x, scheme_acceptance = "web")
  expect_identical(web$parse_status, rep("error", length(x)))
  expect_true(all(is.na(web$clean_url)))
})

test_that("ws/wss are absent from the web allowlist", {
  # The byte-compat invariant: .SUPPORTED_SCHEMES must not grow ws/wss.
  expect_identical(
    rurl:::.SUPPORTED_SCHEMES, c("http", "https", "ftp", "ftps", "file")
  )
  expect_false("ws" %in% rurl:::.SUPPORTED_SCHEMES)
  expect_false("wss" %in% rurl:::.SUPPORTED_SCHEMES)
})

test_that("ws/wss are registered as WHATWG special schemes", {
  expect_true("ws" %in% rurl:::.WHATWG_SPECIAL_SCHEMES)
  expect_true("wss" %in% rurl:::.WHATWG_SPECIAL_SCHEMES)
  expect_true("ws" %in% rurl:::.SPECIAL_AUTHORITY_SCHEMES)
  expect_true("wss" %in% rurl:::.SPECIAL_AUTHORITY_SCHEMES)
  expect_identical(rurl:::.SCHEME_DEFAULT_PORTS[["ws"]], 80L)
  expect_identical(rurl:::.SCHEME_DEFAULT_PORTS[["wss"]], 443L)
})

test_that("scalar web admission returns NULL for ws/wss and ssh", {
  urls <- c("ssh://example.com", "ws://example.com", "wss://example.com/chat")
  for (x in urls) {
    expect_null(safe_parse_url(x, scheme_acceptance = "web"))
    expect_identical(safe_parse_url(x)$parse_status, "ok")
  }
})
