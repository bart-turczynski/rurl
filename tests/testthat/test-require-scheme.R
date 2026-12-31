test_that("web policy checks the scheme independently of an RFC authority", {
  x <- c("FILE:1234", "http:8080", "tel:1234", "example.com:8080")
  v <- get_parse_verdicts(x, url_standard = "rfc3986",
                          scheme_acceptance = "web")
  expect_identical(v$layer2_policy_verdict,
                   rep(c("admitted", "rejected-scheme"), each = 2))
  p <- safe_parse_urls(x, url_standard = "rfc3986", scheme_acceptance = "web")
  # `file:` is admitted, but its path is not absolute (RFC 8089 section 2), and
  # `http:` needs a host (RFC 9110 section 4.2.1). A failed row has no parts.
  expect_identical(p$parse_status, rep("error", 4))
  expect_identical(p$path, rep(NA_character_, 4))
  expect_true(all(is.na(p$host)))
  # FTPS is not WHATWG special. A single slash starts a path, not a host.
  ftps <- safe_parse_urls("ftps:/example.com/", profile = "seo")
  expect_identical(ftps$parse_status, "error")
  v <- get_parse_verdicts("ftps:1234", scheme_acceptance = "web")
  expect_identical(v$layer2_policy_verdict, "rejected-scheme")
  expect_identical(v$layer1_syntax_verdict, "pass")
})

test_that("a named standard selects the same grammar in either cache order", {
  plain <- "rfc3986"
  decorated <- list(c(std = plain), structure(plain, label = "RFC"))
  on.exit(rurl_clear_caches())
  for (order in list(c(decorated, plain), c(plain, decorated),
                     rev(decorated))) {
    rurl_clear_caches()
    for (std in order) {
      expect_identical(get_path(c("../x", ""), url_standard = std),
                       c("../x", ""))
    }
  }
})

test_that("unresolved RFC paths never enter dot removal", {
  local_mocked_bindings(
    ._remove_dot_segments = function(path) stop("unexpected dot removal")
  )
  u <- c("../a/../b", "a/%2e%2e/c", "https://example.com/index.html")
  p <- safe_parse_urls(u, url_standard = "rfc3986",
                       index_page_handling = "strip")
  expect_identical(p$path, c("../a/../b", "a/%2E%2E/c", "/index.html"))
})

test_that("a scheme is never inferred by default", {
  x <- c("example.com", "12345", "example.com/path", "http://example.com",
         "custom:1234", "//example.com", NA_character_)
  w <- safe_parse_urls(x)
  expect_identical(w$parse_status, c(rep("error", 3), "ok", "ok",
                                    "error", "error"))
  expect_identical(w, safe_parse_urls(x, url_standard = NULL))
  expect_identical(w, safe_parse_urls(x, profile = "whatwg"))
  expect_identical(w, safe_parse_urls(x, scheme_policy = "require"))
  expect_identical(w$scheme[5], "custom")
  expect_identical(w$path[5], "1234")
  expect_true(all(is.na(w$host[-4])))
  expect_identical(get_host(x), w$host)
  expect_identical(get_scheme(x), w$scheme)
  expect_identical(get_parse_status(x), w$parse_status)
  expect_identical(get_clean_url("example.com", profile = "seo"), NA_character_)
  expect_identical(get_clean_url("example.com", profile = "browser"),
                   "http://example.com/")
  for (std in c("whatwg", "rfc3986")) {
    h <- safe_parse_urls(x[1:3], url_standard = std, scheme_policy = "infer")
    expect_identical(h$scheme, rep("http", 3))
    expect_identical(h$host[c(1, 3)], rep("example.com", 2))
    expect_identical(h$host[2], if (std == "whatwg") "0.0.48.57" else "12345")
    expect_identical(h$path[3], "/path")
    expect_true(all(is.na(serialize_url(x[1:3], url_standard = std))))
    expect_false(anyNA(get_url_key(x[1:3], url_key_policy(url_standard = std))))
  }
})

test_that("RFC references retain their path until resolution", {
  u <- c("example.com", "12345", "example.com/path", "user@example.com",
         "/p", "../x", "./a:b", "a/../p", "?q", "#f", "", "a/b:c?q#f")
  for (args in list(list(url_standard = "rfc3986"),
                    list(profile = "rfc-syntax"))) {
    x <- c(u, "//example.com/x", "foo:1234", "1:2", "a b", "%fg", NA)
    p <- do.call(safe_parse_urls, c(list(x), args))
    i <- seq_along(u)
    expect_identical(p$parse_status, c(rep("ok", length(u)),
                                      "ok-scheme-relative", "ok",
                                      rep("error", 4)))
    expect_true(all(is.na(p$scheme[i]) & is.na(p$host[i]) & is.na(p$port[i])))
    expect_identical(p$path[i], sub("[?#].*", "", u))
    expect_identical(p$query[12], "q")
    expect_identical(p$fragment[12], "f")
    expect_identical(p$clean_url[i], sub("#.*", "", u))
    expect_identical(p$host[13], "example.com")
    expect_identical(p$scheme[14], "foo")
  }
  expect_identical(get_path(u, url_standard = "rfc3986"), sub("[?#].*", "", u))
  expect_identical(safe_parse_url("", url_standard = "rfc3986")$path, "")
  expect_null(safe_parse_url(""))
  expect_true(all(is.na(serialize_url(u, url_standard = "rfc3986"))))
  expect_identical(get_parse_status(u, scheme_acceptance = "web",
                                    url_standard = "rfc3986"),
                   rep("error", length(u)))
})

test_that("web admission rejects numeric scheme payloads at the policy layer", {
  x <- c("tel:1234", "tel:+1234", "example.com:8080/", "12345")
  for (std in c("whatwg", "rfc3986")) {
    v <- get_parse_verdicts(x, url_standard = std, scheme_acceptance = "web")
    expect_identical(v$layer1_syntax_verdict, c(rep("pass", 3), "fail"))
    expect_identical(v$layer2_policy_verdict,
                     c(rep("rejected-scheme", 3), "admitted"))
    # Inference reads a host here under WHATWG alone (RUL-047).
    expect_identical(get_host(x[3], url_standard = std,
                              scheme_acceptance = "web",
                              missing_scheme = "http"),
                     if (std == "whatwg") "example.com" else NA_character_)
  }
})

test_that("RFC references normalize escapes without creating dot segments", {
  u <- c("../%7euser/%2f", "a/%2e%2E/.%2e/%2e/%2eb//", "/%41", "")
  want <- c("../~user/%2F", "a/%2E%2E/.%2E/%2E/.b//", "/A", "")
  expect_identical(get_path(u, url_standard = "rfc3986"), want)
  expect_identical(get_clean_url(u, url_standard = "rfc3986"), want)
  expect_identical(safe_parse_urls(u, profile = "rfc-syntax")$path, u)
  expect_identical(get_clean_url(u, profile = "rfc-syntax"), u)
})

test_that("the port limit applies only to actual authorities", {
  u <- "example.com:2147483648/"
  for (policy in c("require", "infer")) {
    p <- safe_parse_url(u, scheme_policy = policy, url_standard = "rfc3986")
    expect_identical(p$scheme, "example.com")
    expect_identical(p$path, "2147483648/")
    expect_true(is.na(p$port))
    d <- get_url_diagnostics(u, scheme_policy = policy,
                             url_standard = "rfc3986")
    expect_false("port-out-of-integer-range" %in% d)
  }
  x <- c(u, "127.0.0.1:2147483648/", "example.com:2147483648/%zz")
  expect_identical(get_parse_status(x, url_standard = "rfc3986",
                                    missing_scheme = "http",
                                    scheme_acceptance = "web"),
                   rep("error", length(x)))
  d <- get_url_diagnostics(x, url_standard = "rfc3986",
                           missing_scheme = "http", scheme_acceptance = "web")
  # `example.com` is a scheme there (RFC 3986 section 3.1, RUL-047), and
  # `127.0.0.1` can't be one.
  expect_identical(d, list(character(), "port-out-of-integer-range",
                           character()))
  bad <- c("1host:2147483648/", "1host:0/", "user@host:2147483648",
           "user@host:0")
  expect_identical(get_parse_status(bad, url_standard = "rfc3986",
                                    missing_scheme = "http"),
                   rep("error", length(bad)))
  expect_identical(get_url_diagnostics(bad, url_standard = "rfc3986",
                                       missing_scheme = "http"),
                   rep(list(character()), length(bad)))
})
