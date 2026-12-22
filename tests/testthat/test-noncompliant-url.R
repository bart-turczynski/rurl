# Tests for non-compliant / non-URL input handling (RURL-muwpjsmn, D1-D8).
#
# Under explicit inference only host-shaped inputs gain an HTTP scheme.

# D1: scheme-less host-plausibility gate -------------------------------------

test_that("D1: scheme-less non-host-like input is error, not fabricated", {
  # "255" is no longer here: under the default whatwg a host that ends in a
  # number is an IPv4 address (pinned in the D2 test below).
  for (u in c("asdfghjkl", "example", "hello world", "/relative/path")) {
    expect_identical(get_parse_status(u, scheme_policy = "infer"),
                     "error", info = u)
    expect_identical(get_clean_url(u, scheme_policy = "infer"),
                     NA_character_, info = u)
    expect_identical(get_host(u, scheme_policy = "infer"),
                     NA_character_, info = u)
  }
})

test_that("D1: nonsense is consistent regardless of a space in the input", {
  # The historical inconsistency: "hello world" errored (the parser rejects the
  # space) but "asdfghjkl" fabricated a URL. Now both are error.
  expect_identical(
    get_parse_status(c("hello world", "asdfghjkl"), scheme_policy = "infer"),
    c("error", "error")
  )
})

test_that("D1: an explicit scheme is trusted (single-label host kept)", {
  # With a scheme the user asserted a URL, so we keep it (warning, not error).
  expect_identical(
    unname(get_parse_status("http://asdfghjkl/")), "warning-no-tld"
  )
  expect_identical(
    unname(get_clean_url("http://asdfghjkl/")), "http://asdfghjkl/"
  )
})

test_that("D1: host-shaped scheme-less input parses with inference", {
  expect_identical(get_clean_url("example.com", scheme_policy = "infer"),
                   "http://example.com/")
  expect_identical(get_parse_status("example.com", scheme_policy = "infer"),
                   "ok")
  expect_identical(
    get_parse_status("a.b.c.d.e", scheme_policy = "infer"),
    "warning-invalid-tld"
  )
})

# D2/D3: strict IP validation on the input token -----------------------------

# The frozen NULL profile rejected every numeric shorthand below as a coerced
# IP. The default is now whatwg (ADR 0020), whose IPv4 parser reads a host
# that ends in a number as an address -- decimal, hex and octal parts, fewer
# than four parts included -- and fails a part out of range or a fifth part
# (WHATWG URL Standard, IPv4 parser). Scheme-less rows reach it through
# `scheme_policy = "infer"`.
test_that("D2: numeric hosts follow the WHATWG IPv4 parser, scheme or not", {
  coerced <- c(
    "255" = "0.0.0.255", "12345" = "0.0.48.57",
    "http://12345/" = "0.0.48.57", "2130706433" = "127.0.0.1",
    "0x7f000001" = "127.0.0.1", "017700000001" = "127.0.0.1",
    "192.168" = "192.0.0.168", "1.1" = "1.0.0.1"
  )
  for (u in names(coerced)) {
    expect_identical(get_parse_status(u, scheme_policy = "infer"),
                     "ok", info = u)
    expect_identical(get_host(u, scheme_policy = "infer"),
                     coerced[[u]], info = u)
    expect_identical(get_clean_url(u, scheme_policy = "infer"),
                     paste0("http://", coerced[[u]], "/"), info = u)
  }
  for (u in c("256.1.1.1", "1.2.3.4.5", "999.999.999.999")) {
    expect_identical(get_parse_status(u, scheme_policy = "infer"),
                     "error", info = u)
    expect_identical(get_clean_url(u, scheme_policy = "infer"),
                     NA_character_, info = u)
  }
})

test_that("D3: leading-zero (octal) parts are read as octal (WHATWG)", {
  # "010" is octal 8 under the WHATWG IPv4 number parser.
  expect_identical(unname(get_host(c("192.168.010.1", "http://192.168.010.1/",
                                     "127.0.0.01"), scheme_policy = "infer")),
                   c("192.168.8.1", "192.168.8.1", "127.0.0.1"))
})

test_that("D2: canonical IP literals are still accepted", {
  expect_identical(get_clean_url("1.2.3.4", scheme_policy = "infer"),
                   "http://1.2.3.4/")
  expect_identical(get_parse_status("1.2.3.4", scheme_policy = "infer"),
                   "ok")
  expect_true(safe_parse_url("1.2.3.4", scheme_policy = "infer")$is_ip_host)
  expect_identical(unname(get_clean_url("http://[::1]/")), "http://[::1]/")
  expect_identical(get_parse_status("192.168.0.1", scheme_policy = "infer"),
                   "ok")
})

test_that("D3: .detect_ip_host_vec rejects zero-padded/out-of-range octets", {
  expect_true(rurl:::.detect_ip_host_vec("192.168.0.1"))
  expect_true(rurl:::.detect_ip_host_vec("0.0.0.0"))
  expect_true(rurl:::.detect_ip_host_vec("10.0.0.0"))
  expect_false(rurl:::.detect_ip_host_vec("192.168.007.1"))
  expect_false(rurl:::.detect_ip_host_vec("192.168.010.1"))
  expect_false(rurl:::.detect_ip_host_vec("256.1.1.1"))
  expect_false(rurl:::.detect_ip_host_vec("1.2.3.4.5"))
  expect_true(rurl:::.detect_ip_host_vec("[::1]"))
})

# D4: localhost allowlist -----------------------------------------------------

test_that("D4: scheme-less localhost is accepted (warning-no-tld)", {
  expect_identical(get_clean_url("localhost", scheme_policy = "infer"),
                   "http://localhost/")
  expect_identical(get_parse_status("localhost", scheme_policy = "infer"),
                   "warning-no-tld")
  expect_identical(get_host("localhost", scheme_policy = "infer"),
                   "localhost")
})

# D5: scheme-less userinfo ----------------------------------------------------

test_that("D5: scheme-less user@host keeps components, suppresses clean_url", {
  expect_identical(
    get_parse_status("user@example.com", scheme_policy = "infer"),
    "warning-userinfo"
  )
  expect_identical(get_clean_url("user@example.com", scheme_policy = "infer"),
                   NA_character_)
  expect_identical(get_host("user@example.com", scheme_policy = "infer"),
                   "example.com")
  expect_identical(get_domain("user@example.com", scheme_policy = "infer"),
                   "example.com")
  expect_identical(get_tld("user@example.com", scheme_policy = "infer"),
                   "com")
  expect_identical(get_user("user@example.com", scheme_policy = "infer"),
                   "user")
})

test_that("D5: with an explicit scheme, userinfo is dropped into a clean_url", {
  # Documented canonical-key behavior: userinfo excluded, scheme trusted.
  expect_identical(
    unname(get_clean_url("http://user@example.com")), "http://example.com/"
  )
  expect_identical(unname(get_parse_status("http://user@example.com")), "ok")
})

test_that("D5: warning-userinfo rows are non-joinable (NA key)", {
  a <- data.frame(URL = "user@example.com", x = 1L, stringsAsFactors = FALSE)
  b <- data.frame(URL = "user@example.com", y = 2L, stringsAsFactors = FALSE)
  joined <- cj_deprecated(canonical_join(
    a, b, join = "left", join_parse_status = "ok_or_warning"
  ))
  expect_true(all(is.na(joined$y)))
})

test_that("D6: user:pass@host is an opaque path under general admission", {
  x <- c("user:pass@example.com", "mailto:a@b.com")
  expect_identical(get_parse_status(x), c("ok", "ok"))
  expect_identical(get_parse_status(x, scheme_acceptance = "web"),
                   c("error", "error"))
  # RFC 3986 section 4.2 admits the reference without a base.
  expect_identical(get_host("//user:pass@example.com"), NA_character_)
  expect_identical(
    get_host("//user:pass@example.com", url_standard = "rfc3986"), "example.com"
  )
})

# D7/D8: supported scheme set -------------------------------------------------

test_that("D7: web allows only http/https/ftp/ftps/file", {
  expect_identical(
    rurl:::.SUPPORTED_SCHEMES, c("http", "https", "ftp", "ftps", "file")
  )
  expect_identical(unname(get_parse_status("http://example.com")), "ok")
  expect_identical(unname(get_parse_status("https://example.com")), "ok")
  expect_identical(unname(get_parse_status("ftp://example.com")), "ok-ftp")
  expect_identical(unname(get_parse_status("ftps://example.com")), "ok-ftp")
  expect_identical(unname(get_parse_status("file:///tmp/a.txt")), "ok")
})

test_that("D7: web rejects other hierarchical and opaque schemes", {
  for (u in c("ws://example.com", "wss://example.com/s", "ssh://git@h.com/r",
              "redis://localhost:6379/0", "gopher://example.com",
              "tel:+15551234", "data:text/plain,hi", "javascript:void(0)")) {
    expect_identical(get_parse_status(u, scheme_acceptance = "web"),
                     "error", info = u)
  }
})
