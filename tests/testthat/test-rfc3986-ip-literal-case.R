# The letter case of an IP literal under `rfc3986` (#88). RFC 3986 section
# 3.2.2: "Although host is case-insensitive, producers and normalizers should
# use lowercase for registered names and hexadecimal addresses". It has no
# rule that drops a zero, so the digits stay.

literal <- c(
  "[ABCD::1]", "[0ABC::1]", "[V6.AB]", "[::FFFF:1.2.3.4]", "[0:0:0:0:0:0:0:A]"
)
lower <- c(
  "[abcd::1]", "[0abc::1]", "[v6.ab]", "[::ffff:1.2.3.4]", "[0:0:0:0:0:0:0:a]"
)

test_that("an IP literal has one case under every scheme and acceptance", {
  for (scheme in c("http", "https", "ftp", "ftps")) {
    url <- paste0(scheme, "://", literal, "/P")
    for (acceptance in c("general", "web")) {
      out <- safe_parse_urls(
        url, url_standard = "rfc3986", scheme_acceptance = acceptance
      )
      expect_identical(out$host, lower, info = paste(scheme, acceptance))
      expect_identical(out$clean_url, paste0(scheme, "://", lower, "/P"))
    }
  }
  for (scheme in c("ws", "foo", "file")) {
    url <- paste0(scheme, "://", literal, "/P")
    expect_identical(get_host(url, url_standard = "rfc3986"), lower)
    expect_identical(
      get_clean_url(url, url_standard = "rfc3986"),
      paste0(scheme, "://", lower, "/P")
    )
  }
})

test_that("the clean URL of a file: URL has the host that `host` has", {
  url <- c("file://H.TEST/A", "file://0X7f.1/", "file://a%2fB/x", "FILE://H/a")
  host <- c("h.test", "0x7f.1", "a%2Fb", "h")
  out <- safe_parse_urls(url, url_standard = "rfc3986")
  expect_identical(out$host, host)
  expect_identical(
    out$clean_url, paste0("file://", host, c("/A", "/", "/x", "/a"))
  )
  # No option reaches the name of a scheme that rurl does not know.
  expect_identical(
    get_clean_url("foo://H.TEST/A", url_standard = "rfc3986"), "foo://H.TEST/A"
  )
})

test_that("the host as written and the source form keep the capitals", {
  url <- paste0("http://", literal, "/")
  expect_identical(safe_parse_urls(url, profile = "rfc-syntax")$host, literal)
  expect_identical(
    serialize_url(url, standard = "rfc3986", form = "source"), url
  )
  expect_identical(
    serialize_url(url, standard = "rfc3986", form = "normalized"),
    paste0("http://", lower, "/")
  )
})

test_that("whatwg writes the address as before", {
  url <- paste0(c("http", "foo"), "://[0ABC:0::1.2.3.4]/")
  for (case in c("lower_host", "upper")) {
    expect_identical(
      safe_parse_urls(url, case_handling = case)$host, rep("[abc::102:304]", 2L)
    )
  }
})
