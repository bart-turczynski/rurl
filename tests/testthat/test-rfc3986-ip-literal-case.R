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

test_that("the clean URL of the general route has a name in its normal form", {
  # RFC 3986 sections 6.2.2.1 and 6.2.2.2, which name no scheme (#160).
  url <- c("file://H.TEST/A", "file://a%2fB/x", "foo://H.TEST/A")
  expect_identical(
    get_clean_url(url, url_standard = "rfc3986"),
    c("file://h.test/A", "file://a%2Fb/x", "foo://h.test/A")
  )
  # Decoded, the first is the address 8.8.8.8, as it is under http. U+017F in
  # capitals is "S", so the second would name this machine: `host_encoding`
  # never reaches it.
  url <- c("file://8%2E8.8.8/", "file://localho%C5%BFt/a")
  clean <- function(encoding, case) {
    get_clean_url(
      url, profile = "rfc-syntax", host_encoding = encoding,
      case_handling = case
    )
  }
  for (encoding in c("keep", "idna", "unicode")) {
    for (case in c("keep", "upper")) {
      expect_identical(.ascii_tolower(clean(encoding, case)),
                       .ascii_tolower(url))
    }
    expect_identical(
      clean(encoding, "lower_host"), c("file://8.8.8.8/", url[2])
    )
  }
})

test_that("the host as written and the source form keep the capitals", {
  url <- paste0("http://", literal, "/")
  expect_identical(safe_parse_urls(url, profile = "rfc-syntax")$host, literal)
  expect_identical(
    serialize_url(url, url_standard = "rfc3986", form = "source"), url
  )
  expect_identical(
    serialize_url(url, url_standard = "rfc3986", form = "normalized"),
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
