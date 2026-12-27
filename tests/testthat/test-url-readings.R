# `url_readings()` (#55): both standards' readings of a URL side by side.

test_that("differs has one value per kind of disagreement", {
  got <- url_readings(c(
    "http://example.com/a", "HTTP://Example.com:80/a", "http://0x7f.1/",
    "http://good.com/x\\y", "http://good.com\\@evil.com/"
  ))
  expect_named(got, c(
    "url", "whatwg_url", "rfc3986_url", "whatwg_host", "rfc3986_host",
    "differs"
  ))
  expect_identical(
    got$differs, c("none", "spelling", "host", "rejected", "rejected")
  )
  expect_identical(
    got$whatwg_host,
    c("example.com", "example.com", "127.0.0.1", "good.com", "good.com")
  )
  expect_identical(
    got$rfc3986_host, c("example.com", "example.com", "0x7f.1", NA, NA)
  )
  expect_identical(got$whatwg_url[[5L]], "http://good.com/@evil.com/")
  # The other way round: RFC 3986 alone accepts it.
  expect_identical(url_readings("http://a%2Fb/")$differs, "rejected")
})

test_that("a row without any address has nothing to compare", {
  url <- c(NA, "http://a b/", "example.com/x", "//h.com/x", "")
  got <- url_readings(url)
  expect_identical(got$url, url)
  expect_true(all(is.na(got[-1L])))
})

test_that("a host that is only spelled differently is the same host", {
  got <- url_readings(c(
    "http://[0:0::1]/", "HTTP://[2001:DB8::1]/", "foo://[1:2:0:0:5:0:0:0]/",
    "http://ex%61mple.com/", "wss://ex%61mple.com/", "file://%61/p",
    "mailto:a@b", "file:///p", "file:p"
  ))
  expect_identical(
    got$differs, c(rep("spelling", 6L), "none", "none", "spelling")
  )
  # An opaque host keeps the escape, so both addresses are the same text.
  got <- url_readings(c("ftps://good%2ecom/", "foo://good%2ecom/"))
  expect_identical(got$whatwg_url, got$rfc3986_url)
  expect_identical(got$differs, c("none", "none"))
})

test_that("a host that one standard does not see is another host", {
  got <- url_readings(c("http:h.com/", "file://localhost/x", "http:///h.com/"))
  expect_identical(got$differs, rep("host", 3L))
  expect_identical(got$whatwg_host, c("h.com", NA, "h.com"))
  expect_identical(got$rfc3986_host, c(NA, "localhost", NA))
})

test_that("each reading is what the existing functions return", {
  vectors <- utils::read.csv(
    test_path("fixtures", "external-url-vectors.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8"
  )
  url <- unique(vectors$input[!is.na(vectors$input)])
  expect_gt(length(url), 300L)
  got <- url_readings(url)
  for (std in c("whatwg", "rfc3986")) {
    address <- serialize_url(url, url_standard = std)
    host <- get_host(url, url_standard = std)
    expect_identical(got[[paste0(std, "_url")]], address)
    expect_identical(
      got[[paste0(std, "_host")]], ifelse(is.na(address), NA, host)
    )
  }
  expect_identical(
    is.na(got$differs), is.na(got$whatwg_url) & is.na(got$rfc3986_url)
  )
  expect_setequal(
    got$differs, c("none", "spelling", "host", "rejected", NA)
  )
})

test_that("input is read as serialize_url() reads it", {
  empty <- url_readings(character())
  expect_identical(dim(empty), c(0L, 6L))
  expect_identical(url_readings(NULL), empty)
  want <- url_readings(c("http://a/", NA))
  expect_identical(url_readings(c(x = "http://a/", y = NA)), want)
  expect_identical(url_readings(factor(c("http://a/", NA))), want)
  expect_identical(url_readings(list(a = "http://a/", b = 1)), want)
  expect_identical(url_readings(matrix(c("http://a/", NA), 1L)), want)
  expect_identical(url_readings(c("http://a/", "http://a/"))$differs,
                   c("none", "none"))
})
