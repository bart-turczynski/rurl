test_that("get_fragment distinguishes an empty fragment from an absent one", {
  urls <- c(
    "https://example.com/#", "https://example.com/", "https://example.com/?#",
    "https://example.com/#section", "https://example.com/#",
    "https://example.com/?a=%23", "http://[::1/#", NA_character_
  )
  for (std in c("whatwg", "rfc3986")) {
    expect_identical(
      get_fragment(urls, url_standard = std),
      c("", NA, "", "section", "", NA, NA, NA),
      info = std
    )
  }
})

test_that("fragment presence follows preprocessing and scheme acceptance", {
  expect_identical(
    get_fragment("https://example.com/#\t", url_standard = "whatwg"), ""
  )
  for (std in c("whatwg", "rfc3986")) {
    expect_identical(get_fragment("foo:x#", url_standard = std), "")
    expect_identical(
      get_fragment("foo:x#", scheme_acceptance = "web", url_standard = std),
      NA_character_
    )
    expect_identical(
      get_fragment("foo:x#", scheme_acceptance = "general", url_standard = std),
      "", info = std
    )
  }
})

test_that("parse results keep NA for empty and absent components (ADR 0012)", {
  urls <- c("https://example.com/?#", "https://example.com/")
  for (std in c("whatwg", "rfc3986")) {
    rows <- safe_parse_urls(urls, url_standard = std)
    row <- safe_parse_url(urls[1L], url_standard = std)
    for (field in c("query", "fragment")) {
      expect_identical(rows[[field]], rep(NA_character_, 2L), info = std)
      expect_identical(row[[field]], NA_character_, info = std)
    }
  }
})
