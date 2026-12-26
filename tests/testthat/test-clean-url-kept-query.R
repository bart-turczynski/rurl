# The query of a URL that the query options don't cover (#86). Under `whatwg`
# the clean URL writes it as the query state does (URL Standard section 4.4):
# with the special-query percent-encode set for the special schemes and the
# query set for the others. It kept the source spelling, so a space at the end
# of a `file:` query was lost when the clean URL was read again. The expected
# queries are Node 26.15.1's.

kept_queries <- c("a ", "a b\"\u00e9<'>", "a%20b", "a=%zz&b=c+d", "a\u200b", "")
kept_schemes <- c("file", "ftp", "ws", "wss", "foo")

test_that("a clean URL encodes a query it keeps as the serializer does", {
  url <- paste0(
    rep(kept_schemes, each = length(kept_queries)), "://h.test/p?",
    kept_queries, "#D"
  )
  clean <- get_clean_url(url)
  expect_identical(clean, sub("#D$", "", serialize_url(url)))
  expect_identical(serialize_url(clean), clean)
  expect_identical(
    get_clean_url(c(
      "file:///?a #D", "ws://h.test/p?a b\"\u00e9<'",
      "foo://h.test/p?a b\"\u00e9<'"
    )),
    c(
      "file:///?a%20", "ws://h.test/p?a%20b%22%C3%A9%3C%27",
      "foo://h.test/p?a%20b%22%C3%A9%3C'"
    )
  )
})

test_that("rfc3986 keeps such a query as it stands", {
  url <- c("ftp://h.test/p?a'b%c3%a9", "ws://h.test/p?a=b+c&d", "file:///p?a")
  expect_identical(get_clean_url(url, url_standard = "rfc3986"), url)
})

test_that("a token that the query options keep as written is encoded too", {
  # Web acceptance gives a `file:` row the query options, which write a token
  # with a stray "%" byte for byte.
  url <- c("file:///a?q=%zz #f", "file:///a?%=\u00e9'&b=1#f")
  clean <- get_clean_url(
    url, query_handling = "keep", scheme_acceptance = "web"
  )
  expect_identical(clean, c("file:///a?q=%zz%20", "file:///a?%=%C3%A9%27&b=1"))
  expect_identical(serialize_url(clean), clean)
  url <- c("http://h.test/?q=%zz'<>&b=1", "https://h.test/?%='\"")
  clean <- get_clean_url(url, query_handling = "keep")
  expect_identical(clean, serialize_url(url))
  expect_identical(
    clean, c("http://h.test/?q=%zz%27%3C%3E&b=1", "https://h.test/?%=%27%22")
  )
})
