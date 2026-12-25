# The list form of get_query() and query_param_summary() give text, which is
# valid UTF-8 (#87). WHATWG URL section 5.1 reads a name and a value as the
# "UTF-8 decode without BOM" of the decoded bytes, with U+FFFD for each maximal
# part that is no UTF-8. The expected values are those of Node 26.15.1's
# `searchParams`. RFC 3986 has no such rule, so its triplets stay.

ill_formed <- c(
  "%84", "%E9", "a%e9b", "%C3%28", "%E2%82", "%F0%9F%98", "%FF%FE"
)
replaced <- c(
  "\ufffd", "\ufffd", "a\ufffdb", "\ufffd(", "\ufffd", "\ufffd", "\ufffd\ufffd"
)
escaped <- c("%84", "%E9", "a%E9b", "%C3(", "%E2%82", "%F0%9F%98", "%FF%FE")

test_that("the list form is valid UTF-8 with and without a query option", {
  url <- paste0("http://h.test/?a=", ill_formed, "&", ill_formed, "=1")
  want <- list(whatwg = replaced, rfc3986 = escaped)
  for (standard in names(want)) {
    text <- want[[standard]]
    for (sorted in c(FALSE, TRUE)) {
      got <- get_query(
        url, format = "list", sort_params = sorted, url_standard = standard
      )
      expect_true(all(validUTF8(unlist(lapply(got, names)))))
      expect_identical(
        vapply(got, function(x) x[["a"]], ""), text, info = standard
      )
      expect_identical(
        vapply(got, function(x) setdiff(names(x), "a"), ""), text,
        info = standard
      )
    }
  }
})

test_that("well-formed sequences, a byte-order mark and %00 are not touched", {
  url <- "http://h.test/?a=%EF%BB%BFx&b=caf%C3%A9&c=%00%E9"
  expect_identical(
    get_query(url, format = "list")[[1L]],
    list(a = "\ufeffx", b = "caf\u00e9", c = "%00\ufffd")
  )
})

test_that("query_param_summary() gives valid names and values", {
  out <- query_param_summary(paste0("http://h.test/?", ill_formed, "=%84"))
  expect_true(all(validUTF8(c(out$param, out$example_value))))
  expect_identical(out$param[1L], "\ufffd")
  expect_identical(unique(out$example_value), "\ufffd")
})

test_that("the clean URL and the string form keep the triplets", {
  url <- "http://h.test/?a=%84&%e9=1"
  expect_identical(
    get_clean_url(url, query_handling = "keep"), "http://h.test/?a=%84&%E9=1"
  )
  expect_identical(get_query(url), "a=%84&%E9=1")
  expect_identical(get_query(url, sort_params = TRUE), "a=%84&%E9=1")
})

test_that("sorting gives names that are not UTF-8 one order", {
  for (query in c("z=1&%E9=1&%84=2", "%84=2&z=1&%E9=1", "%e9=1&%84=2&%7a=1")) {
    expect_identical(
      get_query(paste0("http://h.test/?", query), sort_params = TRUE),
      "z=1&%84=2&%E9=1"
    )
  }
})
