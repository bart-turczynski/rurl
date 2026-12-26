# A query token with a "%" that starts no triplet (#94). WHATWG percent-decode
# (URL Standard section 1.3) keeps that "%" and decodes every triplet beside it.
# The query options read such a token undecoded, so the list form gave another
# value as soon as one was set. The expected values are those of Node 26.15.1's
# `searchParams`.

stray_values <- c(
  "caf%C3%A9%", "%zz%41", "%%41", "%4%41", "100%", "%41%4", "%u0041%41"
)
stray_text <- c("caf\u00e9%", "%zzA", "%A", "%4A", "100%", "A%4", "%u0041A")

test_that("the list form decodes the same with and without a query option", {
  url <- paste0("http://h.test/?q=", stray_values, "&", stray_values, "=1")
  options <- list(
    list(), list(sort_params = TRUE), list(decode_plus = TRUE),
    list(query_handling = "filter"), list(empty_param_handling = "drop")
  )
  for (option in options) {
    got <- do.call(get_query, c(list(url, format = "list"), option))
    expect_identical(vapply(got, function(x) x[["q"]], ""), stray_text)
    expect_identical(
      vapply(got, function(x) setdiff(names(x), "q"), ""), stray_text
    )
  }
  # `%00` can't be decoded, but what stands beside it can.
  expect_identical(
    get_query("http://h.test/?q=%00%41", format = "list", sort_params = TRUE),
    get_query("http://h.test/?q=%00%41", format = "list")
  )
})

test_that("such a name is matched and sorted by its text", {
  expect_identical(
    get_query("http://h.test/?z=1&%61%=2", sort_params = TRUE), "a%=2&z=1"
  )
  expect_identical(
    get_query("http://h.test/?%75tm_x%=1&b=2", query_handling = "filter"), "b=2"
  )
})

test_that("the clean URL writes such a token as it stands", {
  expect_identical(
    get_clean_url(
      "http://h.test/?z=%41%zz&%61%=100%", query_handling = "keep",
      sort_params = TRUE
    ),
    "http://h.test/?%61%=100%&z=%41%zz"
  )
})
