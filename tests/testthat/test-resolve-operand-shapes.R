# What resolve_url() makes of arguments whose lengths don't fit, and of
# elements that aren't one string (#125).

test_that("resolve_url() pairs links and bases only where the lengths fit", {
  links <- c("a", "b", "c", "d", "e")
  bases <- c("http://x.test/", "http://y.test/", "http://z.test/")
  for (standard in c("whatwg", "rfc3986")) {
    expect_error(
      resolve_url(links, bases, url_standard = standard),
      "5 links and 3 base URLs", fixed = TRUE
    )
    # Six and three fit R's own rule, and are still two tables.
    expect_error(
      resolve_url(c(links, "f"), bases, url_standard = standard),
      "6 links and 3 base URLs", fixed = TRUE
    )
    expect_error(
      resolve_url(links[1:2], bases, url_standard = standard),
      "2 links and 3 base URLs", fixed = TRUE
    )
    expect_identical(resolve_url(links, bases[[1L]], url_standard = standard),
                     paste0("http://x.test/", links))
    expect_identical(resolve_url("a", bases, url_standard = standard),
                     paste0(bases, "a"))
    expect_identical(resolve_url(links[1:3], bases, url_standard = standard),
                     paste0(bases, links[1:3]))
  }
  # An empty argument gives an empty result, whatever the other holds.
  for (none in list(character(), NULL, list())) {
    expect_identical(resolve_url(none, bases), character())
    expect_identical(resolve_url(links, none), character())
  }
})

# A list with a class can keep one element in several parts, as the records of
# the vctrs package do: two parts, "host" and "path", with one string each.
local({
  registerS3method("length", "rurl_test_record",
                   function(x) length(unclass(x)[[1L]]), envir = baseenv())
  registerS3method("[[", "rurl_test_record", function(x, i) {
    structure(lapply(unclass(x), `[[`, i), class = "rurl_test_record")
  }, envir = baseenv())
})

test_that("the parts of a record are no links", {
  record <- structure(list(host = c("a", "b", "c"), path = c("d", "e", "f")),
                      class = "rurl_test_record")
  expect_length(record, 3L)
  missing <- rep(NA_character_, 3L)
  expect_identical(resolve_url(record, "http://h.example/"), missing)
  expect_identical(resolve_url("a", record), missing)
  expect_identical(resolve_url(c("a", "b", "c"), record), missing)
})

test_that("an element that isn't one string gives NA", {
  page <- "http://h.example/d/"
  odd <- list("a", NULL, NA, character(0), c("b", "c"), 5, quote(b), list("b"))
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      resolve_url(odd, page, url_standard = standard),
      c("http://h.example/d/a", rep(NA_character_, length(odd) - 1L))
    )
    expect_identical(
      resolve_url("a", list(page, NULL, NA, 5), url_standard = standard),
      c("http://h.example/d/a", NA, NA, NA)
    )
    # A page that nobody knows is no base, but a full URL needs none.
    expect_identical(
      resolve_url("http://x.test/", list(NULL), url_standard = standard),
      "http://x.test/"
    )
    expect_identical(resolve_url(1:2, page, url_standard = standard),
                     c(NA_character_, NA))
  }
  # A date with time is a list of its parts, one of which is the time zone.
  for (time in list(as.POSIXlt("2024-01-01", tz = "UTC"), Sys.time(),
                    as.Date("2024-01-01"), TRUE, 1i, raw(1))) {
    expect_identical(resolve_url(time, page), NA_character_)
    expect_identical(resolve_url("a", time), NA_character_)
    expect_identical(resolve_url(rep(time, 2L), page), c(NA_character_, NA))
  }
  expect_identical(resolve_url(I(list("a", NULL)), page),
                   c("http://h.example/d/a", NA))
  # Factors read as their labels, names are no data, and a class is no matter.
  expect_identical(resolve_url(factor(c("b", "a")), factor(page)),
                   c("http://h.example/d/b", "http://h.example/d/a"))
  expect_identical(
    resolve_url(structure(c(x = "a"), class = "glue"), c(y = page)),
    "http://h.example/d/a"
  )
  # The same elements as in the function that writes the result.
  expect_identical(is.na(resolve_url(odd, page)[-1L]),
                   is.na(serialize_url(odd)[-1L]))
})
