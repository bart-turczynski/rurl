# A `file:` path never loses the drive letter at its root (#78).
#
# "Shorten a URL's path" returns early when the path is one normalized Windows
# drive letter, and "path state" writes `C|` as `C:` when the path is empty
# (WHATWG URL section 4.4). Both ask what the path is by then, not whether the
# letter came first in the text. The expected strings are Node's
# `new URL(x).href`.

test_that("`..` can bring a drive letter to the root, where it stays", {
  # No names: R spells a non-ASCII one as `<U+2028>` in the C locale.
  rows <- matrix(ncol = 2L, byrow = TRUE, c(
    "file:/x/../C:/../p", "file:///C:/p",
    "file:/x/../C|/../p", "file:///C:/p",
    "file:///x/%2E%2e/c|/%2e./..", "file:///c:/",
    "file:///./C|/a", "file:///C:/a",
    "file:/%2e%2E\\D:\\..\\1:\\x\\..", "file:///D:/1:/",
    "file://h/x/../C:/../p", "file://h/C:/p",
    "file:/\u2028/../C:/../p", "file:///C:/p",
    # The path is not empty, or the letter is not alone: nothing is kept.
    "file:/x/C:/../p", "file:///x/p",
    "file:/x/../C:y/../p", "file:///p",
    "file:/x/C|/../C|/.", "file:///x/C|/",
    "file:////../c|/../../C:", "file:///c:/C:"
  ))
  expect_identical(serialize_url(rows[, 1L]), rows[, 2L])
  http <- c("http://h/x/../C:/../p", "http://h/./C|/a")
  expect_identical(serialize_url(http), c("http://h/p", "http://h/C|/a"))
})

test_that("the key and the joins follow the path", {
  policy <- url_key_policy("whatwg")
  expect_identical(get_url_key("file:///x/../C:/../p", policy),
                   get_url_key("file:///C:/p", policy))
  a <- data.frame(url = "file:/x/../C:/../p")
  matches <- function(url) nrow(url_inner_join(a, data.frame(url), by = "url"))
  expect_identical(matches("file:/p"), 0L)
  expect_identical(matches("file:/C:/p"), 1L)
})

test_that("a segment that is not valid UTF-8 can stand before the letter", {
  x <- "file:///\xff/../C:/../p"
  expect_identical(serialize_url(x), "file:///C:/p")
})
