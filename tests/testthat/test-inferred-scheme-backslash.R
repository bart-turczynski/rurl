# A backslash in a row that inference reads behind `http://` (#71).
#
# WHATWG's authority and path states read `\` as `/` under a special scheme
# (WHATWG URL section 4.4), and the inferred scheme is one. The backslash once
# passed for userinfo: `good.com\@evil.com` named `evil.com`, in keys and joins
# too.

bare_rows <- c(
  "good.com\\@evil.com/", "h.com\\p", "h.com\\p@q.com", "h.com/a\\b",
  "h.com:80\\@q.com/", "u@h.com\\x@q.com", "127.1\\x", "[::1]\\@q.com",
  "localhost\\p", "h.com\\..\\b?c\\d#e\\f", "h.\tcom\\\t@q.com",
  "\u4f8b.jp\\@q.com"
)

test_that("an inferred scheme reads a backslash as the written one does", {
  got <- safe_parse_urls(bare_rows, scheme_policy = "infer")
  want <- safe_parse_urls(paste0("http://", bare_rows))
  same <- setdiff(
    names(want), c("original_url", "scheme", "parse_status", "clean_url")
  )
  expect_identical(got[same], want[same])
  # Bare userinfo is a warning and has no clean URL.
  expect_identical(got$clean_url[-6L], want$clean_url[-6L])
  expect_identical(
    got$host,
    c("good.com", "h.com", "h.com", "h.com", "h.com", "h.com", "127.0.0.1",
      "[::1]", "localhost", "h.com", "h.com", "xn--fsq.jp")
  )
  browser <- safe_parse_urls(bare_rows, profile = "browser")
  expect_identical(browser$host, got$host)
  expect_identical(browser$path, got$path)
})

test_that("a key names the host in front of the backslash", {
  twins <- c("good.com/@evil.com/", "h.com/p", "h.com:80/@q.com/")
  expect_identical(
    as.character(unclass(get_url_key(bare_rows[c(1L, 2L, 5L)]))),
    as.character(unclass(get_url_key(twins)))
  )
  left <- data.frame(u = "good.com\\@evil.com/")
  expect_identical(
    nrow(url_inner_join(left, data.frame(u = "evil.com/"), by = "u")), 0L
  )
  expect_identical(
    nrow(url_inner_join(left, data.frame(u = twins[1L]), by = "u")), 1L
  )
})

test_that("a separator in front leaves no bare host", {
  # The first three read as `//h` and `/h` do.
  rows <- c("\\\\h.com\\@q.com/", "/\\h.com/p", "\\a@q.com", "a\\b@q.com",
            "file\\x@q.com", "\\", "\\\\")
  got <- safe_parse_urls(rows, scheme_policy = "infer")
  expect_identical(got$parse_status, rep("error", 7L))
  expect_identical(attr(get_url_key(rows), "keyability"),
                   rep("invalid-parse", 7L))
})

test_that("a backslash stays data where no special scheme is inferred", {
  rows <- c("foo:a\\b", "a:b\\@q.com", "h.com:80\\p", "h.com?a\\@q.com")
  got <- safe_parse_urls(rows[1:2], scheme_policy = "infer")
  expect_identical(got$path, c("a\\b", "b\\@q.com"))
  # With inference off `h.com:` is a scheme that is not special.
  expect_identical(safe_parse_urls(rows[3L])$path, "80\\p")
  expect_identical(get_query(rows[4L], scheme_policy = "infer"), "a\\@q.com")
  # RFC 3986 has no raw backslash at all.
  got <- safe_parse_urls(
    bare_rows, scheme_policy = "infer", url_standard = "rfc3986"
  )
  expect_identical(got$parse_status, rep("error", length(bare_rows)))
})

test_that("the diagnostics report the backslash", {
  got <- get_url_diagnostics(
    c("good.com\\@evil.com/", "foo:a\\b"), url_standard = "whatwg",
    scheme_policy = "infer"
  )
  expect_identical(
    vapply(got, function(d) "invalid-reverse-solidus" %in% d, NA),
    c(TRUE, FALSE)
  )
})
