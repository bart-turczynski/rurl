# Under `whatwg` a raw line separator is data like any other code point (#68).
#
# The basic URL parser drops tab, LF and CR (WHATWG URL section 4.4, step 3).
# U+000B, U+000C, U+0085, U+2028 and U+2029 it keeps: the path, query, fragment
# and authority states percent-encode them. So does an opaque host, but the host
# of a special scheme that holds one fails.
# Patterns taken over from ICU stopped at them, so `http://[::1]/a<U+2028>b` was
# refused, `file:///a<U+2028>b` too, and one that ended a `file:` URL was lost.
# The expected strings are Node's `new URL(x).href`. At the end of a URL, U+000B
# and U+000C are gone before that: they are C0 controls, and step 1 trims those.

ls_marks <- list(
  vt = c("\v", "%0B"), ff = c("\f", "%0C"), nel = c("\u0085", "%C2%85"),
  ls = c("\u2028", "%E2%80%A8"), ps = c("\u2029", "%E2%80%A9")
)

# `~` stands for the mark in a URL and for its escape in what is expected.
# No names: R spells a non-ASCII one as `<U+3002>` in the C locale.
ls_rows <- matrix(ncol = 2L, byrow = TRUE, c(
  "http://[::1]/a~b", "http://[::1]/a~b",
  "http://h.com/a@1.2.3:4:5~x", "http://h.com/a@1.2.3:4:5~x",
  "http://h.com/a~b@1:2:3", "http://h.com/a~b@1:2:3",
  "http://h.com/~@1:2:3?x~c#y~d", "http://h.com/~@1:2:3?x~c#y~d",
  "http://1.2.3.4/x/~y:z", "http://1.2.3.4/x/~y:z",
  "http://h?~/x@1:2", "http://h/?~/x@1:2",
  "http://h#~/y@1:2:3", "http://h/#~/y@1:2:3",
  # The rewrites before the parser: a full-stop variant, a space in the
  # credentials.
  "http://127\u30020.0.1/a~b", "http://127.0.0.1/a~b",
  "http://a b@h/x~", "http://a%20b@h/x~",
  "http://u~v@h/", "http://u~v@h/",
  # The file state, whose drive letter is a whole segment.
  "file:///a~b", "file:///a~b",
  "file:///a~", "file:///a~",
  "file://h/~?~#~", "file://h/~?~#~",
  "file:C|~", "file:///C|~",
  "file:///C:~", "file:///C:~",
  "file:///C:/..~/..", "file:///C:/",
  "file:///a/..~", "file:///a/..~",
  # The general parser never stopped at one.
  "foo://h/a~b", "foo://h/a~b"
))

test_that("whatwg percent-encodes a raw line separator and reads on", {
  for (mark in names(ls_marks)) {
    fill <- function(x, with) enc2utf8(gsub("~", with, x, fixed = TRUE))
    url <- fill(ls_rows[, 1L], ls_marks[[mark]][1L])
    want <- fill(ls_rows[, 2L], ls_marks[[mark]][2L])
    at_end <- endsWith(ls_rows[, 1L], "~")
    if (mark %in% c("vt", "ff")) {
      trimmed <- sub("~$", "", ls_rows[, 1L][at_end])
      want[at_end] <- serialize_url(fill(trimmed, ls_marks[[mark]][1L]))
      expect_false(anyNA(want))
    }
    expect_identical(serialize_url(url), want, label = mark)
    expect_identical(
      get_parse_verdicts(url, scheme_acceptance = "general")$layer1,
      get_parse_verdicts(
        fill(ls_rows[, 2L], "x"), scheme_acceptance = "general"
      )$layer1,
      label = mark
    )
  }
})

test_that("a line separator in a host still fails", {
  for (mark in ls_marks) {
    url <- enc2utf8(paste0(
      c("http://h", "http://[::1]", "http://1.2.3.4", "file://h", "file://C|"),
      mark[1L], "/"
    ))
    expect_identical(serialize_url(url), rep(NA_character_, 5L))
  }
})

test_that("a raw line separator in the path is no end of an index page", {
  for (mark in ls_marks) {
    url <- enc2utf8(paste0("http://h.com/", c("index.html/", "a"), mark[1L],
                           c("x", "b/index.html")))
    expect_identical(
      get_clean_url(url, index_page_handling = "strip",
                    path_encoding = "encode"),
      paste0("http://h.com/", c("index.html/", "a"), mark[2L], c("x", "b/"))
    )
  }
  # At the end, where U+000B and U+000C are trimmed.
  for (mark in ls_marks[3:5]) {
    expect_identical(
      get_clean_url(enc2utf8(paste0("http://h.com/index.html/", mark[1L])),
                    index_page_handling = "strip",
                    path_encoding = "encode"),
      paste0("http://h.com/index.html/", mark[2L])
    )
  }
})

test_that("rfc3986 has no raw line separator at all", {
  for (mark in ls_marks) {
    expect_identical(
      serialize_url(enc2utf8(paste0("http://h.com/a", mark[1L], "b")),
                    url_standard = "rfc3986"),
      NA_character_
    )
  }
})

test_that("the browser fixer trims spaces at the end only", {
  expect_identical(
    safe_parse_urls("http://h.com/a \u2028", profile = "browser")$path,
    "/a%20%E2%80%A8"
  )
})
