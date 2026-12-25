# Separators in front of a host whose scheme the settings supply (#69).
#
# Under `whatwg` a reference behind a special scheme goes from the relative
# slash state to the special authority ignore slashes state, which skips every
# further `/` and `\` (WHATWG URL section 4.4). rurl did that behind a written
# scheme and in resolve_url(), but not where `scheme_relative_handling` or the
# browser profile supplies the scheme.

as_rows <- c(
  "//h.com/a%2fb", "///h.com/a%2fb", "////h.com/p", "//\\h.com/p", "/\\h.com/p",
  "\\\\h.com/p", "\\/h.com/p", "\\\\\\\\h.com\\p", "/\t\\h.com/p?a\\b#c\\d",
  " \\\\u:p@h.com:81\\x ", "///[::1]/x", "\\\\127.1", "///\u4f8b\u3002jp/x",
  "//h.com\\a\\..\\b", "//good.com\\@evil.com/", "///h.com"
)

test_that("whatwg skips every separator in front of an assumed host", {
  for (scheme in c("http", "https")) {
    got <- safe_parse_urls(as_rows, scheme_relative_handling = scheme)
    # The resolver takes the same states; the absolute URL has them behind it.
    absolute <- resolve_url(
      as_rows, paste0(scheme, "://base.test/x"), output = "serialized"
    )
    want <- safe_parse_urls(absolute)
    expect_identical(got$parse_status, rep("ok", 16L), label = scheme)
    for (column in setdiff(names(want), "original_url")) {
      expect_identical(got[[column]], want[[column]],
                       label = paste(scheme, column))
    }
  }
  expect_identical(got$host[c(1:2, 15L)], c("h.com", "h.com", "good.com"))
  # The path is the one written: a triplet keeps its hex case.
  expect_identical(got$path[1:2], c("/a%2fb", "/a%2fb"))
})

test_that("the browser profile reads the same rows", {
  got <- safe_parse_urls(as_rows, profile = "browser")
  want <- safe_parse_urls(as_rows, scheme_relative_handling = "http")
  expect_identical(got$host, want$host)
  expect_identical(got$host[15L], "good.com")
  expect_identical(got$path, want$path)
})

test_that("one separator introduces no host, and none is left out of one", {
  rows <- c("/h.com/p", "\\h.com/p", "//", "\\\\", "///", "//?q", "/\\#f")
  got <- safe_parse_urls(rows, scheme_relative_handling = "https")
  expect_identical(got$parse_status, rep("error", 7L))
})

test_that("without an assumed scheme such a row still fails under whatwg", {
  for (handling in c("keep", "error")) {
    got <- safe_parse_urls(as_rows, scheme_relative_handling = handling)
    expect_identical(got$parse_status, rep("error", 16L), label = handling)
  }
  expect_identical(
    attr(get_url_key(as_rows), "keyability"), rep("invalid-parse", 16L)
  )
})

test_that("under rfc3986 the third slash starts the path", {
  # `//` authority, which is empty, and path-abempty (RFC 3986 section 3.3).
  got <- safe_parse_urls(
    c("///h.com/p", "\\\\h.com/p"), url_standard = "rfc3986",
    scheme_relative_handling = "http"
  )
  expect_identical(got$host, c(NA_character_, NA_character_))
  expect_identical(got$path, c("/h.com/p", NA))
})
