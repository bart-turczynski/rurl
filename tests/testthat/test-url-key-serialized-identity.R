# RUL-044 (#89): under `whatwg`, two URLs that have a scheme get one key exactly
# when `serialize_url()` writes them alike, credentials and fragment aside. The
# standard compares URLs by their serializations (WHATWG URL section 4.6).

spellings <- c(
  # The file state gives each an empty host (section 4.4).
  "file:/x", "file:x", "file:///x", "file://localhost/x", "file://///x",
  "file:\\x", "file:/\\x", "FILE:/x", "file:/y/../x",
  "file://h.test/x", "file:////x", "file:", "file:///", "file:/", "file://",
  "file:C:/x", "file:/C|/x", "file:///C:/x", "file:/x?", "file:///x?",
  "file:/x?q", "file:x?q",
  # A default port is null (section 4.4, port state).
  "ftp://h.test:21/", "ftp://h.test/", "ftp://h.test", "ftp://h.test:021/",
  "ftp://h.test:/", "ftp://h.test:80/", "ws://h.test:80/", "ws://h.test/",
  "ws://h.test:443/", "wss://h.test:443/", "wss://h.test/", "wss://h.test:80/",
  "http://h.test:80/", "http://h.test/", "http:h.test", "http:/h.test/",
  "http://h.test:443/", "https://h.test:443/", "https://h.test/",
  # No default port, and no file state.
  "ftps://h.test:990/", "ftps://h.test/", "foo://h.test:80/", "foo://h.test/",
  "foo:/x", "foo:x", "foo:///x", "foo:", "foo://", "foo:/.//x", "foo:////x"
)

test_that("one key exactly where the serialization is the same", {
  serialized <- serialize_url(spellings)
  key <- as.character(get_url_key(spellings))
  expect_false(anyNA(serialized))
  expect_identical(match(key, key), match(serialized, serialized))
})

test_that("rfc3986 drops the default ports and tells file:/x from file:///x", {
  policy <- url_key_policy(url_standard = "rfc3986")
  key <- function(url) as.character(get_url_key(url, policy))
  with_port <- c(
    "http://h.test:80/", "https://h.test:443/", "ftp://h.test:21/",
    "ws://h.test:80/", "wss://h.test:443/"
  )
  expect_identical(key(with_port), key(sub(":[0-9]+/$", "/", with_port)))
  expect_identical(
    anyDuplicated(
      key(c("file:/x", "file:///x", "file:x", "file://localhost/x"))
    ),
    0L
  )
})

test_that("the joins match these pairs", {
  left <- data.frame(url = c("file:/x", "ftp://h.test:21/", "wss://h.test/"))
  right <- data.frame(
    url = c("file:///x", "ftp://h.test/", "wss://h.test:443/")
  )
  expect_identical(nrow(url_inner_join(left, right, by = "url")), 3L)
  expect_identical(nrow(url_anti_join(left, right, by = "url")), 0L)
})
