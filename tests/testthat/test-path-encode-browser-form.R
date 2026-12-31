skip_on_cran()

# `path_encoding = "encode"` writes a path as the URL record holds it (WHATWG
# URL section 1.3, path percent-encode set), so an address and its escaped twin
# are one, and nothing else in ASCII changes (#153).

encoded <- function(path, ...) {
  out <- get_clean_url(
    paste0("https://h.test", path), path_encoding = "encode", ...
  )
  sub("https://h.test", "", out, fixed = TRUE)
}

test_that("encode gives raw letters and their escapes one spelling", {
  expect_identical(
    encoded(c("/\u00fcber", "/%C3%BCber", "/\U1F525", "/%F0%9F%94%A5")),
    c("/%C3%BCber", "/%C3%BCber", "/%F0%9F%94%A5", "/%F0%9F%94%A5")
  )
  # An escape stays as written, as in a browser. "decode" joins this one too.
  small <- "https://h.test/%c3%bcber"
  expect_identical(encoded("/%c3%bcber"), "/%c3%bcber")
  expect_identical(
    get_clean_url(small, path_encoding = "decode"), "https://h.test/\u00fcber"
  )
})

test_that("encode escapes the ASCII characters of the path set and no other", {
  # "#" and "?" end a path, and "\" is a "/" in an https URL.
  ascii <- setdiff(
    strsplit(rawToChar(as.raw(0x20:0x7E)), "", fixed = TRUE)[[1L]],
    c("#", "?", "\\")
  )
  set <- c(
    " " = "%20", "\"" = "%22", "<" = "%3C", ">" = "%3E", "^" = "%5E",
    "`" = "%60", "{" = "%7B", "}" = "%7D"
  )
  want <- ascii
  want[match(names(set), ascii)] <- set
  got <- encoded(paste0("/a", ascii, "z"))
  expect_identical(got, paste0("/a", want, "z"))
  expect_identical(encoded(got), got)
})

test_that("encode gives the path that the serializer writes", {
  path <- c("/\u00fc^<b>|c", "/a%2Fb%zz/%5e", "/x/../\u00e9//", "/%FC\u00fc%")
  url <- paste0("https://h.test", path)
  expect_identical(
    get_clean_url(url, path_encoding = "encode"), serialize_url(url)
  )
})

test_that("a query that stays is escaped with every path_encoding", {
  url <- "https://h.test/p?q=\u00fc^<"
  for (how in c("keep", "encode", "decode")) {
    expect_identical(
      get_clean_url(url, path_encoding = how, query_handling = "keep"),
      "https://h.test/p?q=%C3%BC^%3C", info = how
    )
  }
})
