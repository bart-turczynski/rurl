# An index page is what a server sends for the directory: `/a/index.html` is a
# page of `/a/`, and `/a` is another path (RFC 3986 section 6.2.3). Stripping
# the page took the slash as well (#91).

test_that("index_page_handling = 'strip' leaves the directory", {
  path <- c(
    "/a/index.html", "/a/b/default.aspx", "/index.html", "/a/index.html/",
    "/a//index.html", "/a/", "/a", "/a/b/../index.html"
  )
  want <- c("/a/", "/a/b/", "/", "/a/", "/a//", "/a/", "/a", "/a/")
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      get_clean_url(
        paste0("http://h.test", path), index_page_handling = "strip",
        url_standard = standard
      ),
      paste0("http://h.test", want), info = standard
    )
  }
  expect_identical(
    get_clean_url(
      paste0("http://h.test", path), index_page_handling = "strip",
      trailing_slash_handling = "keep"
    ),
    paste0("http://h.test", c("/a/", "/a/b/", "/", "/a/", "/a//", "/a/", "/a/",
                              "/a/"))
  )
})

test_that("profile = 'seo' and trailing_slash_handling = 'strip' are as before", {
  url <- paste0(
    "http://h.test/", c("a/index.html", "index.html", "a//index.html", "a/")
  )
  expect_identical(
    get_clean_url(url, profile = "seo"),
    paste0("https://h.test", c("/a", "", "/a", "/a"))
  )
  expect_identical(
    get_clean_url(
      url, index_page_handling = "strip", trailing_slash_handling = "strip"
    ),
    paste0("http://h.test", c("/a", "", "/a", "/a"))
  )
})
