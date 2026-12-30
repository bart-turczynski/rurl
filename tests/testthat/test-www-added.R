# "add" and "if_no_subdomain" put "www." only where the registrable domain stays
# the same (#143). No standard has a rule for `www`; this one is rurl's.

test_that("no www. is added where it would name another site", {
  # The rule `*.kobe.jp` makes `www.kobe.jp` a public suffix. `www.co.uk` and
  # `www.github.io` are domains of their own.
  # So does `*.mm` with `www.mm`, and `mm` itself is no suffix.
  host <- c(
    "kobe.jp", "kobe.jp.", "co.uk", "com", "github.io", "a.kobe.jp", "mm", "np"
  )
  url <- paste0("http://", host, "/a")
  for (standard in c("whatwg", "rfc3986")) {
    for (www in c("add", "keep", "if_no_subdomain")) {
      expect_identical(
        get_clean_url(url, www_handling = www, url_standard = standard), url,
        info = paste(standard, www)
      )
    }
  }
  # Without the private part of the list, `github.io` is a registrable domain.
  expect_identical(
    get_clean_url(url, www_handling = "add", source = "icann"),
    replace(url, 5L, "http://www.github.io/a")
  )
  expect_identical(
    get_clean_url(url, www_handling = "add", source = "private"), url
  )
})

test_that("other hosts still get their www.", {
  host <- c(
    "example.com", "example.co.uk", "city.kobe.jp", "b.a.kobe.jp",
    "user.github.io", "localhost", "shop.test"
  )
  url <- paste0("http://", host, "/")
  www <- paste0("http://www.", host, "/")
  expect_identical(get_clean_url(url, www_handling = "add"), www)
  expect_identical(
    get_clean_url(url, www_handling = "if_no_subdomain"),
    c(www[1:5], url[6:7])
  )
  expect_identical(
    get_clean_url("http://blog.example.com/", www_handling = "add"),
    "http://www.blog.example.com/"
  )
})
