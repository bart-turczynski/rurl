# Tests for the shared accessor extraction path (.extract_from_urls) and the
# public return types/names it must preserve across all get_* accessors.

test_that(".extract_from_urls pulls a single field and returns unnamed", {
  urls <- c("http://example.com/p", "https://sub.example.org")
  res <- rurl:::.extract_from_urls(urls, "host", .parse_options())
  expect_type(res, "character")
  expect_equal(res, c("example.com", "sub.example.org"))
  expect_null(names(res))
})

test_that(".extract_from_urls returns null_value for unparseable URLs", {
  opts <- .parse_options()
  expect_true(is.na(rurl:::.extract_from_urls("not a url", "host", opts)))
  expect_equal(
    rurl:::.extract_from_urls("not a url", "parse_status", opts,
      null_value = "error"
    ),
    "error"
  )
})

test_that(".extract_from_urls applies null_value and transform (port path)", {
  res <- rurl:::.extract_from_urls("http://example.com:8080/", "port",
    .parse_options(),
    null_value = NA_integer_, transform = as.integer
  )
  expect_type(res, "integer")
  expect_equal(unname(res), 8080L)
})

test_that(".extract_from_urls with field=NULL hands over the parsed list", {
  res <- rurl:::.extract_from_urls("http://u:p@example.com", NULL,
    .parse_options(),
    transform = function(parsed) rurl:::.if_null(parsed$user, NA_character_)
  )
  expect_equal(unname(res), "u")
})

test_that("character accessors keep character type and are unnamed", {
  urls <- c("http://www.example.com/Path", "ftp://example.org")
  for (fn in list(
    get_scheme, get_host, get_path, get_query, get_fragment,
    get_user, get_password, get_userinfo, get_domain, get_tld,
    get_clean_url, get_parse_status
  )) {
    out <- fn(urls)
    expect_type(out, "character")
    expect_null(names(out))
    expect_length(out, 2)
  }
})

test_that("get_port returns an unnamed integer vector", {
  out <- get_port(c("http://example.com:8080", "http://example.com"))
  expect_type(out, "integer")
  expect_equal(out, c(8080L, NA_integer_))
  expect_null(names(out))
})

test_that("get_query(format='list') still returns a list", {
  out <- get_query("http://example.com/p?a=1&b=2", format = "list")
  expect_type(out, "list")
  expect_equal(out[[1]]$a, "1")
  expect_equal(out[[1]]$b, "2")
})

test_that("get_subdomain preserves string and labels return shapes", {
  expect_type(get_subdomain("http://www.blog.example.co.uk"), "character")
  labels <- get_subdomain("http://www.blog.example.co.uk", format = "labels")
  expect_type(labels, "list")
  expect_equal(labels[[1]], c("www", "blog"))
})

test_that("get_domain source variants route through the shared helper", {
  expect_equal(
    unname(get_domain("http://a.b.example.co.uk", tld_source = "all")),
    "example.co.uk"
  )
  expect_true(is.na(get_domain("http://192.168.0.1", tld_source = "icann")))
})

test_that(".if_null treats only NULL as missing", {
  expect_identical(rurl:::.if_null(NULL, "d"), "d")
  expect_identical(rurl:::.if_null(character(0), "d"), character(0))
  expect_identical(rurl:::.if_null(NA_character_, "d"), NA_character_)
  expect_identical(rurl:::.if_null("", "d"), "")
})
