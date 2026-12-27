# WHATWG host parser and RFC 3986 section 3.2.2. Host cleaning may
# change the resource, so only clean_url takes it (#5, ADR 0003).
test_that("general acceptance skips host cleaning outside HTTP(S)", {
  x <- c("wss://www.example.com/", "ftp://blog.example.com/")
  for (std in c("whatwg", "rfc3986")) {
    opts <- list(url_standard = std, scheme_acceptance = "general",
                 www_handling = "strip", subdomain_levels_to_keep = 0)
    expect_identical(do.call(get_clean_url, c(list(x), opts)), x)
  }
})

test_that("host policies preserve all parsed fields and the input verdict", {
  x <- c("http://www./", "http://www.com/", "http://www.blog.example.com/",
         "http://example.com/", "http://127.0.0.1/", NA_character_)
  for (std in c("whatwg", "rfc3986")) {
    base <- safe_parse_urls(x, url_standard = std)
    fields <- setdiff(names(base), "clean_url")
    for (www in c("none", "keep", "strip", "if_no_subdomain")) {
      p <- safe_parse_urls(x, www_handling = www, subdomain_levels_to_keep = 0,
                           url_standard = std)
      expect_identical(p[fields], base[fields])
      expect_identical(get_parse_status(x, url_standard = std),
                       base$parse_status)
    }
    expect_identical(get_host(x[3], url_standard = std), "www.blog.example.com")
    expect_identical(get_clean_url(x[3], www_handling = "strip",
                                   subdomain_levels_to_keep = 0,
                                   url_standard = std), "http://example.com/")
  }
  expect_identical(get_parse_status(x[1]), "warning-invalid-tld")
  expect_identical(safe_parse_url(x[3], profile = "seo")$host,
                   "www.blog.example.com")
})
