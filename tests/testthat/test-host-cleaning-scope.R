# WHATWG host parser and RFC 3986 section 3.2.2. Host cleaning may
# change the resource, so only clean_url takes it (#5, ADR 0003).
test_that("general acceptance skips host cleaning outside HTTP(S)", {
  x <- c("wss://www.example.com/", "ftp://blog.example.com/")
  for (std in c("whatwg", "rfc3986")) {
    opts <- list(url_standard = std, scheme_acceptance = "general",
                 www_handling = "strip", subdomain_levels_to_keep = 0)
    mixed <- c(x, "https://example.com/")
    expect_identical(do.call(get_host, c(list(mixed), opts)),
                     c("www.example.com", "blog.example.com", "example.com"))
    expect_identical(do.call(get_clean_url, c(list(x), opts)), x)
    expect_error(do.call(get_host, c(list(c(x, "http://www.example.com/")),
                                     opts)), "get_clean_url")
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
      expect_identical(get_parse_status(x, www_handling = www,
                                        url_standard = std), base$parse_status)
    }
    expect_identical(get_host(x[3], url_standard = std), "www.blog.example.com")
    expect_identical(get_clean_url(x[3], www_handling = "strip",
                                   subdomain_levels_to_keep = 0,
                                   url_standard = std), "http://example.com/")
  }
  expect_identical(get_parse_status(x[1], www_handling = "strip"),
                   "warning-invalid-tld")
  expect_identical(safe_parse_url(x[3], profile = "seo")$host,
                   "www.blog.example.com")
})

test_that("each accessor checks only the component it returns", {
  apex <- "https://example.com/"
  www <- "https://www.example.com/"
  blog <- "https://blog.example.com/"
  for (std in c("whatwg", "rfc3986")) {
    expect_error(get_host(apex, www_handling = "keep", url_standard = std),
                 "get_clean_url")
    expect_error(get_host(c(NA, apex, www), www_handling = "strip",
                          url_standard = std), "get_clean_url")
    expect_error(get_host(blog, subdomain_levels_to_keep = 0,
                          url_standard = std), "get_clean_url")
    expect_identical(get_host(blog, www_handling = "if_no_subdomain",
                              subdomain_levels_to_keep = 1, url_standard = std),
                     "blog.example.com")
    expect_identical(get_host(www, www_handling = "keep",
                              subdomain_levels_to_keep = 0, url_standard = std),
                     "www.example.com")
    expect_error(get_host(www, www_handling = "strip",
                          subdomain_levels_to_keep = 0, url_standard = std),
                 "get_clean_url")
    expect_identical(get_domain(c(www, blog), www_handling = "strip",
                                subdomain_levels_to_keep = 0,
                                url_standard = std), rep("example.com", 2))
    # `www.com` is a registered domain, so nothing is removed (#90).
    expect_identical(get_domain("https://www.com/", www_handling = "strip",
                                url_standard = std), "www.com")
    expect_identical(get_domain("https://www.com/", www_handling = "strip",
                                subdomain_levels_to_keep = 0,
                                url_standard = std), "www.com")
    # `www.com` is another site, so nothing is added either (#143).
    expect_identical(get_domain("https://com/", www_handling = "keep",
                                url_standard = std), NA_character_)
    expect_identical(get_subdomain(www, www_handling = "strip",
                                   url_standard = std), NA_character_)
    expect_error(get_subdomain(www, www_handling = "strip", include_www = TRUE,
                               url_standard = std), "get_clean_url")
    expect_error(get_subdomain(blog, www_handling = "keep", format = "labels",
                               url_standard = std), "get_clean_url")
    expect_identical(get_subdomain(apex, www_handling = "keep",
                                   format = "labels", url_standard = std),
                     list(character()))
    untouched <- c(NA, "http://127.0.0.1/", "foo://www.Host/")
    expect_identical(
      get_host(untouched, www_handling = "keep", scheme_acceptance = "general",
               url_standard = std),
      c(NA, "127.0.0.1", "www.Host")
    )
  }
})
