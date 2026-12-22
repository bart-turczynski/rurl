# WHATWG URL section 4.4, ADR 0020 D4a
test_that("named WHATWG profiles fold case only in clean_url", {
  x <- c("HTTPS://ExAmple.com/MiXeD%2f%4A?Q=v#Frag", "https://example.com/AbC")
  clean <- list(
    upper = c("HTTPS://EXAMPLE.COM/MIXED%2F%4A", "HTTPS://EXAMPLE.COM/ABC"),
    lower = c("https://example.com/mixed%2f%4a", "https://example.com/abc")
  )
  standards <- list(
    list(), list(url_standard = "whatwg"), list(url_standard = NULL)
  )
  for (profile in c("whatwg", "browser", "seo", "canonical")) {
    baseline <- safe_parse_urls(x, profile = profile)
    scalar <- safe_parse_url(x[1], profile = profile)
    expect_identical(baseline$path, c("/MiXeD%2f%4A", "/AbC"))
    for (fold in names(clean)) {
      baseline$clean_url <- clean[[fold]]
      scalar$clean_url <- clean[[fold]][1]
      for (standard in standards) {
        args <- c(list(profile = profile, case_handling = fold), standard)
        many <- do.call(safe_parse_urls, c(list(x), args))
        one <- do.call(safe_parse_url, c(list(x[1]), args))
        expect_identical(many, baseline)
        expect_identical(one, scalar)
        cleaned <- do.call(get_clean_url, c(list(x), args))
        expect_identical(cleaned, clean[[fold]])
      }
    }
  }
})
