# resolve_url() gives the address a browser opens. To clean it is a step of its
# own (#105, #106).

test_that("resolve_url() gives the whole address", {
  page <- "https://jo:pw@example.com:8080/shop/list?sort=price#top"
  links <- c("../about", "?page=2", "#end", "", "//example.org/x?y=1#z",
             "http://example.net:81/a/", "mailto:a@example.com", NA)
  expect_identical(
    resolve_url(links, page),
    c("https://jo:pw@example.com:8080/about",
      "https://jo:pw@example.com:8080/shop/list?page=2",
      "https://jo:pw@example.com:8080/shop/list?sort=price#end",
      "https://jo:pw@example.com:8080/shop/list?sort=price",
      "https://example.org/x?y=1#z", "http://example.net:81/a/",
      "mailto:a@example.com", NA)
  )
  for (standard in c("whatwg", "rfc3986")) {
    whole <- resolve_url(links, page, url_standard = standard)
    # The result is an address of its own: nothing changes on the way back in.
    expect_identical(whole, serialize_url(whole, url_standard = standard))
  }
})

test_that("the whole address gives a clean one in a second step", {
  page <- "https://jo:pw@example.com:8080/shop/list?sort=price"
  expect_identical(
    resolve_clean(c("../a?b=1#c", "/d/index.html"), page),
    c("https://example.com/a", "https://example.com/d/index.html")
  )
  expect_identical(
    resolve_clean("/d/index.html?b=1", page, profile = "seo"),
    "https://example.com/d"
  )
})

test_that("an option that cleans is an error beside the whole address", {
  link <- "/d/index.html?b=1"
  page <- "https://example.com/"
  for (options in list(
    list(profile = "seo"), list(query_handling = "keep"),
    list(www_handling = "strip"), list(port_handling = "keep")
  )) {
    expect_error(
      do.call(resolve_url, c(list(link, page), options)),
      paste0("`", names(options), "` is not an option of resolve_url()"),
      fixed = TRUE
    )
  }
  expect_error(resolve_url(link, page, "whatwg"),
               "Write the name of every option", fixed = TRUE)
  expect_error(resolve_url(link, page, profile = "seo"),
               'get_clean_url(resolve_url(link, page), profile = "seo")',
               fixed = TRUE)
  # The two calls that the error advises.
  expect_identical(tidy_url(resolve_url(link, page), query = "drop"),
                   "https://example.com/d")
  expect_identical(
    get_clean_url(resolve_url(link, page), profile = "seo"),
    "https://example.com/d"
  )
})
