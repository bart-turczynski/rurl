# resolve_url() gives the address a browser opens, and cleans it only for a call
# that asks for it with `output = "clean"` (#105).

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
    expect_identical(
      whole,
      resolve_url(links, page, url_standard = standard, output = "serialized")
    )
    # The result is an address of its own: nothing changes on the way back in.
    expect_identical(whole, serialize_url(whole, standard))
  }
  expect_identical(
    resolve_url("%7ea/../%7eb", "http://example.com:80/",
                url_standard = "rfc3986", form = "normalized"),
    "http://example.com/~b"
  )
})

test_that("resolve_url() still gives a clean URL to a call that asks for it", {
  page <- "https://jo:pw@example.com:8080/shop/list?sort=price"
  expect_identical(
    resolve_url(c("../a?b=1#c", "/d/index.html"), page, output = "clean"),
    c("https://example.com/a", "https://example.com/d/index.html")
  )
  expect_identical(
    resolve_url("/d/index.html?b=1", page, output = "clean", profile = "seo"),
    "https://example.com/d"
  )
})

test_that("an option that cleans is an error beside the whole address", {
  link <- "/d/index.html?b=1"
  page <- "https://example.com/"
  for (options in list(
    list(profile = "seo"), list(query_handling = "keep"),
    list(www_handling = "strip", port_handling = "keep"), list("keep")
  )) {
    # The first three names are taken by position.
    call <- c(list(link, page, "whatwg", "serialized", "source"), options)
    named <- names(options)
    expect_error(
      do.call(resolve_url, call),
      if (is.null(named)) "<unnamed>" else toString(paste0("`", named, "`")),
      fixed = TRUE
    )
  }
  expect_error(resolve_url(link, page, profile = "seo"),
               "tidy_url(resolve_url(link, page))", fixed = TRUE)
  # The call that the error advises.
  expect_identical(tidy_url(resolve_url(link, page), query = "drop"),
                   "https://example.com/d")
  expect_identical(
    get_clean_url(resolve_url(link, page), profile = "seo"),
    "https://example.com/d"
  )
})
