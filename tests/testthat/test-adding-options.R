# The value "add" of `www_handling` and `trailing_slash_handling` (#105). It was
# called "keep", which still works, although it never meant "leave as it is".

add_urls <- c(
  "http://example.com/a", "http://www.example.com/a/",
  "http://www2.example.com", "https://a.example.com/b/index.html",
  "http://127.0.0.1/a", "ftp://h.test/a", "mailto:a@example.com", NA
)

test_that("\"add\" adds what is missing, as \"keep\" does", {
  expect_identical(
    get_clean_url(add_urls[1:3], www_handling = "add"),
    c("http://www.example.com/a", "http://www.example.com/a/",
      "http://www.example.com/")
  )
  expect_identical(
    get_clean_url(add_urls[1:2], trailing_slash_handling = "add"),
    c("http://example.com/a/", "http://www.example.com/a/")
  )
  for (profile in list(NULL, "seo", "whatwg", "rfc-syntax")) {
    for (option in c("www_handling", "trailing_slash_handling")) {
      new <- list(add_urls, profile = profile)
      old <- c(new, stats::setNames(list("keep"), option))
      new <- c(new, stats::setNames(list("add"), option))
      info <- paste(option, profile)
      expect_no_message(expect_no_warning(
        clean <- do.call(get_clean_url, old)
      ))
      expect_identical(do.call(get_clean_url, new), clean, info = info)
      expect_identical(do.call(safe_parse_urls, new)$clean_url, clean,
                       info = info)
      expect_identical(do.call(safe_parse_urls, new),
                       do.call(safe_parse_urls, old), info = info)
      one <- function(args) {
        args[[1L]] <- add_urls[[1L]]
        do.call(safe_parse_url, args)
      }
      expect_identical(one(new), one(old), info = info)
    }
  }
})

test_that("an error names \"add\", and an old default list still works", {
  # match.arg() names the values an option has.
  for (f in list(get_clean_url, safe_parse_url, safe_parse_urls)) {
    for (option in c("www_handling", "trailing_slash_handling")) {
      bad <- stats::setNames(list("always"), option)
      message <- tryCatch(
        do.call(f, c(list(add_urls[[1L]]), bad)), error = conditionMessage
      )
      expect_match(message, "add", fixed = TRUE)
      expect_no_match(message, "keep", fixed = TRUE)
    }
  }
  # The argument list of 3.1.0, as a wrapper passes its own default on.
  wrapper <- function(url, www_handling = c("none", "strip", "keep",
                                            "if_no_subdomain"),
                      trailing_slash_handling = c("none", "keep", "strip")) {
    safe_parse_urls(url, www_handling = www_handling,
                    trailing_slash_handling = trailing_slash_handling)
  }
  expect_identical(wrapper(add_urls), safe_parse_urls(add_urls))
  expect_identical(wrapper(add_urls, "keep"),
                   safe_parse_urls(add_urls, www_handling = "add"))

  # get_path() has a list of its own. There the option changes nothing.
  for (word in list("add", "keep", "k", c("none", "keep", "strip"))) {
    expect_identical(
      get_path(add_urls, trailing_slash_handling = word), get_path(add_urls)
    )
  }
  expect_error(get_path(add_urls, trailing_slash_handling = "always"), "add")
})

test_that("url_profile() gives back the word that the call used", {
  for (word in c("add", "keep")) {
    set <- url_profile(
      "seo", www_handling = word, trailing_slash_handling = word
    )
    expect_identical(set$www_handling, word)
    expect_identical(set$trailing_slash_handling, word)
    expect_true(set$customized)
    # The result is a set of options that get_clean_url() takes.
    args <- set[c("www_handling", "trailing_slash_handling")]
    expect_identical(
      do.call(get_clean_url, c(list(add_urls, profile = "seo"), args)),
      get_clean_url(add_urls, profile = "seo", www_handling = "add",
                    trailing_slash_handling = "add")
    )
  }
  expect_error(url_profile("seo", www_handling = "always"), "add")
})
