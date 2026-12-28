skip_on_cran()

# A parameter, an address or a column may be called "NA". That text is not a
# missing value. Each call here runs twice, with "NA" and with another text that
# sorts alike, beside an accented text and missing values. Apart from the name,
# the results have to be the same.

other_text <- function(x) {
  rename <- function(text) gsub("\\bNA\\b", "NB", text)
  if (is.list(x)) {
    x[] <- lapply(x, other_text)
  } else if (is.character(x)) {
    x[] <- rename(x)
  }
  if (!is.null(names(x))) {
    attr(x, "names") <- rename(names(x))
  }
  x
}

expect_same_for_any_text <- function(call, info) {
  expect_identical(other_text(call("NA")), other_text(call("NB")), info = info)
}

# Every order of a text, a missing value and an accented text, and each two.
orders_of <- function(text) {
  three <- c(text, NA, "\u00e9")
  at <- list(
    1:3, c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), 3:1,
    c(1, 3), c(3, 1), c(2, 3), c(1, 2)
  )
  lapply(at, function(i) three[i])
}

test_that("a parameter called \"NA\" is listed beside an accented one", {
  urls <- c(
    "https://example.test/?NA=1&%C3%A9=2", "https://example.test/?%C3%A9=NA&NA"
  )
  lists <- get_query(urls, format = "list")
  # Not list("\u00e9" = ), which R under LC_ALL=C names "<U+00E9>".
  expect_identical(
    lists[[1L]], stats::setNames(list("1", "2"), c("NA", "\u00e9"))
  )
  expect_named(lists[[2L]], c("\u00e9", "NA"))

  by_name <- query_param_summary(urls)
  expect_identical(by_name$param, c("NA", "\u00e9"))
  expect_identical(by_name$n, c(2L, 2L))
  by_value <- query_param_summary(c(urls, urls), level = "value")
  expect_identical(by_value$param, c("NA", "\u00e9", "\u00e9", "NA"))
  expect_identical(by_value$value, c("1", "2", "NA", ""))
  expect_identical(by_value$n, rep(2L, 4L))
})

test_that("a query of any parameter names gives the same", {
  query <- function(name) {
    paste0("https://example.test/a?", c(
      paste0(name, "=1&%C3%A9=2&", name, "=3"), paste0("%C3%A9&b=", name),
      paste0("b=1&", name, "=%C3%A9"), "%C3%A9=1", name
    ))
  }
  calls <- list(
    list = function(x) get_query(x, format = "list"),
    string = function(x) get_query(x, sort_params = TRUE),
    kept = function(x) {
      get_clean_url(
        x, query_handling = "allow", params_keep = c("NA", "NB", "\u00e9")
      )
    },
    summary = query_param_summary,
    values = function(x) query_param_summary(x, level = "value"),
    tidy = function(x) {
      list(
        suppressMessages(tidy_url(x)),
        conditionMessage(tryCatch(tidy_url(x), message = identity))
      )
    }
  )
  for (what in names(calls)) {
    expect_same_for_any_text(function(name) calls[[what]](query(name)), what)
  }
})

test_that("a missing address and the address \"NA\" keep their own results", {
  x <- c("NA", NA, "\u00e9")
  expect_identical(get_path(x, url_standard = "rfc3986"), c("NA", NA, NA))
  expect_identical(
    get_parse_status(x, url_standard = "rfc3986"), c("ok", "error", "error")
  )
  expect_identical(
    get_parse_status(x[c(2, 1, 3)], url_standard = "rfc3986"),
    c("error", "ok", "error")
  )

  by_url <- list(
    safe_parse_urls, get_clean_url, get_path, get_host, get_host_type,
    get_parse_status, get_parse_verdicts, get_url_diagnostics, check_hosts,
    check_schemes, serialize_url,
    function(x, url_standard) {
      as.character(get_url_key(x, url_key_policy(url_standard)))
    },
    function(x, url_standard) format_url(x),
    function(x, url_standard) url_readings(x),
    function(x, url_standard) {
      resolve_url(x, "http://h.test/a/b", url_standard = url_standard)
    },
    function(x, url_standard) {
      resolve_url("c", x, url_standard = url_standard)
    }
  )
  for (standard in c("whatwg", "rfc3986")) {
    for (i in seq_along(by_url)) {
      expect_same_for_any_text(
        function(text) {
          lapply(orders_of(text), by_url[[i]], url_standard = standard)
        },
        paste(standard, i)
      )
    }
  }
})

test_that("a join renames only the columns that both tables have", {
  tables <- function(name, y_names) {
    x <- data.frame(u = "http://a.test/", v = 1L)
    y <- data.frame(u = "http://a.test/", w = 2L, z = 3L)
    names(x) <- c("u", name)
    names(y) <- c("u", y_names)
    names(url_inner_join(x, y, by = "u"))
  }
  expect_identical(
    tables("NA", c(NA, "\u00e9")), c("u.x", "NA", "u.y", NA, "\u00e9")
  )
  expect_identical(
    tables(NA, c("NA", "\u00e9")), c("u.x", NA, "u.y", "NA", "\u00e9")
  )
  expect_identical(
    tables("NA", c("NA", "\u00e9")), c("u.x", "NA.x", "u.y", "NA.y", "\u00e9")
  )
})

test_that("matching keeps missing text apart from the text \"NA\"", {
  ns <- asNamespace("rurl")
  is_in <- ns[["%in%"]]
  accented <- "\u00e9"
  x <- c("NA", accented, NA, "a", "NA")
  expect_identical(ns$match(x, x), c(1L, 2L, 3L, 4L, 1L))
  expect_identical(ns$match(x, c(NA, accented)), c(NA, 2L, 1L, NA, NA))
  expect_identical(ns$match(x, c(NA, accented), 0L), c(0L, 2L, 1L, 0L, 0L))
  as_factor <- structure(
    c(1L, 2L, NA, 3L, 1L), levels = c("NA", accented, "a"), class = "factor"
  )
  expect_identical(
    ns$match(as_factor, c("NA", accented)), c(1L, 2L, NA, NA, 1L)
  )
  expect_identical(ns$match(c(NA, NA), c("NA", accented)), c(NA, NA_integer_))
  expect_identical(ns$match(character(0), NA), integer(0))
  expect_identical(is_in(c("NA", accented), NA), c(FALSE, FALSE))
  expect_identical(ns$setdiff(x, NA), c("NA", accented, "a"))
  expect_identical(ns$setdiff(c(NA, accented), "NA"), c(NA, accented))
  expect_identical(ns$intersect(c("NA", accented), c(NA, accented)), accented)
  expect_identical(ns$intersect(x, c("NA", NA)), c("NA", NA))
  expect_null(ns$setdiff(NULL, "a"))
  expect_identical(ns$.places_of_each(x), list(c(1L, 5L), 2L, 3L, 4L))
  expect_identical(ns$.places_of_each(character(0)), list())
})

test_that("matching gives what base R gives for other values", {
  ns <- asNamespace("rurl")
  y <- c("a", "NaN", NA)
  expect_identical(ns$match(NaN, y), 2L)
  expect_identical(ns$match(c(NaN, NA, 1), c(1, NA, NaN)), c(3L, 2L, 1L))
  expect_identical(ns$match(NA, 1:2), NA_integer_)
  expect_identical(ns$match(factor(NA_character_, exclude = NULL), y), 3L)
  expect_identical(ns$match(c("a", NA), y, incomparables = "a"), c(NA, 3L))
  expect_identical(ns$match(c(NA, "b"), "a", nomatch = 2:3), c(2L, 2L))
  expect_identical(ns$setdiff(3:1, 2L), c(3L, 1L))
  expect_identical(ns$intersect(3:1, 1:2), 2:1)
})
