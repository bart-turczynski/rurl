# T2 (RURL-mzbnubrx): the query-filter engine wired into safe_parse_url() /
# safe_parse_urls() -> clean_url, option validation in .parse_options(), the
# case_handling exemption, and cache correctness across query profiles. The
# engine internals themselves are pinned in test-query-engine.R (T1); this file
# exercises the PUBLIC surface.

# --- Defaults preserve current output (backward compatibility) --------------

test_that("query_handling defaults to 'drop': clean_url stays query-free", {
  u <- "https://www.youtube.com/watch?v=yzRJDl5GQVg&utm_source=x"
  expect_equal(safe_parse_url(u)$clean_url, "https://www.youtube.com/watch")
  # The raw query field is the faithful original regardless of query_handling.
  expect_equal(safe_parse_url(u)$query, "v=yzRJDl5GQVg&utm_source=x")

  df <- safe_parse_urls(u)
  expect_equal(df$clean_url, "https://www.youtube.com/watch")
  expect_equal(df$query, "v=yzRJDl5GQVg&utm_source=x")
})

test_that("a URL with no query is unaffected by any mode", {
  u <- "https://example.com/path"
  for (m in c("drop", "filter", "allow", "keep")) {
    expect_equal(
      safe_parse_url(u, query_handling = m, params_keep = "v")$clean_url,
      "https://example.com/path"
    )
  }
})

# --- Modes on the public surface --------------------------------------------

test_that("query_handling modes shape clean_url (scalar + vector agree)", {
  u <- "https://ex.com/p?a=1&utm_source=x&gclid=9"

  expect_equal(safe_parse_url(u, query_handling = "drop")$clean_url,
    "https://ex.com/p")
  expect_equal(safe_parse_url(u, query_handling = "filter")$clean_url,
    "https://ex.com/p?a=1")
  expect_equal(safe_parse_url(u, query_handling = "keep")$clean_url,
    "https://ex.com/p?a=1&utm_source=x&gclid=9")
  expect_equal(
    safe_parse_url(u, query_handling = "allow", params_keep = "a")$clean_url,
    "https://ex.com/p?a=1"
  )

  # safe_parse_urls() produces the identical clean_url.
  for (m in c("drop", "filter", "keep")) {
    expect_equal(
      safe_parse_urls(u, query_handling = m)$clean_url,
      safe_parse_url(u, query_handling = m)$clean_url
    )
  }
})

test_that("YouTube ?v= survives 'filter'; utm_* does not", {
  u <- "https://www.youtube.com/watch?v=yzRJDl5GQVg&utm_source=news&fbclid=1"
  expect_equal(
    safe_parse_url(u, query_handling = "filter")$clean_url,
    "https://www.youtube.com/watch?v=yzRJDl5GQVg"
  )
})

test_that("params_drop extends the denylist; params_keep rescues in 'filter'", {
  u <- "https://ex.com/p?a=1&ref=2"
  expect_equal(
    safe_parse_url(u, query_handling = "filter", params_drop = "ref")$clean_url,
    "https://ex.com/p?a=1"
  )
  # rescue a denylisted tracker.
  u2 <- "https://ex.com/p?utm_source=x&a=1"
  expect_equal(
    safe_parse_url(
      u2, query_handling = "filter", params_keep = "utm_source"
    )$clean_url,
    "https://ex.com/p?utm_source=x&a=1"
  )
})

test_that("sort_params / empty_param_handling / decode_plus thread through", {
  # Stable sort by decoded key.
  expect_equal(
    safe_parse_url(
      "https://ex.com/p?b=2&a=1", query_handling = "keep", sort_params = TRUE
    )$clean_url,
    "https://ex.com/p?a=1&b=2"
  )
  # empty_param_handling = "drop" removes empty-valued params.
  expect_equal(
    safe_parse_url(
      "https://ex.com/p?a=1&ref=", query_handling = "keep",
      empty_param_handling = "drop"
    )$clean_url,
    "https://ex.com/p?a=1"
  )
  # decode_plus = TRUE turns '+' in values into %20.
  expect_equal(
    safe_parse_url(
      "https://ex.com/p?q=a+b", query_handling = "keep", decode_plus = TRUE
    )$clean_url,
    "https://ex.com/p?q=a%20b"
  )
  # decode_plus = FALSE (default) keeps '+' as written, and %2B apart from it.
  expect_equal(
    safe_parse_url("https://ex.com/p?q=a+b", query_handling = "keep")$clean_url,
    "https://ex.com/p?q=a+b"
  )
  expect_equal(
    get_clean_url("https://ex.com/p?q=a+b%2bc", query_handling = "keep"),
    "https://ex.com/p?q=a+b%2bc"
  )
})

test_that("params_case_sensitive controls denylist matching", {
  u <- "https://ex.com/p?UTM_SOURCE=x&a=1"
  # Case-insensitive (default): the upper-case tracker is dropped.
  expect_equal(
    safe_parse_url(u, query_handling = "filter")$clean_url,
    "https://ex.com/p?a=1"
  )
  # Case-sensitive: UTM_SOURCE no longer matches the lower-case denylist entry.
  expect_equal(
    safe_parse_url(
      u, query_handling = "filter", params_case_sensitive = TRUE
    )$clean_url,
    "https://ex.com/p?UTM_SOURCE=x&a=1"
  )
})

# --- case_handling exemption (regression) -----------------------------------

test_that("query is exempt from case_handling ('lower' and 'upper')", {
  u <- "https://www.EXAMPLE.com/PATH?Token=AbC"
  # lower folds scheme/host/path but NOT the query.
  lower <- safe_parse_url(u, query_handling = "keep", case_handling = "lower")
  expect_equal(lower$clean_url, "https://www.example.com/path?Token=AbC")
  # upper folds scheme/host/path but NOT the query.
  upper <- safe_parse_url(u, query_handling = "keep", case_handling = "upper")
  expect_equal(upper$clean_url, "HTTPS://WWW.EXAMPLE.COM/PATH?Token=AbC")
  # lower_host (default) leaves path and query alone.
  expect_equal(
    safe_parse_url(u, query_handling = "keep")$clean_url,
    "https://www.example.com/PATH?Token=AbC"
  )
})

# --- Cache correctness (no stale memo across query profiles) ----------------

test_that("same URL, different query opts -> different clean_url (no stale)", {
  rurl_clear_caches()
  u <- "https://ex.com/p?id=1&utm_source=x"
  # Prime the cache with the default (drop).
  a <- safe_parse_url(u)$clean_url
  # Re-request the SAME url with different query options within the session.
  b <- safe_parse_url(u, query_handling = "filter")$clean_url
  cc <- safe_parse_url(u, query_handling = "keep")$clean_url

  expect_equal(a, "https://ex.com/p")
  expect_equal(b, "https://ex.com/p?id=1")
  expect_equal(cc, "https://ex.com/p?id=1&utm_source=x")

  # The query-bearing outputs are all distinct from the primed drop default.
  expect_false(a == b)
  expect_false(b == cc)

  # The batch path is equally immune to a primed drop entry.
  expect_equal(
    safe_parse_urls(u, query_handling = "filter")$clean_url, b
  )
})

# --- Option validation ------------------------------------------------------

test_that("invalid query options error", {
  expect_error(
    safe_parse_url("https://ex.com/?a=1", query_handling = "nope"),
    "should be one of"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", empty_param_handling = "nope"),
    "should be one of"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", params_keep = 42),
    "params_keep must be NULL or a character vector"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", params_drop = list("a")),
    "params_drop must be NULL or a character vector"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", sort_params = "yes"),
    "sort_params must be a single logical"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", params_case_sensitive = NA),
    "params_case_sensitive must be a single logical"
  )
  expect_error(
    safe_parse_url("https://ex.com/?a=1", decode_plus = c(TRUE, FALSE)),
    "decode_plus must be a single logical"
  )
})

test_that("a pattern that cannot be compiled stops the call on any row", {
  bad <- "\xff*"
  Encoding(bad) <- "bytes"
  # The query of the last two is not filtered: one scheme is not eligible, and
  # one row is refused for its credentials.
  urls <- c("http://h.com/?a=1", "ftp://h.com/?a=1", "http://u@h.com/?a=1")
  for (url in urls) {
    for (case_sensitive in c(FALSE, TRUE)) {
      expect_error(
        get_clean_url(url, query_handling = "filter", params_drop = bad,
                      params_case_sensitive = case_sensitive,
                      credential_handling = "reject"),
        info = url
      )
    }
  }
})

test_that("merging on cleaned URLs needs incomparables = NA (#8)", {
  # A URL with no clean form gives NA, and merge() pairs NA keys with each
  # other unless told not to. The upgrading vignette gives this recipe.
  A <- data.frame(
    k = get_clean_url(c("https://Example.com/page", "http://[")), a = 1:2
  )
  B <- data.frame(
    k = get_clean_url(c("https://example.com/page?utm_source=nl", "http://")),
    b = 1:2
  )
  expect_identical(nrow(merge(A, B, by = "k")), 2L)
  expect_identical(
    merge(A, B, by = "k", incomparables = NA),
    data.frame(k = get_clean_url("https://example.com/page"), a = 1L, b = 1L)
  )
})

test_that("a clean URL with its query joins with its source (#134)", {
  u <- paste0("https://example.com/?", c(
    "size=40,41", "print", "to=/b", "a=%2b", "a=b:c;(d)@!$*", "a=%41", "a=",
    "q=a+b%20c"
  ))
  source <- data.frame(url = u, id = seq_along(u))
  for (mode in c("keep", "filter")) {
    clean <- get_clean_url(u, query_handling = mode)
    expect_identical(clean, u, info = mode)
    expect_identical(as.character(get_url_key(clean)),
                     as.character(get_url_key(u)), info = mode)
    joined <- url_left_join(data.frame(url = clean), source, by = "url")
    expect_identical(joined$id, seq_along(u), info = mode)
  }
  # The standard still escapes what a query may not hold (WHATWG URL 4.4).
  expect_identical(
    get_clean_url("https://example.com/?q=a 'b\"&utm_source=x",
                  query_handling = "filter"),
    "https://example.com/?q=a%20%27b%22"
  )
})

test_that("get_query() writes a parameter without a value as it stands", {
  u <- "https://example.com/?print&a=&utm_source=x&b=1,2"
  for (decode in c(TRUE, FALSE)) {
    expect_identical(get_query(u, query_handling = "filter", decode = decode),
                     "print&a=&b=1,2")
  }
  expect_identical(get_query(u, sort_params = TRUE),
                   "a=&b=1,2&print&utm_source=x")
})
