skip_on_cran()

# Tests for cache introspection (rurl_cache_info), configuration
# (rurl_cache_config), and the full_parse bounding policy.
#
# PSL query results are cached inside pslr now, so rurl only memoizes its own
# full_parse and Punycode encode/decode work.

# Restore the default cache configuration and empty the caches. Called at the
# start of every test so they are independent, and once at the end so no
# modified global state leaks into other test files.
reset_caches <- function() {
  rurl_cache_config(
    full_parse = TRUE,
    puny_encode = TRUE, puny_decode = TRUE,
    max_full_parse = .FULL_PARSE_MAX_DEFAULT
  )
  rurl_clear_caches()
}

test_that("rurl_cache_info reports the caches with expected columns", {
  reset_caches()
  info <- rurl_cache_info()
  expect_s3_class(info, "data.frame")
  expect_equal(
    info$cache,
    c("full_parse", "puny_encode", "puny_decode")
  )
  expect_named(info, c("cache", "entries", "enabled", "max_entries"))
  expect_equal(info$entries, c(0, 0, 0))
  expect_true(all(info$enabled))
  expect_equal(info$max_entries, c(100000, Inf, Inf))
})

test_that("cache info reflects entries after parsing and clearing resets it", {
  reset_caches()
  invisible(get_domain(c(
    "https://www.a.example.com", "http://b.example.org/x"
  )))
  info <- rurl_cache_info()
  expect_gt(info$entries[info$cache == "full_parse"], 0)

  rurl_clear_caches()
  expect_equal(rurl_cache_info()$entries, c(0, 0, 0))
})

test_that("disabled full_parse cache does not store results", {
  reset_caches()
  rurl_cache_config(full_parse = FALSE)
  invisible(safe_parse_url("https://disabled.example.com"))
  expect_equal(rurl_cache_info()$entries[1], 0)
  reset_caches()
})

test_that("disabling caches preserves correctness", {
  reset_caches()
  enabled <- safe_parse_url("https://www.sub.example.co.uk:8080/a/?q=1")
  reset_caches()
  rurl_cache_config(
    full_parse = FALSE, puny_encode = FALSE, puny_decode = FALSE
  )
  disabled <- safe_parse_url("https://www.sub.example.co.uk:8080/a/?q=1")
  expect_identical(disabled, enabled)
  reset_caches()
})

test_that("punycode caches populate and preserve correctness", {
  reset_caches()
  # The ADR 0002 punycode helpers (and so these caches) render the `rfc3986`
  # host; the default `whatwg` host goes through UTS-46 mapping instead
  # (RUL-002). RFC 3986 writes a non-ASCII host percent-encoded (RUL-030).
  idn <- c(
    "https://m%C3%BCnchen.de/a", "http://%E4%BE%8B%E3%81%88.jp/b",
    "https://b%C3%BCcher.example.com/c", "https://xn--mnchen-3ya.de/d"
  )
  puny <- function(enc) {
    safe_parse_urls(idn, host_encoding = enc, url_standard = "rfc3986")
  }
  # Distinct full URLs so the full_parse cache never hides the punycode path.
  enabled <- puny("idna")
  enabled_uni <- puny("unicode")
  info <- rurl_cache_info()
  expect_gt(info$entries[info$cache == "puny_encode"], 0)
  expect_gt(info$entries[info$cache == "puny_decode"], 0)

  reset_caches()
  rurl_cache_config(puny_encode = FALSE, puny_decode = FALSE)
  expect_identical(puny("idna"), enabled)
  expect_identical(puny("unicode"), enabled_uni)
  # Disabled puny caches must not store anything.
  info_off <- rurl_cache_info()
  expect_equal(info_off$entries[info_off$cache == "puny_encode"], 0)
  expect_equal(info_off$entries[info_off$cache == "puny_decode"], 0)
  reset_caches()
})

test_that("full_parse honors max_full_parse and never exceeds it", {
  reset_caches()
  rurl_cache_config(max_full_parse = 50)
  for (i in seq_len(300)) {
    invisible(safe_parse_url(paste0("http://h", i, ".example.com/p")))
  }
  expect_lte(rurl_cache_info()$entries[1], 50)
  reset_caches()
})

test_that("a batch keeps to the bound, entry by entry", {
  reset_caches()
  withr::defer(reset_caches())
  held <- function(max, ...) {
    rurl_clear_caches()
    rurl_cache_config(max_full_parse = max)
    for (keys in list(...)) {
      rurl:::.cache_set_many("full_parse", keys, as.list(keys))
    }
    env <- rurl:::.rurl_cache$full_parse
    unlist(mget(sort(ls(env)), envir = env), use.names = FALSE)
  }
  # It fits, exactly at the bound too, and a key already held is no new entry.
  expect_identical(held(4, c("a", "b"), c("c", "d")), c("a", "b", "c", "d"))
  expect_identical(held(4, c("a", "b"), c("a", "b", "c")), c("a", "b", "c"))
  # The entry past the bound empties the cache, in the middle of a batch too.
  expect_identical(held(4, c("a", "b", "c"), c("d", "e")), "e")
  expect_identical(held(2, c("a", "b", "c", "d", "e")), "e")
  expect_identical(held(3, c("a", "b", "c"), c("c", "d", "d", "e")),
                   c("d", "e"))
  # A key too long to store takes no place.
  long <- strrep("x", 10001)
  expect_identical(held(4, c("a", long, "b")), c("a", "b"))
  expect_identical(held(2, c("a", long, "b")), c("a", "b"))
  rurl_clear_caches()
  rurl_cache_config(full_parse = FALSE)
  rurl:::.cache_set_many("full_parse", "a", list("a"))
  expect_length(rurl:::.rurl_cache$full_parse, 0L)
})

test_that("a batch counts the cache once, across the bound too", {
  # A count walks the whole table, so one per entry is quadratic.
  reset_caches()
  withr::defer(reset_caches())
  rurl_cache_config(max_full_parse = 15)
  log <- new.env()
  log$counted <- 0L
  local_mocked_bindings(.cache_count = function(env) {
    log$counted <- log$counted + 1L
    length(env)
  })
  safe_parse_urls(paste0("http://h.com/", 1:20))
  expect_identical(log$counted, 1L)
  expect_length(.rurl_cache$full_parse, 5L)
})

test_that("rurl_cache_config validates max_full_parse", {
  reset_caches()
  expect_error(rurl_cache_config(max_full_parse = 0), "max_full_parse")
  expect_error(rurl_cache_config(max_full_parse = -5), "max_full_parse")
  expect_error(rurl_cache_config(max_full_parse = c(1, 2)), "max_full_parse")
  expect_error(rurl_cache_config(max_full_parse = "lots"), "max_full_parse")
  expect_error(rurl_cache_config(max_full_parse = 1.5), "max_full_parse")
  expect_no_error(rurl_cache_config(max_full_parse = Inf))
  expect_no_error(rurl_cache_config(max_full_parse = 2L))
  expect_no_error(rurl_cache_config(max_full_parse = 3e9))
  reset_caches()
})

test_that("rurl_cache_config validates logical enable flags", {
  reset_caches()
  expect_error(rurl_cache_config(full_parse = "no"), "full_parse")
  expect_error(rurl_cache_config(full_parse = 1), "full_parse")
  expect_error(rurl_cache_config(full_parse = c(TRUE, FALSE)), "full_parse")
  expect_no_error(rurl_cache_config(full_parse = TRUE))
  expect_no_error(rurl_cache_config(full_parse = FALSE))
  reset_caches()
})

test_that("rurl_cache_config() with no args reports without changing state", {
  reset_caches()
  rurl_cache_config(puny_encode = FALSE, max_full_parse = 1234)
  before <- rurl_cache_config()
  after <- rurl_cache_info()
  expect_identical(before, after)
  expect_false(after$enabled[after$cache == "puny_encode"])
  expect_equal(after$max_entries[1], 1234)
  reset_caches()
})

test_that("rurl_cache_info is registry-driven: order, columns, types, max", {
  reset_caches()
  info <- rurl_cache_info()
  # Row order matches the canonical cache registry order.
  expect_equal(info$cache, c("full_parse", "puny_encode", "puny_decode"))
  expect_named(info, c("cache", "entries", "enabled", "max_entries"))
  # Column types are preserved.
  expect_type(info$cache, "character")
  expect_type(info$entries, "integer")
  expect_type(info$enabled, "logical")
  expect_type(info$max_entries, "double")

  # max_entries reflects the configured full_parse bound; puny caches stay Inf.
  rurl_cache_config(max_full_parse = 4321)
  bounded <- rurl_cache_info()
  expect_equal(bounded$max_entries, c(4321, Inf, Inf))
  reset_caches()
})

# Final safety net: make sure default config is restored for later test files.
reset_caches()
