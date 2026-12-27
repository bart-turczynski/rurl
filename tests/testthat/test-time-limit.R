# The caller's time limit (setTimeLimit(), R.utils::withTimeout()) ends a call
# with R's own error in every step that rurl takes itself (#121). Each test lets
# it run out in the very step that a handler watches for every error.

tl_text <- gettext("reached elapsed time limit", domain = "R")
tl_out <- function(...) stop(tl_text, call. = FALSE)

expect_time_limit <- function(expr) {
  cnd <- tryCatch(expr, error = identity)
  expect_s3_class(cnd, c("simpleError", "error", "condition"), exact = TRUE)
  expect_identical(conditionMessage(cnd), tl_text)
}

# `f` with other functions in the place of those of base R that it calls.
with_base <- function(f, ...) {
  environment(f) <- list2env(list(...), parent = environment(f))
  f
}

test_that("a time limit of R's own passes through, and no other error does", {
  on.exit(setTimeLimit())
  slow <- function() {
    setTimeLimit(elapsed = 0.05, transient = TRUE)
    repeat Sys.sleep(0.01)
  }
  expect_time_limit(.catch_error(slow(), function(e) NULL))
  setTimeLimit()
  expect_identical(.catch_error(stop("a"), conditionMessage), "a")
  theirs <- errorCondition(tl_text, class = "db_error")
  expect_identical(.catch_error(stop(theirs), identity), theirs)
  expect_identical(.catch_error(1L, identity), 1L)
})

test_that("a time limit passes through where a host is encoded", {
  rurl_clear_caches()
  withr::defer(rurl_clear_caches())
  expect_time_limit(.normalize_and_punycode("b\u00fccher.test", tl_out))
  # Only the second, lenient try.
  lenient <- function(x, strict) if (strict) stop("no") else tl_out()
  expect_time_limit(.normalize_and_punycode("b\u00fccher.test", lenient))
  local_mocked_bindings(puny_encode = tl_out, .package = "punycoder")
  expect_time_limit(.normalize_and_punycode_vec("b\u00fccher.test"))
  # The batch fails, and then one host in the strict or in the lenient try.
  for (when in c(TRUE, FALSE)) {
    local_mocked_bindings(puny_encode = function(x, strict) {
      if (length(x) == 1L && strict == when) tl_out() else stop("no")
    }, .package = "punycoder")
    hosts <- c("\u00fc.test", "\u00e4.test")
    expect_time_limit(.normalize_and_punycode_vec(hosts))
  }
})

test_that("a time limit passes through where a host is decoded", {
  rurl_clear_caches()
  withr::defer(rurl_clear_caches())
  expect_time_limit(.punycode_to_unicode("xn--bcher-kva.test", tl_out))
  local_mocked_bindings(puny_decode = tl_out, .package = "punycoder")
  expect_time_limit(.punycode_to_unicode_vec("xn--bcher-kva.test"))
})

test_that("a time limit passes through where a query is decoded", {
  u <- "https://example.com/?a=caf%C3%A9&utm%5Fsource=x"
  local({
    local_mocked_bindings(.path_decode_readable_one = tl_out)
    expect_time_limit(get_query(u))
    expect_time_limit(get_query(u, query_handling = "filter"))
  })
  local_mocked_bindings(.pct_unescape = tl_out)
  expect_time_limit(get_query(u, format = "list"))
  expect_time_limit(get_clean_url(u, query_handling = "filter"))
})

test_that("a time limit passes through a change of letter case", {
  expect_time_limit(with_base(.ascii_tolower, chartr = tl_out)("A"))
  expect_time_limit(with_base(.ascii_toupper, chartr = tl_out)("a"))
})

test_that("a time limit passes through the checks of the options", {
  governed <- with_base(.resolve_governed_values, match.arg = tl_out)
  expect_time_limit(governed(list(case_handling = "lower")))
  one <- with_base(.option_value, match.arg = tl_out)
  expect_time_limit(one("case_handling", "low"))
})

test_that("a time limit passes through where an engine names its list", {
  engine <- new.env()
  makeActiveBinding("snapshot", tl_out, engine)
  expect_time_limit(.engine_cache_token(engine))
})

test_that("a short time limit gives an error or the right answer", {
  skip_on_cran()
  on.exit(setTimeLimit())
  q <- sprintf("https://example.com/s?q=%s&n=%d", strrep("caf%C3%A9%20", 12),
               1:80)
  ask <- function() {
    rurl_clear_caches()
    get_query(q)
  }
  want <- ask()
  normal <- system.time(ask())[["elapsed"]]
  for (share in seq(0.1, 0.9, by = 0.1)) {
    got <- tryCatch({
      setTimeLimit(elapsed = max(share * normal, 0.001), transient = TRUE)
      ask()
    }, error = identity)
    setTimeLimit()
    if (inherits(got, "error")) {
      expect_match(conditionMessage(got), tl_text, fixed = TRUE)
    } else {
      expect_identical(got, want)
    }
  }
})

# The handlers above are all there are: a new one that catches every error
# itself would swallow the limit again.
tl_by_class <- c("tryCatch", "withCallingHandlers", "try_fetch")
tl_every <- c("try", "catch_cnd", "possibly", "safely")

# Whether `x`, code or a piece of it, catches every error: it names one of
# `tl_every`, or calls one of `tl_by_class` for every error, or hands one on.
catches_all <- function(x) {
  if (is.symbol(x) || is.character(x)) {
    return(any(as.character(x) %in% c(tl_every, tl_by_class)))
  }
  if (!is.call(x) && !is.pairlist(x)) {
    return(FALSE)
  }
  parts <- as.list(x)
  head <- if (is.call(x)) x[[1L]]
  mine <- as.character(if (is.call(head)) head[[length(head)]] else head)
  if (length(mine) == 1L && mine %in% tl_by_class) {
    if (any(c("error", "simpleError", "condition") %in% names(x))) {
      return(TRUE)
    }
    parts <- parts[-1L]
  }
  any(vapply(parts, catches_all, NA))
}

# The functions `x` is or holds, at any depth.
functions_in <- function(x) {
  if (is.function(x)) {
    list(x)
  } else if (is.list(x)) {
    unlist(lapply(x, functions_in), recursive = FALSE)
  }
}

test_that("no other function catches every error", {
  for (caught in expression(
    tryCatch(f(), simpleError = identity),
    function(x = try(f())) x,
    (function() tryCatch(f(), error = identity))(),
    do.call(tryCatch, list(f(), error = identity)),
    base::tryCatch(f(), error = identity)
  )) {
    expect_true(catches_all(caught), info = deparse(caught)[1L])
  }
  expect_false(catches_all(quote(tryCatch(f(), rurl_error = identity))))
  expect_false(catches_all(quote(withCallingHandlers(f(), warning = g))))
  held <- as.list(asNamespace("rurl"), all.names = TRUE)
  functions <- functions_in(held)
  expect_gt(length(functions), 100L)
  # The defaults of the arguments too.
  code <- lapply(functions, function(f) as.call(c(quote(f), as.list(f))))
  expect_named(which(vapply(code, catches_all, NA)), ".catch_error")
})
