# get_query() works on each distinct query once and gives every row its own
# query's result (#31). The reference below is the row-by-row reading, so a
# wrong gather order or a merge of two unlike queries shows as a difference in
# bytes, in NA-ness or in the Encoding() mark.

qd_sig <- function(x) {
  if (is.list(x)) {
    return(lapply(x, function(e) list(qd_sig(names(e)), lapply(e, qd_sig))))
  }
  vapply(x, function(s) {
    if (is.na(s)) {
      return("<NA>")
    }
    paste(c(Encoding(s), as.character(charToRaw(s))), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

qd_mark <- function(x, mark) {
  Encoding(x) <- mark
  x
}

# Fixed permutation: every value lands in several places, none sorted.
qd_shuffle <- function(x) {
  n <- length(x)
  x[(seq_len(3L * n) * 7L) %% n + 1L][order((seq_len(3L * n) * 37L) %% 101L)]
}

qd_urls <- function() {
  paste_url <- function(q) paste0("http://h.example/", q)
  qd_shuffle(c(
    NA, "", "http://", paste_url(c(
      "", "?", "?a=1&b=2", "?a=%41&b=caf%C3%A9", "?a=%26b&c=%3D", "?a=%FF",
      "?a=%C3", "?a=%E2%82&b=%41", "?a=%zz%41", "?a=50%", "?a=%00%41",
      "?utm_source=x&id=%7E", "?b=&a=x+y%20z&b=2", "?a=1&a=%31&A=2"
    )),
    paste_url("?a=\u00e9%41"), paste_url(qd_mark("?a=\xe9%41", "latin1"))
  ))
}

qd_profiles <- list(
  list(),
  list(query_handling = "drop"),
  list(query_handling = "filter"),
  list(query_handling = "allow", params_keep = "a"),
  list(sort_params = TRUE),
  list(empty_param_handling = "drop"),
  list(decode_plus = TRUE)
)

test_that("a shuffled vector with duplicates gives each row its own query", {
  urls <- qd_urls()
  # One reference call per distinct URL, told apart by bytes and mark.
  sig <- qd_sig(urls)
  first <- which(!duplicated(sig))
  row <- match(sig, sig[first])
  expect_lt(length(first), length(urls))
  for (std in c("whatwg", "rfc3986")) {
    for (format in c("string", "list")) {
      for (decode in c(TRUE, FALSE)) {
        for (i in seq_along(qd_profiles)) {
          args <- c(
            list(format = format, decode = decode, url_standard = std),
            qd_profiles[[i]]
          )
          got <- do.call(get_query, c(list(urls), args))
          one <- lapply(urls[first], function(u) {
            do.call(get_query, c(list(u), args))
          })[row]
          expect_identical(
            qd_sig(got), qd_sig(do.call(c, one)),
            info = paste(std, format, decode, i)
          )
        }
      }
    }
  }
})

test_that("NA, empty, malformed and invalid UTF-8 keep their own values", {
  urls <- paste0("http://h/", c(
    "?a=%FF", "", "?a=%41", "?", "?a=%C3", "?a=%FF", "?a=%zz", "", "?a=%41",
    "?", "?a=%C3%A9", "?a=%C3"
  ))
  expect_identical(
    get_query(urls),
    c("a=%FF", NA, "a=A", "", "a=%C3", "a=%FF", "a=%zz", NA, "a=A", "",
      "a=\u00e9", "a=%C3")
  )
})

test_that("equal-comparing queries with unlike bytes or marks stay apart", {
  # Several of these five compare equal; which ones depends on the locale.
  raw <- c(
    qd_mark("a=\xe9%41", "latin1"), "a=\u00e9%41",
    qd_mark("a=\xc3\xa9%41", "unknown"), qd_mark("a=\xe9%41", "unknown"),
    qd_mark("a=\xe9%41", "UTF-8")
  )
  raw <- c(raw, NA, "", rev(raw), "a=%41", raw)
  marked <- rurl:::.map_distinct_queries(raw, identity)
  expect_identical(qd_sig(marked), qd_sig(raw))

  decoded <- rurl:::.decode_raw_query_strings(raw)
  one <- vapply(raw, function(q) {
    if (is.na(q) || !nzchar(q)) q else rurl:::.path_decode_readable_one(q)
  }, character(1), USE.NAMES = FALSE)
  expect_identical(qd_sig(decoded), qd_sig(one))
  expect_identical(qd_sig(decoded[1:2]), c("UTF-8 61 3d e9 41",
                                           "UTF-8 61 3d c3 a9 41"))
})

test_that("a query without a percent sign reads as the decoder reads it", {
  raw <- c("a=1", "a+b", qd_mark("a=\xe9", "latin1"), "a=\u00e9",
           qd_mark("a=\xc3\xa9", "unknown"), qd_mark("a=\xff", "unknown"))
  one <- vapply(raw, rurl:::.path_decode_readable_one, character(1),
                USE.NAMES = FALSE)
  got <- rurl:::.decode_raw_query_strings(c(raw, NA, ""))
  expect_identical(qd_sig(got), c(qd_sig(one), "<NA>", qd_sig("")))
  expect_identical(rurl:::.decode_raw_query_strings(character(0)),
                   character(0))
})

test_that("each distinct query is decoded once", {
  seen <- new.env()
  seen$calls <- 0L
  count <- function(name) {
    real <- getFromNamespace(name, "rurl")
    function(...) {
      seen$calls <- seen$calls + 1L
      real(...)
    }
  }
  urls <- rep(paste0("http://h/", c("?a=%41", "?a=%42", "?a=3", "", "?")), 8L)
  local({
    local_mocked_bindings(
      .path_decode_readable_one = count(".path_decode_readable_one"),
      .package = "rurl"
    )
    get_query(urls)
  })
  expect_identical(seen$calls, 2L)

  seen$calls <- 0L
  local({
    local_mocked_bindings(
      ._parse_query_string = count("._parse_query_string"), .package = "rurl"
    )
    get_query(urls, format = "list")
  })
  # Three queries, and one NA for the absent and empty ones.
  expect_identical(seen$calls, 4L)

  for (format in c("string", "list")) {
    seen$calls <- 0L
    local({
      local_mocked_bindings(
        .query_surviving_pairs = count(".query_surviving_pairs"),
        .package = "rurl"
      )
      get_query(urls, format = format, sort_params = TRUE)
    })
    # The string form also reads "" for the empty query.
    expect_identical(
      seen$calls, if (format == "string") 4L else 3L, info = format
    )
  }
})

test_that("list elements of repeated queries are independent values", {
  out <- get_query(rep("http://h/?a=1&b=2", 3L), format = "list")
  out[[1L]]$a <- "changed"
  expect_identical(out[[2L]], list(a = "1", b = "2"))
  expect_identical(out[[3L]], list(a = "1", b = "2"))
})
