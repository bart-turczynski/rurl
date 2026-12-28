skip_on_cran()

# query_param_summary() previews what tidy_url(), get_query() and
# get_clean_url(query_handling = "filter") remove, so they must agree on every
# occurrence (#48, #106). Only public functions are used: the tidy URL's own
# query, summarized, lists what stayed.

qfp_trackers <- list(
  default = list(),
  case = list(params_case_sensitive = TRUE),
  empty = list(empty_param_handling = "drop"),
  plus = list(decode_plus = TRUE)
)
qfp_dials <- c(
  lapply(qfp_trackers, c, list(query = "drop_trackers")),
  list(
    drop = list(params_drop = c("a*", "B")),
    drop_more = list(params_drop = c("a*", "B"), query = "drop_trackers"),
    keep = list(params_keep = c("utm_source", "e*")),
    empty_keep = list(empty_param_handling = "drop", params_keep = "ref"),
    plus_drop = list(decode_plus = TRUE, params_drop = c("c d", "c+d"))
  )
)

qfp_queries <- c(
  # repeated keys, and a key whose occurrences get different decisions
  "id=1&id=2&utm_source=x&id=3", "ref=&ref=1&b=&a=2",
  # denylisted names, encoded and in both cases
  "utm%5Fsource=x&%75tm_medium=y&UTM_SOURCE=z&utm=w", "fbclid=1&FBCLID=2",
  # empty and missing values, empty segments
  "a&b=&c=1", "&&a=1&&utm_source=x&", "=v&utm_source",
  # malformed escapes and other opaque tokens
  "utm_source=%zz&a=%&%zz=1&c=%00", "utm_source%=1&a%2=2",
  # literal and encoded plus signs in keys and values
  "q=a+b&r=a%2Bb&c+d=1&c%2Bd=2&utm+source=3", "c%20d=1+1",
  # delimiters and bytes that decode to more than ASCII
  "a=x%26y%3Dz&b=caf%C3%A9&c=%FF&utm_source=%E9"
)

qfp_kept <- function(url, dials) {
  out <- do.call(
    query_param_summary, c(list(url, level = "value"), dials)
  )
  out[!out$would_drop, c("param", "value", "n")]
}

# The canonical query of `url` that get_clean_url() leaves, "" for none.
qfp_clean_query <- function(url, dials) {
  clean <- do.call(get_clean_url,
                   c(list(url, query_handling = "filter"), dials))
  if (grepl("?", clean, fixed = TRUE)) sub("^[^?]*\\?", "", clean) else ""
}

test_that("the preview keeps exactly what the tidy URL keeps", {
  dropped <- kept <- 0L
  for (d in names(qfp_dials)) {
    dials <- qfp_dials[[d]]
    for (q in qfp_queries) {
      url <- paste0("http://h.com/?", q)
      preview <- qfp_kept(url, dials)
      total <- do.call(
        query_param_summary, c(list(url, level = "value"), dials)
      )
      dropped <- dropped + sum(total$would_drop)
      kept <- kept + nrow(preview)
      for (sorted in c(FALSE, TRUE)) {
        clean <- do.call(tidy_url, c(list(url, sort_params = sorted), dials))
        # The tidy URL's query is canonical, so it is read back undropped.
        left <- query_param_summary(clean, level = "value")
        left <- left[c("param", "value", "n")]
        want <- preview
        if (sorted) {
          want <- want[order(want$param, method = "radix"), ]
        }
        rownames(left) <- rownames(want) <- NULL
        expect_identical(left, want, info = paste(d, q, sorted))
      }
    }
  }
  expect_gt(dropped, 0L)
  expect_gt(kept, 0L)
})

test_that("get_query() keeps the same occurrences in both formats", {
  for (d in names(qfp_dials)) {
    dials <- qfp_dials[[d]]
    for (q in qfp_queries) {
      url <- paste0("http://h.com/?", q)
      want <- qfp_kept(url, dials)
      args <- c(list(url), dials)
      listed <- do.call(get_query, c(args, list(format = "list")))[[1L]]
      expect_identical(
        listed,
        if (nrow(want) == 0L) {
          list()
        } else {
          .group <- split(want$value, factor(want$param, unique(want$param)))
          lapply(.group, unname)
        },
        info = paste(d, q)
      )
      canonical <- do.call(get_query, c(args, list(decode = FALSE)))
      tidy <- do.call(tidy_url, args)
      expect_identical(
        canonical, if (nrow(want) == 0L) "" else sub("^[^?]*\\?", "", tidy),
        info = paste(d, q)
      )
      if (d %in% names(qfp_trackers)) {
        expect_identical(canonical, qfp_clean_query(url, qfp_trackers[[d]]),
                         info = paste(d, q))
      }
    }
  }
})

test_that("a scheme the filter leaves alone reports nothing to drop", {
  x <- c("ftp://h.com/p?utm_source=a", "http://h.com/p?utm_source=b",
         "mailto:a@b.com?utm_source=c", "//h.com/p?utm_source=d",
         "https://h.com/p?utm_source=e", "foo:p?utm_source=f")
  for (urls in list(x, rev(x))) {
    preview <- query_param_summary(urls, level = "value")
    clean <- get_clean_url(urls, query_handling = "filter")
    # `//h.com` has no scheme and does not parse without a base.
    parsed <- !is.na(clean)
    expect_identical(sum(parsed), 5L)
    expect_identical(preview$example_url, urls[parsed])
    expect_identical(preview$would_drop,
                     !grepl("utm_source", clean[parsed], fixed = TRUE))
    # The parameter level reports its first occurrence.
    one <- query_param_summary(urls)
    expect_identical(one$would_drop, preview$would_drop[1L])
    expect_identical(one$example_url, urls[parsed][1L])
    expect_identical(one$n, 5L)
  }
  # One (param, value) pair under two schemes: the first one decides.
  same <- c("ftp://h.com/?utm_source=a", "http://h.com/?utm_source=a")
  expect_false(query_param_summary(same, level = "value")$would_drop)
  expect_true(query_param_summary(rev(same), level = "value")$would_drop)
})
