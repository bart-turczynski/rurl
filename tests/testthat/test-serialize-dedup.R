skip_on_cran()

# serialize_url() serializes each distinct prepared input once and gathers the
# results by row (#29). The reference here is one call per row, which has
# nothing to deduplicate.

sd_forms <- list(
  whatwg = list(standard = "whatwg"),
  source = list(standard = "rfc3986", form = "source"),
  normalized = list(standard = "rfc3986", form = "normalized")
)

# Bytes and mark of every element, so two spellings R calls equal differ.
sd_bytes <- function(x) {
  octets <- vapply(x, function(s) {
    if (is.na(s)) "NA" else paste(charToRaw(s), collapse = "")
  }, "", USE.NAMES = FALSE)
  paste(octets, Encoding(x))
}

# Valid, invalid and relative rows, and four spellings of one URL: UTF-8,
# unmarked and latin1 are the same input, the bytes-marked one is a row that
# does not parse although its octets are those of the UTF-8 one.
sd_rows <- function() {
  c(
    unname(ib_parse_rows()),
    ib_str("http://h.example.com/p", 0xc3, 0xbc, "?q=", 0xc3, 0xbc,
           "#", 0xc3, 0xbc, mark = "bytes"),
    ib_str("http://h.example.com/caf", 0xe9, mark = "latin1"),
    "HTTP://H.example.com:080/%7ea/../b?#", "http://h.example.com/b?#",
    "//h.example.com/p", "p/q", "NA", "http://h:99999/", "http://[::1", "x:y"
  )
}

sd_one_by_one <- function(rows, args) {
  vapply(seq_along(rows), function(i) {
    do.call(serialize_url, c(list(rows[i]), args))
  }, "")
}

test_that("duplicated rows serialize as single-row calls do", {
  rows <- sd_rows()
  n <- length(rows)
  # Every row three times, in three orders, so each spelling comes first
  # somewhere and no gather by position alone can pass.
  idx <- c(seq_len(n), rev(seq_len(n)), seq(1L, n, 2L), seq(2L, n, 2L))
  locales <- c("C", if (!is.na(hi_utf8_locale())) hi_utf8_locale())
  engines <- list(NULL, pslr::psl_engine())
  for (loc in locales) {
    for (form in names(sd_forms)) {
      for (engine in engines) {
        args <- c(sd_forms[[form]], list(engine = engine))
        hi_in_ctype(loc, {
          want <- sd_one_by_one(rows, args)
          expect_no_warning(
            got <- do.call(serialize_url, c(list(rows[idx]), args))
          )
          expect_identical(
            sd_bytes(got), sd_bytes(want)[idx], info = paste(loc, form)
          )
          # The reversed order puts the bytes-marked spelling first.
          expect_identical(
            sd_bytes(do.call(serialize_url, c(list(rev(rows[idx])), args))),
            sd_bytes(want)[rev(idx)], info = paste(loc, form, "reversed")
          )
        })
      }
    }
  }
})

test_that("a bytes-marked row does not share its UTF-8 twin's result", {
  utf8 <- ib_str("http://h.example.com/", 0xc3, 0xa9, mark = "UTF-8")
  latin1 <- ib_str("http://h.example.com/", 0xe9, mark = "latin1")
  bytes <- ib_str("http://h.example.com/", 0xc3, 0xa9, mark = "bytes")
  want <- "http://h.example.com/%C3%A9"
  expect_identical(
    serialize_url(c(utf8, bytes, latin1, bytes, utf8)),
    c(want, NA, want, NA, want)
  )
  expect_identical(
    serialize_url(c(bytes, utf8, bytes, latin1)), c(NA, want, NA, want)
  )
})

test_that("rows R calls equal before preparation keep their own results", {
  # Under LC_CTYPE C, base R compares an unmarked 0xE9 as the text "<e9>" once
  # a marked string is in the vector.
  native <- ib_str("http://h.example.com/", 0xe9)
  text <- "http://h.example.com/<e9>"
  marked <- ib_str("http://h.example.com/", 0xc3, 0xa9, mark = "UTF-8")
  u <- c(native, text, marked, text, native)
  hi_in_ctype("C", {
    expect_identical(
      serialize_url(u),
      paste0("http://h.example.com/",
             c("%EF%BF%BD", "%3Ce9%3E", "%C3%A9", "%3Ce9%3E", "%EF%BF%BD"))
    )
  })
})

test_that("duplicates keep row order, for every input shape", {
  u <- c("http://B/", NA, "http://A/", "", "http://B/", "p", NA, "http://A/")
  want <- c("http://b/", NA, "http://a/", NA, "http://b/", NA, NA, "http://a/")
  expect_identical(serialize_url(u), want)
  expect_identical(serialize_url(stats::setNames(u, letters[1:8])), want)
  expect_identical(serialize_url(factor(u)), want)
  expect_identical(serialize_url(as.list(u)), want)
  expect_identical(
    serialize_url(list("http://B/", 1, c("a", "b"), "http://B/", NULL)),
    c("http://b/", NA, NA, "http://b/", NA)
  )
  expect_identical(serialize_url(matrix(u, 4L)), want)
  expect_identical(
    serialize_url(matrix(rep(u[1:2], 4L), 2L)), rep(want[1:2], 4L)
  )
  expect_identical(serialize_url(I(u)), want)
  # All rows refused, repeated.
  expect_identical(serialize_url(c("p", NA, "p", NA)), rep(NA_character_, 4L))
})

test_that("each distinct prepared input reaches the record builder once", {
  log <- new.env()
  log$seen <- NULL
  real <- .fsss_record_vec
  local_mocked_bindings(.fsss_record_vec = function(url, ...) {
    log$seen <- c(log$seen, list(url))
    real(url, ...)
  })
  utf8 <- ib_str("http://h/", 0xc3, 0xa9, mark = "UTF-8")
  latin1 <- ib_str("http://h/", 0xe9, mark = "latin1")
  bytes <- ib_str("http://h/", 0xc3, 0xa9, mark = "bytes")
  u <- rep(c("http://a/", utf8, NA, latin1, bytes, "p"), 50L)
  for (args in sd_forms) {
    log$seen <- NULL
    do.call(serialize_url, c(list(u), args))
    expect_identical(log$seen, list(c("http://a/", utf8, NA, "p")))
  }
  # anyDuplicated() compares a matrix by row, so its attributes must be gone.
  log$seen <- NULL
  serialize_url(matrix(c("http://a/", "p", "http://a/", "p"), 2L))
  expect_identical(log$seen, list(c("http://a/", "p")))
  # Nothing repeats: the rows go through as they came.
  log$seen <- NULL
  serialize_url(c("http://b/", "http://a/"))
  expect_identical(log$seen, list(c("http://b/", "http://a/")))
})
