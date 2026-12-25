# Decoding never makes a triplet that the input does not have (#95). WHATWG
# percent-decode is one pass (URL Standard section 1.3): in `%2%65` the first
# "%" is a "%", so the text `%2e` is right as text, but in a URL it is a dot.
# The readable forms are put back into a URL, so they leave such a triplet
# encoded.

cut_off <- c(
  "%2%65", "a/%2%65%2%65/b", "%%32%35", "%%325", "%2%46", "%%41", "%a%62%63"
)

test_that("path_encoding = 'decode' leaves a triplet behind a cut-off one", {
  url <- paste0("http://h.test/", cut_off)
  want <- c(
    "/%2%65", "/a/%2%65%2%65/b", "/%%325", "/%%325", "/%2%46", "/%%41",
    "/%a%62c"
  )
  expect_identical(get_path(url, path_encoding = "decode"), want)
  clean <- get_clean_url(url, path_encoding = "decode")
  expect_identical(clean, paste0("http://h.test", want))
  # Reading it again changes nothing.
  expect_identical(get_clean_url(clean, path_encoding = "decode"), clean)
})

test_that("get_query() does the same, and the list form gives the text", {
  url <- "http://h.test/?q=%2%36&%2%365=%%32%35"
  want <- "q=%2%36&%2%365=%%325"
  expect_identical(get_query(url), want)
  expect_identical(get_query(url, sort_params = TRUE), "%2%365=%%325&q=%2%36")
  expect_identical(
    get_query(url, format = "list")[[1L]], list(q = "%26", `%265` = "%25")
  )
})

test_that("format_url() shows such a triplet as written", {
  want <- c(
    "/%2%65", "/a/%2%65%2%65/b", "/%%325", "/%%325", "/%2%46", "/%%41",
    "/%a%62c"
  )
  for (delimiter in c("/", "/?q=", "/#")) {
    expect_identical(
      format_url(paste0("foo://h.test", delimiter, cut_off)),
      paste0("foo://h.test", delimiter, sub("^/", "", want))
    )
  }
  # A stray % holds back nothing else.
  expect_identical(
    format_url("http://h.test/%%C3%A9/%2z%41/%25%34%31/100%/%41"),
    "http://h.test/%\u00e9/%2zA/%2541/100%/A"
  )
})

test_that("a stray % holds back nothing else", {
  expect_identical(
    get_path(
      c(
        "http://h.test/%%7Ea", "http://h.test/%2z%41",
        "http://h.test/%25%34%31", "http://h.test/100%/%41"
      ),
      path_encoding = "decode"
    ),
    c("/%~a", "/%2zA", "/%2541", "/100%/A")
  )
})

test_that("no short path gains a triplet", {
  # Every sequence of four of these pieces.
  piece <- c("%", "2", "%32", "%65", "%25", "e", "/")
  grid <- expand.grid(rep(list(piece), 4L), stringsAsFactors = FALSE)
  path <- do.call(paste0, grid)
  decoded <- vapply(
    path, rurl:::.path_decode_readable_one, "", USE.NAMES = FALSE
  )
  # The text of a path is what one decoding pass gives. If the readable form
  # made a triplet, a pass over it would give another text.
  text <- vapply(path, rurl:::.pct_unescape_one, "", USE.NAMES = FALSE)
  expect_identical(
    vapply(decoded, rurl:::.pct_unescape_one, "", USE.NAMES = FALSE), text
  )
  shown <- rurl:::.format_escape(path)
  expect_identical(
    vapply(shown, rurl:::.pct_unescape_one, "", USE.NAMES = FALSE), text
  )
})

test_that("decoding many separate triplets takes linear time", {
  skip_on_cran()
  few <- strrep("%41/", 4000L)
  many <- strrep("%41/", 64000L)
  decode <- rurl:::.path_decode_readable_one
  expect_identical(decode(many), strrep("A/", 64000L))
  # 16 times the input: about 16 times the work, and 256 times if every triplet
  # copied what stands in front of it.
  base <- max(cpu_seconds(for (i in 1:5) decode(few)) / 5, 0.01)
  expect_lt(cpu_seconds(decode(many)) / base, 80)
})
