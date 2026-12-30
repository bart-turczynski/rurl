skip_on_cran() # test-cran-core.R says why

# The time for a long host grows with its length, and a long string gives what
# its short pieces give.

mark_pair <- "\u0301\u0316"

# Whether `f` takes about twice as long on `make(2 * n)` as on `make(n)`. The
# limit is wide, so that a busy machine doesn't decide.
expect_linear <- function(f, make, n) {
  once <- make(n)
  twice <- make(2 * n)
  short <- min(cpu_seconds(f(once)), cpu_seconds(f(once)))
  long <- min(cpu_seconds(f(twice)), cpu_seconds(f(twice)))
  expect_lt(long, 3 * short + 0.5)
}

test_that("a host twice as long takes about twice as long", {
  host <- function(n) paste0("http://", strrep("\u00fc", n), "/")
  expect_linear(get_host, host, 250000)
  expect_linear(.ascii_tolower, function(n) strrep("\u00fc", n), 250000)
  expect_linear(.ascii_toupper, function(n) strrep("\u00fc", n), 250000)
})

test_that("a host with many combining marks takes time by its length", {
  marks <- function(n) paste0("a", strrep(mark_pair, n))
  expect_linear(.normalize_and_punycode_vec, marks, 32768)
  labels <- function(n) {
    strrep(paste0("a", strrep(mark_pair, 2048), "."), n)
  }
  expect_linear(.normalize_and_punycode_vec, labels, 16)
})

test_that("a long string changes its ASCII letters and nothing else", {
  piece <- "aZ@[`{\u00dc\u0130\u212a\ufeff\U1f600"
  lower <- "az@[`{\u00dc\u0130\u212a\ufeff\U1f600"
  upper <- "AZ@[`{\u00dc\u0130\u212a\ufeff\U1f600"
  # 20 octets each: 1,000 and 1,020 are the two sides of the change of method.
  for (n in c(1L, 50L, 51L, 5000L)) {
    expect_identical(.ascii_tolower(strrep(piece, n)), strrep(lower, n))
    expect_identical(.ascii_toupper(strrep(piece, n)), strrep(upper, n))
  }
  x <- c(a = "Ab", b = strrep(piece, 100L), c = NA, d = "",
         e = strrep("Ab", 999L))
  expect_identical(
    .ascii_tolower(x),
    c(a = "ab", b = strrep(lower, 100L), c = NA, d = "",
      e = strrep("ab", 999L))
  )
})

test_that("a long string keeps its encoding mark", {
  for (mark in c("latin1", "bytes", "UTF-8", "unknown")) {
    x <- strrep("A\xfcz", 500L)
    want <- strrep("a\xfcz", 500L)
    Encoding(x) <- Encoding(want) <- mark
    got <- .ascii_tolower(x)
    expect_identical(charToRaw(got), charToRaw(want))
    expect_identical(Encoding(got), Encoding(x))
  }
  short <- "A\xfc"
  Encoding(short) <- "bytes"
  expect_identical(charToRaw(.ascii_tolower(short)), charToRaw("a\xfc"))
  expect_identical(Encoding(.ascii_tolower(short)), "bytes")
})

test_that("only a label that punycoder refuses goes without an answer", {
  encode <- function(x) {
    tryCatch(punycoder::puny_encode(x, strict = FALSE),
             error = function(e) NA_character_)
  }
  # Four code points that NFC joins into one, the most there are.
  joined <- "\u03b1\u0313\u0300\u0345"
  hosts <- c(
    strrep(joined, c(255L, 1024L, 2048L, 2049L)),
    paste0("a", strrep(mark_pair, c(4095L, 4096L))),
    strrep("a", c(1024L, 16384L, 16385L)),
    strrep("\U1f600", 4097L),
    strrep("b\u00fc.", 5000L),
    paste0(strrep("b\u00fc.", 5000L), strrep("\u0316", 8193L), ".test")
  )
  nfc <- stringi::stri_trans_nfc(hosts)
  want <- vapply(nfc, encode, "", USE.NAMES = FALSE)
  expect_identical(.normalize_and_punycode_vec(hosts), want)
  skipped <- .has_unencodable_label(hosts)
  expect_identical(which(skipped), c(4L, 6L, 9L, 10L, 12L))
  expect_true(all(is.na(want[skipped])))
  # An answer for a host of 20,000 octets whose labels are short.
  expect_identical(want[11L], strrep("xn--b-eha.", 5000L))
})
