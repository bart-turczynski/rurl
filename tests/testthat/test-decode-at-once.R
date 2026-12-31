skip_on_cran() # test-cran-core.R says why

# Undecodable octets and percent-triplets are worked out for a whole string at
# once: what comes out, and that a long run takes seconds (#155).

octets <- function(...) {
  x <- rawToChar(as.raw(c(...)))
  Encoding(x) <- "UTF-8"
  x
}

test_that("undecodable octets become what stringi's decoder makes of them", {
  # At least one octet from each class that the decoder tells apart.
  class <- c(0x41, 0x80, 0x8f, 0x90, 0x9f, 0xa0, 0xbf, 0xc1, 0xc2, 0xe0, 0xe1,
             0xed, 0xef, 0xf0, 0xf1, 0xf4, 0xf5, 0xff)
  grid <- as.matrix(expand.grid(rep(list(class), 3L)))
  three <- vapply(asplit(grid, 1L), octets, "", USE.NAMES = FALSE)
  x <- c(
    NA, "", three,
    # A fourth octet, for the sequences of four and what follows them.
    paste0(octets(0xf0), three), paste0(octets(0xf1), three),
    paste0(octets(0xf4), three)
  )
  want <- suppressWarnings(stringi::stri_enc_toutf8(x, validate = TRUE))
  got <- .utf8_decode_replacing(x)
  expect_identical(got, want)
  expect_identical(Encoding(got), Encoding(want))
})

test_that("a triplet decodes by what stands around it", {
  decode <- .path_decode_readable_one
  expect_identical(decode("%C3%A9%c3/%a9%E2%82%ac"), "\u00e9%C3/%A9\u20ac")
  expect_identical(decode("%f0%9f%98%80%ed%a0%80"), "\U1f600%ED%A0%80")
  expect_identical(decode("%c3%41%a9%7e%2f"), "%C3A%A9~%2f")
  # The second octet stands there as itself, so no sequence of triplets.
  expect_identical(decode(paste0("%c3", octets(0xa9))),
                   paste0("%C3", octets(0xa9)))
  expect_identical(decode("%%41%41"), "%%41A")
  expect_identical(decode("%4%31%31"), "%4%311")
  expect_identical(decode("%00%25"), "%00%25")
  expect_identical(.path_decode_non_ascii_one("%41%c3%a9%ff%2f"),
                   "%41\u00e9%FF%2f")
})

test_that("a long run of undecodable octets decodes in seconds", {
  n <- 5e5
  expect_lt(
    cpu_seconds(out <- .utf8_decode_replacing(strrep(octets(0xff), n))), 5
  )
  expect_identical(out, strrep("\ufffd", n))
})

test_that("a long run of triplets decodes in seconds", {
  n <- 7.5e5
  run <- strrep("%26%41", n)
  expect_lt(cpu_seconds(out <- .path_decode_readable_one(run)), 5)
  expect_identical(out, strrep("%26A", n))
})
