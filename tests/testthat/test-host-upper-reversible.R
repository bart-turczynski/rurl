# `case_handling = "upper"` shows a host in capitals. Some letters have no
# capital of their own: U+00DF becomes "SS" and U+017F "S", which name another
# host. Such a letter stays as it is (#110). UTS #46 maps a capital back to the
# same letter wherever the lower case of the capital is that letter.

.kept_letters <- c(
  sharp_s = "\u00df", long_s = "\u017f", dotless_i = "\u0131",
  final_sigma = "\u03c2", ligature = "\ufb01", capital_sharp_s = "\u1e9e"
)

test_that("a letter without a capital of its own stays as it is", {
  name <- paste0("a", .kept_letters, "z")
  expect_identical(.host_upper_vec(name), paste0("A", .kept_letters, "Z"))
})

test_that("other letters get their capital, whatever stands beside them", {
  expect_identical(
    .host_upper_vec(c(
      "b\u00fccher.example", "\u0430\u043a.\u0441\u0440\u0431",
      "\u03bf\u03b4\u03bf\u03c3.gr", "xn--fa-hia.de", "", NA
    )),
    c(
      "B\u00dcCHER.EXAMPLE", "\u0410\u041a.\u0421\u0420\u0411",
      "\u039f\u0394\u039f\u03a3.GR", "XN--FA-HIA.DE", "", NA
    )
  )
  # A mark or a letter with no case changes nothing around it.
  expect_identical(
    .host_upper_vec(c("\u05d0\u4e2da\u0308", "\ufeff\u00fc")),
    c("\u05d0\u4e2dA\u0308", "\ufeff\u00dc")
  )
})

test_that("a host that is no UTF-8 gets ASCII capitals and no warning", {
  host <- c("a\xffz", "b\u00fc")
  expect_no_warning(out <- .host_upper_vec(host))
  expect_identical(charToRaw(out[1L]), as.raw(c(0x41, 0xff, 0x5a)))
  expect_identical(out[2L], "B\u00dc")
})

test_that("a clean URL in capitals names the same host (#110)", {
  url <- c(
    "http://xn--fa-hia.de/", "http://fa\u00df.de/",
    "http://b\u00fccher.example/", "https://xn--nxasmm1c.gr/"
  )
  clean <- get_clean_url(url, host_encoding = "unicode",
                         case_handling = "upper")
  expect_identical(clean, c(
    "HTTP://FA\u00df.DE/", "HTTP://FA\u00df.DE/",
    "HTTP://B\u00dcCHER.EXAMPLE/",
    "HTTPS://\u0392\u038c\u039b\u039f\u03c2.GR/"
  ))
  expect_identical(get_host(clean), get_host(url))
})

test_that("the host column in capitals names the same host (#110)", {
  # The Unicode form is the mapped one, where U+017F is an "s" (#118).
  url <- c("file://localho%C5%BFt/a", "http://fa%C3%9F.de/",
           "http://b%C3%BCcher.de/")
  parts <- safe_parse_urls(url, profile = "rfc-syntax",
                           host_encoding = "unicode", case_handling = "upper")
  expect_identical(
    parts$host, c("LOCALHOST", "FA\u00df.DE", "B\u00dcCHER.DE")
  )
})
