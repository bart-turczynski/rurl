# RFC 3492 encodes U+00E9 followed by 1015 or 1016 "a"s as these
# 1024- and 1025-octet A-labels. Only newer punycoder builds can also
# read the longer spelling as part of a mixed Unicode host.
wide_labels <- "cap_label_length" %in% names(formals(punycoder::host_normalize))
basic <- strrep("a", if (wide_labels) 1015:1016 else 1015L)
unicode <- paste0("\u00e9", basic)
ace <- paste0("xn--", basic, c("-9c1g", "-9f1g")[seq_along(basic)])

test_that("WHATWG maps long Unicode, ASCII and mixed hosts to ASCII", {
  hosts <- c(unicode, ace, paste0("\u00e9.", ace))
  expected <- paste0(c(ace, ace, paste0("xn--9ca.", ace)), ".com")
  urls <- paste0("http://", hosts, ".com/")
  parsed <- safe_parse_urls(urls, profile = "whatwg")
  expect_identical(parsed$host, expected)
  expect_identical(
    serialize_url(urls, url_standard = "whatwg"),
    paste0("http://", expected, "/")
  )
  expect_identical(
    get_parse_status(urls[1L], url_standard = "rfc3986"), "error"
  )
})

test_that("long genuine A-labels trigger only the DNS length facts", {
  dns <- c("domain-label-too-long", "domain-name-too-long")
  label <- ace[length(ace)]
  for (standard in c("whatwg", "rfc3986")) {
    diagnostics <- function(prefix) {
      get_url_diagnostics(
        paste0("http://", prefix, label, ".com/"), url_standard = standard
      )
    }
    expect_setequal(diagnostics(""), dns)
    expect_setequal(diagnostics("-x."), c(dns, "domain-hyphen-violation"))
    expect_setequal(diagnostics("_."), c(dns, "domain-std3-violation"))
    expect_true("domain-invalid-ace-label" %in% diagnostics("xn--a."))
    bad <- paste0("http://xn--", strrep("a", 1021L), "-.com/")
    expect_true(
      "domain-invalid-ace-label" %in%
        get_url_diagnostics(bad, url_standard = standard)
    )
  }
})

test_that("WHATWG conversion checks ACE input and respects the hard cap", {
  mixed <- paste0("\u00e9.", ace, ".xn--a")
  expect_true(all(is.na(rurl:::.whatwg_domain_to_ascii(mixed))))
  if (wide_labels) {
    # The A-labels are 16384 and 16385 octets, including the prefix.
    a <- strrep("a", 16374:16375)
    expect_identical(
      rurl:::.whatwg_domain_to_ascii(paste0("\u00e9", a)),
      c(paste0("xn--", a[1L], "-9t71l"), NA_character_)
    )

    # U+30000 followed by 10928 "a"s still fits punycoder's 31-bit
    # Punycode arithmetic. One more "a" overflows the first delta.
    tail_a <- strrep("a", 10928:10929)
    encoded <- paste0("xn--", tail_a, c("-pn63046o", "-f169146o"))
    expect_identical(
      rurl:::.whatwg_domain_to_ascii(paste0(intToUtf8(0x30000L), tail_a)),
      c(encoded[1L], NA_character_)
    )
    expect_identical(
      rurl:::.ace_label_table(as.list(encoded))$invalid, encoded[2L]
    )
  }
})
