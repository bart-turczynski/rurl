# #112. Under `rfc3986` a host keeps its percent-encoding, and `host_encoding`
# decodes it for display. A character that UTS #46 maps to a delimiter stays
# encoded: a tool that normalizes the shown URL before it splits it would read
# another host (Python's CVE-2019-9636).

encoded <- function(cp) {
  vapply(cp, function(one) {
    octets <- as.integer(charToRaw(intToUtf8(one)))
    paste(sprintf("%%%02X", octets), collapse = "")
  }, character(1))
}
shown <- function(url, encoding, ...) {
  safe_parse_urls(
    url, url_standard = "rfc3986", host_encoding = encoding, ...
  )
}

test_that("a host with a look-alike of a delimiter stays as written", {
  cp <- .UTS46_DELIMITER_LOOKALIKES
  expect_length(unique(cp), 100L)
  hosts <- c(
    paste0("evil.com", encoded(cp), ".good.test"),
    paste0(encoded(cp), "good.test"),
    # Beside a character that would be decoded on its own.
    paste0("b%C3%BCcher", encoded(cp), ".test")
  )
  urls <- paste0("http://", hosts, "/p")
  for (encoding in c("keep", "idna", "unicode")) {
    rows <- shown(urls, encoding)
    expect_identical(rows$parse_status == "error", rep(FALSE, length(urls)))
    expect_identical(rows$host, hosts)
    expect_identical(rows$clean_url, urls)
  }
})

test_that("the known cases, on every route that shows a decoded host", {
  hosts <- c(
    "evil.com%EF%BC%8F.good.test", "evil.com%EF%BC%A0good.test",
    "evil.com%EF%BC%9A80.good.test", "evil.com%EF%BC%9Fgood.test",
    "evil.com%EF%BC%83good.test", "evil.com%E2%84%80good.test"
  )
  for (scheme in c("http", "ftp", "file")) {
    urls <- paste0(scheme, "://", hosts, "/p")
    for (encoding in c("idna", "unicode")) {
      expect_identical(shown(urls, encoding)$host, hosts)
      expect_identical(shown(urls, encoding)$clean_url, urls)
      expect_identical(
        get_host(urls, url_standard = "rfc3986", host_encoding = encoding),
        hosts
      )
    }
  }
  seo <- get_clean_url(
    paste0("http://", hosts, "/"), profile = "seo", url_standard = "rfc3986"
  )
  expect_identical(seo, paste0("https://", hosts))
  # WHATWG refuses such a host.
  expect_identical(
    get_host(paste0("http://", hosts, "/")), rep(NA_character_, length(hosts))
  )
})

test_that("other characters are still decoded", {
  # U+FF41 maps to the letter a (#118), U+226E is the same character after NFKC, and
  # U+2044 is a slash to the eye alone: UTS #46 maps it to itself.
  hosts <- c("b%C3%BCcher.test", "%EF%BD%81.test", "a%E2%81%84b.test")
  urls <- paste0("http://", hosts, "/")
  expect_identical(
    shown(urls, "unicode")$host,
    c("b\u00fccher.test", "a.test", "a\u2044b.test")
  )
  expect_false(any(grepl("%", shown(urls, "idna")$host, fixed = TRUE)))
})

test_that("the list holds every code point that UTS #46 maps so", {
  # It asks about each code point, and a later Unicode version may add one.
  skip_on_cran()
  cp <- c(0x80:0xD7FF, 0xE000:0xFFFD, 0x10000:0x1FBFF)
  char <- vapply(cp, intToUtf8, character(1))
  forbidden <- "[\\x01-\\x20\\x7F#%/:<>?@\\[\\]\\\\^|]"
  mapped <- .normalize_without_dns_length(paste0("a", char))
  by_map <- !is.na(mapped) &
    grepl(forbidden, mapped, perl = TRUE, useBytes = TRUE)
  # Arabic letters with a space between them break the Bidi rule, so punycoder
  # gives no mapping for U+FDFA and U+FDFB.
  expect_setequal(
    c(cp[by_map], 0xFDFA, 0xFDFB), .UTS46_DELIMITER_LOOKALIKES
  )
  nfkc <- stringi::stri_trans_nfkc(char)
  expect_setequal(
    cp[grepl(forbidden, nfkc, perl = TRUE, useBytes = TRUE)],
    .UTS46_DELIMITER_LOOKALIKES
  )
})
