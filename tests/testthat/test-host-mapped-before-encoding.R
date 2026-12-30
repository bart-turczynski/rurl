# Under "rfc3986" a host may hold percent-encoded UTF-8. RFC 3986 section 3.2.2
# sends such a name to IDNA before a lookup, and UTS #46 section 4 maps a name
# before it encodes it, so that a host in its ASCII or Unicode form is the name
# that the `domain` column comes from (#118).

rfc <- function(host, encoding = "idna") {
  safe_parse_urls(
    paste0("http://", host, "/"), url_standard = "rfc3986",
    host_encoding = encoding
  )[c("host", "domain")]
}

test_that("an encoded host is mapped and then encoded", {
  host <- c(
    "b%C3%9Ccher.de", "evil%E3%80%82com", "%EF%BC%A1.de", "a%C2%ADb.de",
    "fa%C3%9F.de", "xn--bcher%EF%BC%8Dkva.de"
  )
  ascii <- c(
    "xn--bcher-kva.de", "evil.com", "a.de", "ab.de", "xn--fa-hia.de",
    "xn--bcher-kva.de"
  )
  expect_identical(rfc(host), data.frame(host = ascii, domain = ascii))
  text <- c(
    "b\u00fccher.de", "evil.com", "a.de", "ab.de", "fa\u00df.de",
    "b\u00fccher.de"
  )
  expect_identical(
    rfc(host, "unicode"), data.frame(host = text, domain = text)
  )
  expect_identical(rfc(host, "keep")$host[1:2], host[1:2])
})

test_that("a host that UTS #46 refuses stays as written", {
  host <- c(
    "xn--zz%C3%BC.de", "xn--a.%C3%9C.de", "%CC%80a.de", "a%2Fb.com",
    "evil.com%EF%BC%8F.good.test"
  )
  for (encoding in c("idna", "unicode")) {
    expect_identical(rfc(host, encoding)$host, host, info = encoding)
  }
})

test_that("a name that maps to no host, or to an address, stays as written", {
  # U+FF02 maps to a quotation mark, U+FF40 to a backtick, and U+FF10 to U+FF19
  # to the digits (RFC 3986 section 3.2.2).
  host <- c(
    "a%EF%BC%82b.com", "a%EF%BD%80b.com", "%EF%BC%91%EF%BC%92%EF%BC%97.0.0.1",
    "%EF%BC%91%EF%BC%92%EF%BC%97.1", "a.%EF%BC%91"
  )
  for (encoding in c("idna", "unicode")) {
    expect_identical(rfc(host, encoding)$host, host, info = encoding)
  }
  expect_identical(
    rfc(c("%EF%BC%91.com", "a%EF%BC%BFb.com"))$host, c("1.com", "a_b.com")
  )
})

test_that("host and domain name one site on every encoded fixture host", {
  vectors <- utils::read.csv(
    test_path("fixtures", "external-url-vectors.csv"), encoding = "UTF-8"
  )
  # Characters that UTS #46 maps or drops, in and before a registrable domain.
  mapped <- vapply(
    c(0xC0:0xD6, 0x391:0x3A1, 0x410:0x42F, 0xFF21:0xFF3A, 0x3002, 0xFF0E,
      0xFF61, 0xFB01, 0x2460, 0xAD, 0x200B, 0xDF, 0x130),
    intToUtf8, ""
  )
  url <- unique(c(
    parse_corpus_urls(), unlist(vectors[vapply(vectors, is.character, NA)]),
    sprintf("http://a%sb.de/", mapped),
    sprintf("https://www.%s.B\u00dccher.co.uk./", mapped)
  ))
  url <- url[!is.na(url) & validUTF8(url)]
  # "rfc3986" reads no host typed beyond ASCII, only its encoded spelling.
  url <- unique(vapply(url, .web_escape_high_bytes, "", USE.NAMES = FALSE))
  host <- safe_parse_urls(url, url_standard = "rfc3986")$host
  url <- url[!is.na(host) & grepl("%", host, fixed = TRUE)]
  expect_gt(length(url), 200L)
  for (encoding in c("idna", "unicode")) {
    x <- safe_parse_urls(
      url, url_standard = "rfc3986", host_encoding = encoding
    )
    if (encoding == "idna") {
      # The ASCII form is a host of the same kind.
      expect_identical(
        get_host_type(paste0("http://", x$host, "/"), url_standard = "rfc3986"),
        get_host_type(url, url_standard = "rfc3986")
      )
    }
    x <- x[!is.na(x$domain), ]
    expect_gt(nrow(x), 200L)
    ends <- endsWith(paste0(".", x$host), paste0(".", x$domain))
    expect_identical(x$original_url[!ends], character(0), info = encoding)
  }
})

test_that("the checks of an encoded host are those of the name it holds", {
  check <- function(host) {
    check_hosts(paste0("http://", host, "/"), url_standard = "rfc3986")
  }
  twice <- check("a.com.%E3%80%82")
  expect_false(twice$web)
  expect_false(twice$dns)
  expect_true("domain-empty-label" %in% twice$reasons[[1L]])

  fine <- check(c("xn--bcher%EF%BC%8Dkva.example.com", "b%C3%BCcher.de"))
  expect_true(all(fine$web, fine$dns, fine$seo))
  expect_identical(lengths(fine$reasons), c(0L, 0L))

  tokens <- function(host) {
    get_url_diagnostics(
      paste0("http://", host, "/"), url_standard = "rfc3986"
    )[[1L]]
  }
  # What the name breaks is still told.
  expect_identical(tokens("a%2Fb.com"), "domain-std3-violation")
  expect_identical(tokens("a%E3%80%82xn--a.de"), "domain-invalid-ace-label")
  expect_identical(tokens("%E9.de"), "domain-std3-violation")
})

test_that("cleaning reads the name that the host ends up with", {
  clean <- function(host, encoding, ...) {
    out <- get_clean_url(
      paste0("http://", host, "/"), url_standard = "rfc3986",
      host_encoding = encoding, ...
    )
    substr(out, 8L, nchar(out) - 1L)
  }
  # punycoder 1.3.0 and older refuse a last label that maps to nothing. The
  # host then has no other spelling than its own.
  empty_last <- punycoder_keeps_empty_labels()
  # U+3002 maps to a dot, U+00AD to nothing and U+FF37 to "w".
  suffix <- c(
    "co.uk%E3%80%82", "kobe.jp%E3%80%82", if (empty_last) "co.uk.%C2%AD"
  )
  own <- c("www2.co.uk%E3%80%82", "www.kobe%E3%80%82jp")
  apex <- c("example.com%E3%80%82", "example%E3%80%82co.uk")
  wide <- c("%EF%BC%B7ww2.example.com", "%EF%BC%B7ww.example.com")
  for (www in c("add", "if_no_subdomain")) {
    # `www.co.uk` is somebody's domain, not a part of `co.uk`.
    expect_identical(
      clean(c(suffix, own), "idna", www_handling = www),
      c("co.uk.", "kobe.jp.", if (empty_last) "co.uk.", "www2.co.uk.",
        "www.kobe.jp")
    )
    expect_identical(clean(c(suffix, own), "keep", www_handling = www),
                     c(suffix, own))
    expect_identical(
      clean(apex, "idna", www_handling = www),
      c("www.example.com.", "www.example.co.uk")
    )
    expect_identical(clean(apex, "keep", www_handling = www),
                     paste0("www.", apex))
    expect_identical(clean(wide, "idna", www_handling = www),
                     rep("www.example.com", 2L))
    # "keep" changes no triplet, and adds no second "www.".
    expect_identical(clean(wide, "keep", www_handling = www), wide)
  }
  expect_identical(clean(wide, "idna", www_handling = "strip"),
                   rep("example.com", 2L))
  expect_identical(clean(wide, "keep", www_handling = "strip"), wide)
  expect_identical(
    clean("www.b%C3%9Ccher.de", "keep", www_handling = "strip"),
    "b%C3%9Ccher.de"
  )
  if (empty_last) {
    # Nothing would be left without the "www.".
    expect_identical(
      clean("www.%C2%AD", "keep", www_handling = "strip"), "www.%C2%AD"
    )
  }
  expect_identical(
    clean("x.a%E3%80%82b.example.com", "keep", subdomain_levels_to_keep = 2),
    "a%E3%80%82b.example.com"
  )
  expect_identical(
    clean("x.%EF%BC%B7ww.example.com", "idna", www_handling = "strip",
          subdomain_levels_to_keep = 1),
    "example.com"
  )
})

test_that("an encoded name of this machine stays, and no host becomes it", {
  url <- c("file://www.local%C2%ADhost/a", "file://local%C2%ADhost/a")
  clean <- function(www, encoding) {
    get_clean_url(url, url_standard = "rfc3986", scheme_acceptance = "web",
                  host_encoding = encoding, www_handling = www)
  }
  for (www in c("add", "strip")) {
    expect_identical(clean(www, "keep"), url, info = www)
    expect_identical(
      clean(www, "idna"),
      c("file://www.localhost/a", "file://localhost/a"), info = www
    )
  }
})

test_that("domain and subdomain come from the mapped name", {
  # The third: see the test above.
  asked <- seq_len(if (punycoder_keeps_empty_labels()) 3L else 2L)
  host <- c(
    "a.example.com%E3%80%82", "a.b%C3%9Ccher.de", "a.example.com.%C2%AD"
  )[asked]
  url <- paste0("http://", host, "/")
  domain <- c("example.com.", "b\u00fccher.de", "example.com.")[asked]
  expect_identical(get_domain(url, url_standard = "rfc3986"), domain)
  expect_identical(
    get_tld(url, url_standard = "rfc3986"), c("com.", "de", "com.")[asked]
  )
  expect_identical(get_host_type(url, url_standard = "rfc3986"),
                   rep("domain", length(asked)))
  expect_identical(
    get_subdomain(url, url_standard = "rfc3986"), rep("a", length(asked))
  )
  expect_identical(
    get_subdomain(
      paste0("http://", c(
        "a%E3%80%82b.example.com", "%EF%BC%B7ww.example.com",
        "%C3%9C.example.com"
      )),
      url_standard = "rfc3986"
    ),
    c("a.b", NA, "\u00fc")
  )
  # An `xn--` label that the host spells stays, whatever dot is before it.
  expect_identical(
    get_domain(
      paste0("http://a", c(".", "%E3%80%82"), "xn--bcher-kva.de/"),
      url_standard = "rfc3986"
    ),
    rep("xn--bcher-kva.de", 2L)
  )
})
