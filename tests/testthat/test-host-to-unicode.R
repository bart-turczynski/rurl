# WHATWG URL section 3.3, "domain to Unicode": run UTS #46 ToUnicode, and "if an
# error was recorded, then return domain". So a host with an `xn--` label that
# is no A-label keeps its ASCII form under `host_encoding = "unicode"`; its
# decoded form names another host (`xn--evil-` decodes to `evil`) or none (#83).

uni_host <- function(url, ...) get_host(url, host_encoding = "unicode", ...)

# One host per reason for which ToUnicode records an error (UTS #46 section 4).
ace_errors <- c(
  "xn--evil-.test", # all ASCII once decoded (step 4)
  "127.0.0.xn--1-", # the same, and it would read as an address
  "xn--a_-.example",
  "xn--8i7caa.test", # "mapped": three fullwidth "w" (criterion 7)
  "xn--a.test", # "disallowed": U+0080
  "xn--osdj.test", # U+1164 U+115F, which are not "valid" either
  "xn--.test", # an empty payload
  "xn--zz.test", # does not decode
  "xn--xn---epa.test", # decodes to "xn--" and U+00E9 (criterion 4)
  "xn--0ug.com", # a joiner without its context (CheckJoiners)
  "1a.xn--4dbrk0ce" # the Bidi rule, broken by the other label (criterion 9)
)

test_that("a host with an error keeps its ASCII form", {
  url <- paste0("http://", ace_errors, "/")
  for (s in c("whatwg", "rfc3986")) {
    expect_identical(uni_host(url, url_standard = s), ace_errors, info = s)
  }
  # One bad label keeps the whole host as it is, good labels included.
  expect_identical(
    uni_host("http://xn--bcher-kva.xn--evil-.test/"),
    "xn--bcher-kva.xn--evil-.test"
  )
  # Repeated hosts, in any order, each get their own answer.
  mixed <- c("xn--bcher-kva", "xn--evil-", "a", "xn--evil-", "xn--bcher-kva")
  expect_identical(
    uni_host(paste0("http://", mixed, "/", seq_along(mixed))),
    c("b\u00fccher", "xn--evil-", "a", "xn--evil-", "b\u00fccher")
  )
})

test_that("the seo profile's clean URL names the host of its URL", {
  expect_identical(
    get_clean_url(paste0("http://", ace_errors, "/a"), profile = "seo"),
    paste0("https://", ace_errors, "/a")
  )
  # The www and subdomain steps come first, and the check reads their result.
  expect_identical(
    get_clean_url("http://www.xn--evil-.test/", profile = "seo"),
    "https://xn--evil-.test"
  )
})

test_that("every column and accessor that shows the Unicode host agrees", {
  url <- "http://xn--evil-.test/a"
  row <- safe_parse_urls(url, host_encoding = "unicode")
  expect_identical(row$host, "xn--evil-.test")
  expect_identical(row$clean_url, "http://xn--evil-.test/a")
  expect_identical(
    safe_parse_url(url, host_encoding = "unicode")$host, "xn--evil-.test"
  )
  expect_identical(
    resolve_url("/b", url, host_encoding = "unicode", output = "clean"),
    "http://xn--evil-.test/b"
  )
})

test_that("a host without an error is still decoded", {
  good <- c(
    `xn--bcher-kva.example` = "b\u00fccher.example",
    `XN--BCHER-KVA.example` = "b\u00fccher.example",
    `xn--a_-wia.example` = "a_\u00e4.example",
    `xn--4dbrk0ce` = "\u05d9\u05e9\u05e8\u05d0\u05dc",
    `-a.xn--fa-hia.example.` = "-a.fa\u00df.example.",
    # An empty label is no error without VerifyDnsLength (section 4.2 step 4).
    `xn--bcher-kva..example` = "b\u00fccher..example"
  )
  url <- paste0("http://", names(good), "/")
  for (s in c("whatwg", "rfc3986")) {
    expect_identical(uni_host(url, url_standard = s), unname(good), info = s)
  }
  # The profile that keeps the case as written keeps the basic string's.
  expect_identical(
    safe_parse_url(
      "http://XN--Bcher-kva.example/", profile = "rfc-syntax",
      host_encoding = "unicode"
    )$host,
    "B\u00fccher.example"
  )
})

test_that("an escaped rfc3986 host with an error keeps its source spelling", {
  # `b%C3%BCcher` decodes, but the host beside it does not, or it holds a
  # disallowed code point (U+0080).
  url <- c("http://b%C3%BCcher.xn--evil-/", "http://a%C2%80.test/")
  expect_identical(
    uni_host(url, url_standard = "rfc3986"),
    c("b%C3%BCcher.xn--evil-", "a%C2%80.test")
  )
})

test_that("format_url() shows no name that the host does not have", {
  ace <- c(
    "xn--evil-.test", "xn--8i7caa.test", "xn--a.test", "a.xn--xn---epa",
    "127.0.0.xn--1-", "xn--bcher-kva.xn--evil-"
  )
  url <- paste0("http://", ace, "/")
  expect_identical(as.character(format_url(url)), url)
  expect_identical(
    as.character(format_url("http://xn--bcher-kva.test/")),
    "http://b\u00fccher.test/  [host: xn--bcher-kva.test]"
  )
  # The host of a scheme that is not special is opaque (section 3.5).
  opaque <- "foo://xn--bcher-kva.test/"
  expect_identical(as.character(format_url(opaque)), opaque)
})

test_that("the Unicode host parses back to the same host", {
  labels <- c(
    "a", "1a", "-", "xn--", "xn--a", "xn--evil-", "xn--bcher-kva", "xn--0ug",
    "xn--4dbrk0ce", "xn--8i7caa", "xn--a_-wia", "xn--fa-hia", "xn--xn---epa",
    "xn--ls8h", "xn--mgba3gch31f060k", "xn--ab-j1t"
  )
  grid <- expand.grid(labels, labels, stringsAsFactors = FALSE)
  host <- get_host(paste0("http://", grid[[1L]], ".", grid[[2L]], "/"))
  expect_false(anyNA(host))
  shown <- uni_host(paste0("http://", host, "/"))
  expect_identical(get_host(paste0("http://", shown, "/")), host)
  expect_gt(sum(shown != host), 50L)
})

test_that("a label past punycoder's limit is not decoded", {
  long <- paste0("xn--", strrep("a", 20000L), ".test")
  expect_identical(uni_host(paste0("http://", long, "/")), long)
  # The limit is one for `xn--` labels; an ASCII label has none.
  ascii <- strrep("a", 20000L)
  expect_identical(
    uni_host(paste0("http://", ascii, ".xn--bcher-kva/")),
    paste0(ascii, ".b\u00fccher")
  )
})
