skip_on_cran()

# RURL-ndwnalfe: under `protocol_handling = "none"` a scheme-less input is
# presented without a scheme. A scheme-less `host:port` input
# (`example.com:8080` reads as a scheme token, since the scheme grammar admits a
# dot) parses as http, as every other scheme-less host does, and must present
# scheme-less too.
# The `scheme` column keeps the inferred "http" (RURL-uxkksgtu).

host_port_inputs <- c("example.com:8080/a", "example.com:8080",
                      "localhost:3000", "EXAMPLE.com:80/")

test_that("a scheme-less host:port input gains no scheme under \"none\"", {
  # Under WHATWG. RFC 3986 reads a scheme (section 3.1, RUL-047).
  expected <- list(
    keep = c("example.com:8080/a", "example.com:8080/", "localhost:3000/",
             "example.com:80/"),
    exclude = c("example.com/a", "example.com/", "localhost/", "example.com/")
  )
  for (pt in c("keep", "exclude")) {
    none <- safe_parse_urls(host_port_inputs, scheme_acceptance = "web",
                            scheme_policy = "infer",
                            protocol_handling = "none", port_handling = pt)
    keep <- safe_parse_urls(host_port_inputs, scheme_acceptance = "web",
                            scheme_policy = "infer",
                            protocol_handling = "keep", port_handling = pt)
    expect_identical(none$clean_url, expected[[pt]], info = pt)
    # Exactly the inferred `http://` comes off the keep presentation.
    expect_identical(paste0("http://", none$clean_url), keep$clean_url,
                     info = pt)
    # The record is the inferred parse, as before.
    expect_identical(none$scheme, rep("http", 4L), info = pt)
    expect_identical(none$parse_status, keep$parse_status, info = pt)
  }
})

test_that("the ticket's two rows both present scheme-less", {
  expect_identical(
    safe_parse_urls(c("example.com:8080/a", "example.com/a"),
                    scheme_policy = "infer",
                    protocol_handling = "none")$clean_url,
    c("example.com/a", "example.com/a")
  )
  expect_identical(
    safe_parse_urls(c("example.com:8080/a", "example.com/a"),
                    scheme_policy = "infer", protocol_handling = "none",
                    port_handling = "keep")$clean_url,
    c("example.com:8080/a", "example.com/a")
  )
})

test_that("safe_parse_url() presents host:port scheme-less too", {
  expect_identical(safe_parse_url(host_port_inputs[1],
                                  scheme_policy = "infer",
                                  scheme_acceptance = "web",
                                  protocol_handling = "none")$clean_url,
                   "example.com/a")
})

test_that("inputs that spell a scheme keep it under \"none\"", {
  x <- c("http://example.com:8080/a", "https://example.com:8443/a",
         "ftp://h:21/")
  for (std in c("whatwg", "rfc3986")) {
    for (pt in c("keep", "exclude")) {
      none <- safe_parse_urls(x, url_standard = std, port_handling = pt,
                              protocol_handling = "none")
      keep <- safe_parse_urls(x, url_standard = std, port_handling = pt,
                              protocol_handling = "keep")
      expect_identical(none$clean_url, keep$clean_url, info = paste(std, pt))
      # A scheme-less host without a port was already presented scheme-less.
      bare <- safe_parse_urls("example.com/a", url_standard = std,
                              scheme_policy = "infer", port_handling = pt,
                              protocol_handling = "none")
      expect_identical(bare$clean_url, "example.com/a", info = paste(std, pt))
    }
  }
  # Under RFC 3986 general acceptance `example.com:` IS the scheme (section
  # 3.1): the row is scheme-bearing and keeps it.
  expect_identical(
    safe_parse_urls(host_port_inputs[1:2], url_standard = "rfc3986",
                    scheme_acceptance = "general",
                    protocol_handling = "none")$clean_url,
    c("example.com:8080/a", "example.com:8080")
  )
  # An opaque general-acceptance row is not a host:port and keeps its scheme.
  expect_identical(
    safe_parse_urls("urn:a:1", scheme_acceptance = "general",
                    protocol_handling = "none")$clean_url,
    "urn:a:1"
  )
})

# `http:8080` is flagged host:port too, but on the RFC 3986 general route the
# parse reads `http` as its scheme and `8080` as a rootless path (section 3).
# Nothing was inferred, so "none" keeps the spelled scheme.
spelled_digit_inputs <- c("http:8080", "https:443/x", "HTTP:80", "http:80/a")

test_that("an http:<digits> row keeps its spelled scheme under \"none\"", {
  for (sp in c("infer", "require")) {
    for (pt in c("keep", "exclude")) {
      none <- safe_parse_urls(spelled_digit_inputs, url_standard = "rfc3986",
                              scheme_acceptance = "general",
                              scheme_policy = sp, port_handling = pt,
                              protocol_handling = "none")
      keep <- safe_parse_urls(spelled_digit_inputs, url_standard = "rfc3986",
                              scheme_acceptance = "general",
                              scheme_policy = sp, port_handling = pt,
                              protocol_handling = "keep")
      info <- paste(sp, pt)
      expect_identical(none$clean_url,
                       c("http:8080", "https:443/x", "http:80", "http:80/a"),
                       info = info)
      expect_identical(none$clean_url, keep$clean_url, info = info)
    }
  }
  expect_identical(
    safe_parse_urls(spelled_digit_inputs, profile = "rfc-syntax",
                    protocol_handling = "none")$clean_url,
    c("http:8080", "https:443/x", "HTTP:80", "http:80/a")
  )
})

# Over the fixture corpora, a row whose input spells its parsed scheme presents
# exactly its keep form under "none", and so does a `//host` row (#165). No
# other row presents a scheme.
test_that("\"none\" presents no scheme that inference added", {
  skip_if_not_installed("jsonlite")
  ext_path <- testthat::test_path("fixtures", "external-url-vectors.csv")
  txt <- rawToChar(readBin(ext_path, "raw", file.size(ext_path)))
  Encoding(txt) <- "UTF-8"
  fx <- utils::read.csv(
    text = txt, stringsAsFactors = FALSE, colClasses = "character",
    na.strings = "NA", encoding = "UTF-8"
  )
  ext <- vapply(fx$input_json[fx$runnable == "yes"], jsonlite::fromJSON,
                character(1), USE.NAMES = FALSE)
  x <- unique(c(parse_corpus_urls(), ext, host_port_inputs,
                spelled_digit_inputs, "ftp:21", "HTTPS:8443/p", "foo:8080",
                "localhost:80"))
  # The WHATWG basic URL parser drops ASCII tab/newline anywhere and C0 or
  # space at either end before it reads the scheme.
  bare <- gsub("[\t\n\r]", "", x, useBytes = TRUE)
  bare <- sub("^[\001-\040]+", "", bare, useBytes = TRUE)
  grid <- expand.grid(std = c("whatwg", "rfc3986"), sa = c("web", "general"),
                      sp = c("infer", "require"), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]
    keep <- safe_parse_urls(x, url_standard = g$std, scheme_acceptance = g$sa,
                            scheme_policy = g$sp)
    none <- safe_parse_urls(x, url_standard = g$std, scheme_acceptance = g$sa,
                            scheme_policy = g$sp, protocol_handling = "none")
    pre <- paste0(keep$scheme, ":")
    written <- !is.na(keep$scheme) &
      rurl:::.ascii_tolower(substring(bare, 1L, nchar(pre))) == pre
    spelled <- !is.na(bare) & (written | startsWith(bare, "//"))
    info <- paste(g$std, g$sa, g$sp)
    expect_identical(none$clean_url[spelled], keep$clean_url[spelled],
                     info = info)
    web_present <- !is.na(none$clean_url) &
      grepl("^https?://", none$clean_url)
    expect_false(any(web_present & !spelled), info = info)
  }
})

# RFC 3986 section 4.2: `//example.com/a` names a host, `example.com/a` a path
# only. ?get_clean_url gives the first one an `http://`, and "none" leaves off
# only the one that inference added (#165).
test_that("\"none\" keeps the http:// of a //host reference", {
  url <- c("//example.com/a", "example.com/a", "//h.test:80/", "///p")
  want <- c("http://example.com/a", "example.com/a", "http://h.test/",
            "http:///p")
  for (policy in c("require", "infer")) {
    clean <- function(url, ...) {
      get_clean_url(url, url_standard = "rfc3986", scheme_policy = policy,
                    protocol_handling = "none", ...)
    }
    # Inference reads a host in both rows, so it takes its `http://` off again.
    expect_identical(clean(url), want, info = policy)
    expect_identical(clean(clean(url)), want, info = policy)
    expect_identical(clean(url[1L], scheme_acceptance = "web"), want[1L],
                     info = policy)
  }
  # A scheme that the caller supplies stays, as before.
  for (std in c("whatwg", "rfc3986")) {
    expect_identical(
      get_clean_url("//example.com/a", url_standard = std,
                    scheme_relative_handling = "https",
                    protocol_handling = "none"),
      "https://example.com/a", info = std
    )
  }
})
