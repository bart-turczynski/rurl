skip_on_cran()

# RURL-uxkksgtu (standards-literal audit finding 6): `protocol_handling`
# answers one question only, "how is the scheme presented in `clean_url`?"
# (ADR 0010's axis table). Every other column is the parse of the input under
# the selected standard: the WHATWG URL Standard's scheme state keeps the
# scheme the input spells, a non-special scheme with no `//` has an opaque path
# and no host, and RFC 3986 section 3 puts an authority only after `//`.

test_that("a mailto: row under protocol_handling = \"https\" stays mailto:", {
  out <- safe_parse_urls(
    "mailto:user@example.com",
    url_standard = "whatwg", scheme_acceptance = "general",
    protocol_handling = "https"
  )
  expect_identical(out$parse_status, "ok")
  expect_identical(out$scheme, "mailto")
  expect_identical(out$host, NA_character_)
  expect_identical(out$user, NA_character_)
  expect_identical(out$path, "user@example.com")
  # Only http/https rows take the presented scheme: a mailto: URL is never
  # rewritten into an https: one.
  expect_identical(out$clean_url, "mailto:user@example.com")
})

test_that("the scheme column is the parsed scheme under any dial value", {
  x <- c("ftp://h/x", "HTTPS://example.com/", "x.com")
  for (ph in c("keep", "none", "strip", "http", "https")) {
    expect_identical(
      safe_parse_urls(x, protocol_handling = ph,
                      scheme_policy = "infer")$scheme,
      c("ftp", "https", "http"), info = ph
    )
  }
})

test_that("\"strip\" keeps the scheme column and the file: host rule", {
  out <- safe_parse_urls(
    c("HTTP://EXAMPLE.COM/", "file://localhost/x"),
    url_standard = "whatwg", protocol_handling = "strip"
  )
  expect_identical(out$scheme, c("http", "file"))
  expect_identical(out$parse_status, c("ok", "ok"))
  # `localhost` is the empty host of a file: URL; the column shows it as NA.
  expect_identical(out$host, c("example.com", NA_character_))
  expect_identical(out$path, c("/", "/x"))
  # clean_url still drops the scheme, which is all the dial may do.
  expect_identical(out$clean_url[1], "example.com/")
})

test_that("an ftp: row keeps ok-ftp under protocol_handling = \"strip\"", {
  expect_identical(
    safe_parse_urls("ftp://example.com",
                    protocol_handling = "strip")$parse_status,
    "ok-ftp"
  )
  v <- get_parse_verdicts("ftp://example.com", protocol_handling = "strip")
  expect_identical(v$layer2_policy_verdict, "admitted-ftp")
})

test_that("a non-special query keeps its special-query bytes under \"https\"", {
  out <- safe_parse_urls(
    "foo:/a?b'c",
    scheme_acceptance = "general", protocol_handling = "https"
  )
  expect_identical(out$scheme, "foo")
  expect_identical(out$query, "b'c")
  expect_identical(out$clean_url, "foo:/a?b'c")
})

test_that("general acceptance folds an http host case under \"strip\"", {
  out <- safe_parse_urls(
    "HTTP://Example.com/a",
    scheme_acceptance = "general", protocol_handling = "strip"
  )
  expect_identical(out$scheme, "http")
  expect_identical(out$host, "example.com")
  expect_identical(out$clean_url, "example.com/a")
})

test_that("http/https presentation still applies to http and https rows", {
  x <- c("http://example.com/a", "https://example.com/a", "example.com/a",
         "ftp://example.com/a", "mailto://h.example:8080/p")
  https <- safe_parse_urls(x, protocol_handling = "https",
                           scheme_acceptance = "general",
                           scheme_policy = "infer")
  expect_identical(
    https$clean_url,
    c("https://example.com/a", "https://example.com/a",
      "https://example.com/a", "ftp://example.com/a",
      # The surface default `port_handling = "exclude"` drops the port.
      "mailto://h.example/p")
  )
  expect_identical(https$scheme, c("http", "https", "http", "ftp", "mailto"))
  # The explicit `//` authority of a mailto: row is a real host, not masked.
  expect_identical(https$host[5], "h.example")
  http <- safe_parse_urls(x[1:2], protocol_handling = "http")
  expect_identical(http$clean_url,
                   c("http://example.com/a", "http://example.com/a"))
  expect_identical(http$scheme, c("http", "https"))
})

test_that("the seo bundle writes http and https input as https", {
  x <- c("http://www.Example.com/a/", "HTTPS://example.com:443/index.html?q=1",
         "http://example.com:443/a", "http://example.com:80/a",
         "http://bücher.example/p/", "example.com/x", "//host.example/p")
  expect_identical(
    safe_parse_urls(x, profile = "seo")$clean_url,
    c("https://example.com/a", "https://example.com",
      "https://example.com/a", "https://example.com/a",
      "https://bücher.example/p", NA,
      NA_character_) # SEO's HTTPS presentation cannot supply a missing base.
  )
})

test_that("edge inputs keep the keep-row record under every value", {
  x <- c("example.com", "//host.example/p", "HTTP://Example.com/a",
         "mailto://h.example:8080/p", NA, "", "ws://example.com/")
  for (sa in c("web", "general")) {
    for (srh in c("keep", "http", "https", "error")) {
      ref <- safe_parse_urls(x, protocol_handling = "keep",
                             scheme_relative_handling = srh,
                             scheme_acceptance = sa)
      ref$clean_url <- NULL
      for (ph in c("none", "strip", "http", "https")) {
        got <- safe_parse_urls(x, protocol_handling = ph,
                               scheme_relative_handling = srh,
                               scheme_acceptance = sa)
        got$clean_url <- NULL
        expect_identical(got, ref, info = paste(sa, srh, ph))
      }
    }
  }
  # ws: stays outside the explicit web allowlist.
  expect_identical(
    safe_parse_urls("ws://example.com/", protocol_handling = "https",
                    scheme_acceptance = "web")$parse_status,
    "error"
  )
})

# The invariant behind the ticket: over the fixture corpora, a non-default
# protocol_handling may move `clean_url` and nothing else. Re-introducing any
# read of the presented scheme in a classifier turns this red.
test_that("only clean_url moves with protocol_handling over the corpora", {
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
  x <- unique(c(parse_corpus_urls(), ext))
  for (std in c("whatwg", "rfc3986")) {
    for (sa in c("web", "general")) {
      ref <- safe_parse_urls(x, url_standard = std, scheme_acceptance = sa,
                             protocol_handling = "keep")
      ref_v <- get_parse_verdicts(x, url_standard = std,
                                  scheme_acceptance = sa)
      ref$clean_url <- NULL
      for (ph in c("none", "strip", "http", "https")) {
        got <- safe_parse_urls(x, url_standard = std, scheme_acceptance = sa,
                               protocol_handling = ph)
        got$clean_url <- NULL
        expect_identical(got, ref, info = paste(std, sa, ph))
        expect_identical(
          get_parse_verdicts(x, url_standard = std, scheme_acceptance = sa,
                             protocol_handling = ph),
          ref_v,
          info = paste(std, sa, ph)
        )
      }
    }
  }
})

# "strip" drops the scheme of an http or https row only, as "http"/"https"
# rewrite only those rows: every other admitted scheme keeps its own scheme in
# clean_url, so no serializer is handed an NA scheme (ADR 0017 D2 row 2).
test_that("\"strip\" keeps a file: row's clean_url", {
  x <- c("file://localhost/x", "file:///C:/x")
  for (std in c("whatwg", "rfc3986")) {
    keep <- safe_parse_urls(x, url_standard = std, protocol_handling = "keep")
    got <- safe_parse_urls(x, url_standard = std, protocol_handling = "strip")
    expect_identical(got$clean_url, keep$clean_url, info = std)
    expect_false(anyNA(got$clean_url[got$parse_status != "error"]),
                 info = std)
  }
  expect_identical(
    safe_parse_urls(x, url_standard = "whatwg",
                    protocol_handling = "strip")$clean_url,
    c("file:///x", "file:///C:/x")
  )
})

test_that("\"strip\" never renders a general row's scheme as NA", {
  x <- c("foo:/a?b'c", "foo://h.com/p", "mailto:user@example.com", "tel:+1",
         "file://localhost/x")
  for (std in c("whatwg", "rfc3986")) {
    keep <- safe_parse_urls(x, url_standard = std,
                            scheme_acceptance = "general",
                            protocol_handling = "keep")
    got <- safe_parse_urls(x, url_standard = std,
                           scheme_acceptance = "general",
                           protocol_handling = "strip")
    expect_identical(got$clean_url, keep$clean_url, info = std)
  }
})

test_that("\"strip\" moves only http and https rows over the corpora", {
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
  x <- unique(c(parse_corpus_urls(), ext))
  input_has_na <- !is.na(x) & grepl("NA:", x, fixed = TRUE)
  for (std in c("whatwg", "rfc3986")) {
    for (sa in c("web", "general")) {
      keep <- safe_parse_urls(x, url_standard = std, scheme_acceptance = sa)
      # A scheme-relative row reports scheme NA but presents a web scheme,
      # so only a row with a parsed non-web scheme is held to its keep value.
      other <- !is.na(keep$scheme) & !(keep$scheme %in% c("http", "https"))
      for (ph in c("none", "strip", "http", "https")) {
        got <- safe_parse_urls(x, url_standard = std, scheme_acceptance = sa,
                               protocol_handling = ph)
        has_na <- !is.na(got$clean_url) &
          grepl("NA:", got$clean_url, fixed = TRUE)
        expect_false(any(has_na & !input_has_na),
                     info = paste(std, sa, ph))
        if (ph != "none") {
          expect_identical(got$clean_url[other], keep$clean_url[other],
                           info = paste(std, sa, ph))
        }
      }
    }
  }
})

# Under RFC 3986 an http or https URL can lack a host (sections 3 and 3.3).
# `https:example.com/a` without its scheme would look like `example.com/a`, which
# is what `https://example.com/a` becomes, so it keeps the scheme (#164).
test_that("\"strip\" leaves the scheme on an http(s) URL without a host", {
  clean <- function(url, ...) {
    get_clean_url(url, url_standard = "rfc3986", query_handling = "keep", ...)
  }
  hostless <- c(
    "https:example.com/a", "http:example.com/a", "http:/a", "http:///a",
    "http:", "http:?q", "http:8080", "http:javascript:alert(1)"
  )
  expect_identical(clean(hostless, protocol_handling = "strip"), hostless)
  # `//` with an empty host gets its `http://` here too.
  expect_identical(clean("///p", protocol_handling = "strip"), "http:///p")
  # A host is what the scheme is stripped in front of.
  hosted <- c("https://example.com/a", "http://example.com/a",
              "//example.com/a")
  expect_identical(clean(hosted, protocol_handling = "strip"),
                   rep("example.com/a", 3L))
})

test_that("\"strip\" cuts `scheme://` in front of a host and nothing else", {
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
  x <- unique(c(parse_corpus_urls(), ext,
                "http:foo", "HTTP:/A", "http:javascript:alert(1)", "https:a:b"))
  for (std in c("whatwg", "rfc3986")) {
    keep <- safe_parse_urls(x, url_standard = std,
                            scheme_acceptance = "general")
    got <- safe_parse_urls(x, url_standard = std,
                           scheme_acceptance = "general",
                           protocol_handling = "strip")
    web <- !is.na(keep$clean_url) & grepl("^https?:", keep$clean_url)
    hosted <- web & !is.na(keep$host) & nzchar(keep$host)
    expect_true(any(hosted), info = std)
    want <- keep$clean_url
    want[hosted] <- sub("^https?://", "", want[hosted])
    expect_identical(got$clean_url, want, info = std)
    # Under rfc3986 there are rows without a host, so the check is not vacuous.
    expect_identical(any(web & !hosted), std == "rfc3986", info = std)
  }
})
