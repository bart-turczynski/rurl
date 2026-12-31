# A clean URL is clean: cleaning it again with the same options changes nothing,
# and two spellings of one page give one address (#136).

clean <- function(path, ..., host = "https://example.com") {
  sub(host, "", get_clean_url(paste0(host, path), ...), fixed = TRUE)
}

test_that("strip leaves no slash and no index page at the end", {
  path <- c("", "/", "//", "/a", "/a/", "/a//", "/a///", "/a//b//")
  expect_identical(
    clean(path, profile = "seo"), c("", "", "", "/a", "/a", "/a", "/a", "/a//b")
  )
  page <- c(
    "/a/index.html/index.html", "/a/index.html//", "/a//index.html/",
    "/a/INDEX.php/Default.aspx/", "/index.html/index.html", "/index.html//"
  )
  expect_identical(
    clean(page, profile = "seo"), c("/a", "/a", "/a", "/a", "", "")
  )
  # The slash of the directory stays without "strip" for the slash.
  expect_identical(
    clean(page, index_page_handling = "strip"),
    c("/a/", "/a/index.html//", "/a//", "/a/", "/", "/index.html//")
  )
  # A page that stands behind a dot segment which the first one was hiding.
  expect_identical(
    ._strip_index_page("/a/index.html/b/../index.html"), "/a/"
  )
  expect_identical(
    clean("/a/index.html//./index.html", profile = "rfc-syntax",
          index_page_handling = "strip", trailing_slash_handling = "strip"),
    "/a"
  )
  expect_identical(
    clean("/a/index%2Ehtml", profile = "seo", path_encoding = "decode"), "/a"
  )
})

test_that("very long rows of slashes, pages and www labels are cleaned", {
  n <- 20000L
  long <- c(
    strrep("/index.html", n), strrep("/index.html/x", n),
    paste0(strrep("/", n), "x"), strrep("/", n)
  )
  expect_identical(
    clean(long, profile = "seo"), c("", long[[2L]], long[[3L]], "")
  )
  expect_identical(.strip_www_vec(paste0(strrep("www.", n), "h.com"), NULL),
                   "h.com")
})

test_that("an empty path takes the slash that trailing_slash_handling adds", {
  for (standard in c("whatwg", "rfc3986")) {
    for (slash in c("add", "keep")) {
      expect_identical(
        clean(c("", "/", "/a"), url_standard = standard,
              trailing_slash_handling = slash),
        c("/", "/", "/a/"), info = paste(standard, slash)
      )
    }
  }
})

test_that("www and subdomains leave one address", {
  hosts <- function(host, ...) {
    out <- get_clean_url(paste0("https://", host, "/"), ...)
    sub("/$", "", sub("https://", "", out, fixed = TRUE))
  }
  expect_identical(
    hosts(c("www.www.example.com", "www.www2.www.www.example.com"),
          profile = "seo"),
    rep("example.com", 2L)
  )
  expect_identical(
    hosts("blog.www.example.com", profile = "seo",
          subdomain_levels_to_keep = 1),
    "example.com"
  )
  expect_identical(
    hosts(c("example.com", "blog.example.com", "www.blog.example.com"),
          www_handling = "if_no_subdomain", subdomain_levels_to_keep = 0),
    rep("www.example.com", 3L)
  )
  expect_identical(
    hosts(c("www.shop.example.com", "www2.shop.example.com"),
          subdomain_levels_to_keep = 0),
    rep("www.example.com", 2L)
  )
  # A www among the levels that stay is the prefix (#146).
  trimmed <- hosts(c("www.x.www.example.com", "www2.x.www.example.com",
                     "www.x.www2.example.com"), subdomain_levels_to_keep = 1)
  expect_identical(
    trimmed, c("www.example.com", "www.example.com", "www2.example.com")
  )
  expect_identical(hosts(trimmed, subdomain_levels_to_keep = 1), trimmed)
  encoded <- "%EF%BC%B7ww.example.com"
  expect_identical(
    hosts(paste0(c("www.x.", ""), encoded), subdomain_levels_to_keep = 1,
          url_standard = "rfc3986"),
    rep(encoded, 2L)
  )
  expect_identical(
    hosts("www.x.www.com", subdomain_levels_to_keep = 0), "www.www.com"
  )
  # Where no level goes, the name stays.
  whole <- c("www2.example.com", "www2.shop.example.com")
  expect_identical(hosts(whole, subdomain_levels_to_keep = 1), whole)
  # A label that holds two levels goes as a whole or not at all (#109).
  expect_identical(
    hosts("www2.a%E3%80%82b.example.com", subdomain_levels_to_keep = 1,
          url_standard = "rfc3986"),
    "www2.a%E3%80%82b.example.com"
  )
  expect_identical(
    hosts(c("x.www2.shop.example.com", "www2.com", "www3.www2.com"),
          subdomain_levels_to_keep = 2),
    c("www2.shop.example.com", "www2.com", "www3.www2.com")
  )
})

test_that("the www of a public suffix stays, as of a registrable domain", {
  host <- c("www.kobe.jp", "www.sch.uk", "www.nom.br", "WWW.kobe.jp")
  url <- paste0("http://", host, "/a")
  kept <- paste0("http://", .ascii_tolower(host), "/a")
  for (standard in c("whatwg", "rfc3986")) {
    for (www in c("strip", "add", "if_no_subdomain")) {
      expect_identical(
        get_clean_url(url, www_handling = www, url_standard = standard), kept,
        info = paste(standard, www)
      )
    }
  }
  expect_identical(
    get_clean_url(c("http://www.www.kobe.jp/", "http://www.city.kobe.jp/",
                    "http://www.www.a.kobe.jp/"), www_handling = "strip"),
    c("http://www.www.kobe.jp/", "http://city.kobe.jp/",
      "http://www.a.kobe.jp/")
  )
})

test_that("a letter and its escape fold to one path", {
  path <- c("/\u00c9T\u00c9", "/%C3%89T%C3%89", "/%c3%a9t%c3%a9")
  fold <- function(case, ...) unique(clean(path, case_handling = case, ...))
  low <- "/%C3%A9t%C3%A9"
  expect_identical(fold("lower"), low)
  expect_identical(fold("lower", path_encoding = "encode"), low)
  expect_identical(fold("lower", path_encoding = "decode"), "/\u00e9t\u00e9")
  # The host is in capitals too, so it is not cut off.
  expect_identical(fold("upper"), "HTTPS://EXAMPLE.COM/%C3%89T%C3%89")
  expect_identical(
    fold("upper", path_encoding = "decode"), "HTTPS://EXAMPLE.COM/\u00c9T\u00c9"
  )
  # The escape of an ASCII character is not that character (WHATWG URL section
  # 4.4), so a letter changes its case inside its escape (#167), and octets that
  # are not UTF-8 have no letter.
  expect_identical(
    clean("/%41%2fB%E9%zZ%C3", case_handling = "lower"), "/%61%2Fb%E9%zz%C3"
  )
  # Under "rfc-syntax" the option reaches the path column as well.
  parsed <- safe_parse_url("http://h.test/%C3%89", profile = "rfc-syntax",
                           case_handling = "lower")
  expect_identical(parsed$path, "/%C3%A9")
})

test_that("the escape of a letter from A to Z changes its case, and no other", {
  # Every octet of ASCII, with its hex digits in either case.
  octet <- 0:127
  escaped <- unique(c(sprintf("%%%02X", octet), sprintf("%%%02x", octet)))
  value <- strtoi(substring(escaped, 2L, 3L), 16L)
  is_upper <- value %in% utf8ToInt("ABCDEFGHIJKLMNOPQRSTUVWXYZ")
  is_lower <- value %in% utf8ToInt("abcdefghijklmnopqrstuvwxyz")
  want <- list(
    lower = sprintf("%%%02X", value + 32L * is_upper),
    upper = sprintf("%%%02X", value - 32L * is_lower)
  )
  # The letters around it are of the case asked for, and no dot segment forms.
  around <- list(lower = c("https://e.test/x", "y"),
                 upper = c("HTTPS://E.TEST/X", "Y"))
  for (case in names(want)) {
    at <- around[[case]]
    url <- paste0(at[1L], escaped, at[2L])
    for (shown in c("keep", "encode")) {
      fold <- function(x) {
        get_clean_url(x, case_handling = case, path_encoding = shown)
      }
      expect_identical(fold(url), paste0(at[1L], want[[case]], at[2L]),
                       info = paste(case, shown))
      expect_identical(fold(fold(url)), fold(url), info = paste(case, shown))
    }
  }
  # A "%25" or a "%" that starts no escape makes none of what follows it.
  path <- c("/%2541", "/%25%41", "/%%41", "/%4%41", "/%2%65", "/%4a%4A%6a",
            "/%25%32%35%41")
  expect_identical(
    clean(path, case_handling = "lower"),
    c("/%2541", "/%25%61", "/%%61", "/%4%61", "/%2%65", "/%6A%6A%6A",
      "/%25%32%35%61")
  )
  # An escaped letter and the letter stay two pages, as without the option.
  expect_identical(
    clean(c("/A", "/%41"), case_handling = "lower"), c("/a", "/%61")
  )
  # The query keeps its case.
  expect_identical(
    clean("/%41?%41=%42", case_handling = "lower", query_handling = "keep"),
    "/%61?%41=%42"
  )
})

test_that("cleaning twice changes nothing, under any pair of options", {
  skip_on_cran()
  paths <- c(
    "", "//", "/a//", "/a/index.html/index.html", "/a//index.html//",
    "/index.html/a/../index.html", "/a/index%2Ehtml", "/a/%2e%2e/index.html/",
    "/%C3%89T\u00c9", "/a/index.html//./index.html",
    "/A%2fB%41", "/%E9%zz", "/stra%C3%9Fe/", "/a b ", "/%69ndex.html",
    "/%2541%%41%4%5a%2%65%6A", "/%2%45x/%2e%2E/%49NDEX%2ehtml"
  )
  hosts <- c(
    "www.www.example.com", "WWW2.Example.com", "blog.www.example.com",
    "x.www2.b.example.com", "www.a.b.example.com", "www.de", "www3.www2.com",
    "a.www.de", "www.kobe.jp", "www.www.kobe.jp", "a.www.kobe.jp", "kobe.jp",
    "www.city.kobe.jp", "a.www.github.io", "www.www.test", "www2.shop.test",
    "www.127.0.0.1", "www.xn--mnchen-3ya.de", "www.example.com.", "www.", "."
  )
  url <- unique(c(
    parse_corpus_urls(), paste0("http://example.com", paths),
    paste0("https://", hosts), "file:///a//index.html", "foo://H/a//",
    "www2.example.com/a//index.html"
  ))
  options <- list(
    list(www_handling = "strip"), list(www_handling = "add"),
    list(www_handling = "if_no_subdomain"), list(source = "icann"),
    list(subdomain_levels_to_keep = 0), list(subdomain_levels_to_keep = 1),
    list(trailing_slash_handling = "strip"),
    list(trailing_slash_handling = "add"), list(index_page_handling = "strip"),
    list(case_handling = "lower"), list(case_handling = "upper"),
    list(path_encoding = "decode"), list(path_normalization = "both"),
    list(host_encoding = "unicode"), list(query_handling = "keep")
  )
  sets <- c(list(list()), options)
  for (pair in utils::combn(length(options), 2L, simplify = FALSE)) {
    both <- c(options[[pair[1L]]], options[[pair[2L]]])
    if (!anyDuplicated(names(both))) {
      sets <- c(sets, list(both))
    }
  }
  profiles <- list(
    list(), list(profile = "seo"), list(profile = "browser"),
    list(profile = "rfc-syntax"), list(url_standard = "rfc3986")
  )
  governed <- c("case_handling", "path_normalization")
  for (profile in profiles) {
    rfc <- "url_standard" %in% names(profile) ||
      identical(profile$profile, "rfc-syntax")
    for (set in sets) {
      # RFC 3986 sets these two itself, and "unicode" and "decode" give a text
      # to show under it, not a URL to read again (?rurl_options).
      if ("url_standard" %in% names(profile) && any(governed %in% names(set))) {
        next
      }
      if (rfc && (identical(set$host_encoding, "unicode") ||
                    identical(set$path_encoding, "decode"))) {
        next
      }
      once <- do.call(get_clean_url, c(list(url), profile, set))
      twice <- do.call(get_clean_url, c(list(once), profile, set))
      moved <- !is.na(once) & (is.na(twice) | once != twice)
      expect_identical(once[moved], character(0),
                       info = toString(c(profile, set)))
    }
  }
})
