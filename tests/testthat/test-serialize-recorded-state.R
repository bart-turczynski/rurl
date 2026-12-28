skip_on_cran()

# The serializer record reads the Stage A rows the full_parse cache keeps
# (#33): serialize_url(), format_url() and get_url_key() parse a URL whose row
# is cached no second time, and answer the same whatever the cache holds.

rs_reset <- function() {
  rurl_cache_config(
    full_parse = TRUE, puny_encode = TRUE, puny_decode = TRUE,
    max_full_parse = .FULL_PARSE_MAX_DEFAULT
  )
  rurl_clear_caches()
}

# The URLs `code` hands to Stage A, and how often the general parser runs.
rs_parses <- function(code) {
  log <- new.env()
  log$stage_a <- character()
  log$general <- 0L
  stage_a <- ._parse_stage_a_vec
  general <- .general_parse_vec
  local_mocked_bindings(
    ._parse_stage_a_vec = function(urls, ...) {
      log$stage_a <- c(log$stage_a, urls)
      stage_a(urls, ...)
    },
    .general_parse_vec = function(...) {
      log$general <- log$general + 1L
      general(...)
    }
  )
  force(code)
  list(stage_a = log$stage_a, general = log$general)
}

rs_surfaces <- list(
  whatwg = function(x) serialize_url(x),
  source = function(x) serialize_url(x, url_standard = "rfc3986",
                                     form = "source"),
  normalized = function(x) serialize_url(x, url_standard = "rfc3986",
                                         form = "normalized"),
  format = function(x) format_url(x),
  key_whatwg = function(x) get_url_key(x, url_key_policy("whatwg")),
  key_rfc3986 = function(x) get_url_key(x, url_key_policy("rfc3986"))
)

# The answer of `f` on `x` with no cache, then with the cache cold, warm, warmed
# by one half of the rows, and too small to hold them.
rs_every_state <- function(f, x) {
  withr::defer(rs_reset())
  rurl_cache_config(
    full_parse = FALSE, puny_encode = FALSE, puny_decode = FALSE
  )
  rurl_clear_caches()
  out <- list(off = f(x))
  rs_reset()
  out$cold <- f(x)
  out$warm <- f(x)
  rs_reset()
  f(x[seq(1L, length(x), 2L)])
  out$half <- f(x)
  rs_reset()
  rurl_cache_config(max_full_parse = 3)
  out$bound <- f(x)
  out$bound_again <- f(x)
  out
}

# Per URL: serialize_url() under whatwg, rfc3986 source and rfc3986 normalized,
# then what the whatwg and the rfc3986 key frame of the parse state: scheme
# presence, `//`, host kind, path kind, RFC path form and port. The values are
# those of the record that parsed every URL again. NA is a refused row.
rs_table <- matrix(c(
  "http://h.com/a/%2E%2e/b%2Fc/%2e/d", "http://h.com/b%2Fc/d",
    "http://h.com/a/%2E%2e/b%2Fc/%2e/d", "http://h.com/b%2Fc/d",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://h.com/a%2f..%2fb/./", "http://h.com/a%2f..%2fb/",
    "http://h.com/a%2f..%2fb/./", "http://h.com/a%2F..%2Fb/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "foo://h/a/%2e%2E/b%2F..", "foo://h/b%2F..", "foo://h/a/%2e%2E/b%2F..",
    "foo://h/b%2F..", "explicit // present list NA NA",
    "explicit // present list abempty NA",
  "foo:a/%2e%2e/b", "foo:a/%2e%2e/b", "foo:a/%2e%2e/b", "foo:/b",
    "explicit - absent opaque NA NA", "explicit - absent list rootless NA",
  "file:///a/%2E./C%2f..", "file:///C%2f..", "file:///a/%2E./C%2f..",
    "file:///C%2F..", "explicit // empty list abempty NA",
    "explicit // empty list abempty NA",
  "http:\\\\h.com\\a\\..\\b?\\#\\", "http://h.com/b?\\#\\", NA, NA,
    "explicit // present list abempty NA", NA,
  "https:/\\/\\h.com/p", "https://h.com/p", NA, NA,
    "explicit // present list abempty NA", NA,
  "foo:\\\\h\\p", "foo:\\\\h\\p", NA, NA, "explicit - absent opaque NA NA", NA,
  "file:\\p", "file:///p", NA, NA, "explicit // empty list abempty NA", NA,
  "http:h.com/p", "http://h.com/p", "http:h.com/p", "http:h.com/p",
    "explicit // present list abempty NA",
    "explicit - absent list rootless NA",
  "http:/h.com/p", "http://h.com/p", "http:/h.com/p", "http:/h.com/p",
    "explicit // present list abempty NA",
    "explicit - absent list absolute NA",
  "http://google.com:80\\@yahoo.com", "http://google.com/@yahoo.com", NA, NA,
    "explicit // present list abempty NA", NA,
  "//h.com/p", NA, NA, NA, NA, "scheme-relative // present list abempty NA",
  "///p", NA, NA, NA, NA, "scheme-relative // empty list abempty NA",
  "//u@h.com:/p?", NA, NA, NA, NA,
    "scheme-relative // present list abempty NA",
  "http://@h.com/", "http://h.com/", "http://@h.com/", "http://@h.com/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://u:@h.com/", "http://u@h.com/", "http://u:@h.com/",
    "http://u:@h.com/", "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://:p@h.com/?", "http://:p@h.com/?", "http://:p@h.com/?",
    "http://:p@h.com/?", "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "HTTP://u:p%2f@H.com/#", "http://u:p%2f@h.com/#", "HTTP://u:p%2f@H.com/#",
    "http://u:p%2F@h.com/#", "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "foo://@h/", "foo://h/", "foo://@h/", "foo://@h/",
    "explicit // present list NA NA", "explicit // present list abempty NA",
  "foo://u:p@h:080/", "foo://u:p@h:80/", "foo://u:p@h:080/", "foo://u:p@h:80/",
    "explicit // present list NA 80", "explicit // present list abempty 80",
  "http://h.com:/p", "http://h.com/p", "http://h.com:/p", "http://h.com/p",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://h.com:80/p", "http://h.com/p", "http://h.com:80/p", "http://h.com/p",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://h.com:080", "http://h.com/", "http://h.com:080", "http://h.com/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "ftp://h.com:21/", "ftp://h.com/", "ftp://h.com:21/", "ftp://h.com/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "foo://h:/", "foo://h/", "foo://h:/", "foo://h/",
    "explicit // present list NA NA", "explicit // present list abempty NA",
  "file://h.com:/p", NA, "file://h.com:/p", "file://h.com/p", NA,
    "explicit // present list abempty NA",
  "http://127.1/", "http://127.0.0.1/", "http://127.1/", "http://127.1/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://0x7F.1/a", "http://127.0.0.1/a", "http://0x7F.1/a",
    "http://0x7f.1/a", "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://2130706433/", "http://127.0.0.1/", "http://2130706433/",
    "http://2130706433/", "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://[::1]:080/", "http://[::1]/", "http://[::1]:080/", "http://[::1]/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://[0:0::1]/", "http://[::1]/", "http://[0:0::1]/", "http://[0:0::1]/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "foo://127.1/", "foo://127.1/", "foo://127.1/", "foo://127.1/",
    "explicit // present list NA NA", "explicit // present list abempty NA",
  "http://127%2E1/", "http://127.0.0.1/", "http://127%2E1/", "http://127.1/",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "http://", NA, "http://", "http:///", NA,
    "explicit // empty list abempty NA",
  "http:///p", "http://p/", "http:///p", "http:///p",
    "explicit // present list abempty NA", "explicit // empty list abempty NA",
  "http://?q", NA, "http://?q", "http:///?q", NA,
    "explicit // empty list abempty NA",
  "foo://", "foo://", "foo://", "foo:///", "explicit // empty list NA NA",
    "explicit // empty list abempty NA",
  "foo:///p", "foo:///p", "foo:///p", "foo:///p",
    "explicit // empty list NA NA", "explicit // empty list abempty NA",
  "foo:", "foo:", "foo:", "foo:", "explicit - absent opaque NA NA",
    "explicit - absent list empty NA",
  "file:/p", "file:///p", "file:/p", "file:/p",
    "explicit // empty list abempty NA", "explicit - absent list absolute NA",
  "file:///p", "file:///p", "file:///p", "file:///p",
    "explicit // empty list abempty NA", "explicit // empty list abempty NA",
  "file:p", "file:///p", "file:p", "file:p",
    "explicit // empty list abempty NA", "explicit - absent list rootless NA",
  "file://h/p", "file://h/p", "file://h/p", "file://h/p",
    "explicit // present list abempty NA",
    "explicit // present list abempty NA",
  "ftps://h.com", "ftps://h.com", "ftps://h.com", "ftps://h.com/",
    "explicit // present list NA NA", "explicit // present opaque abempty NA",
  "ftps://h.com/p", "ftps://h.com/p", "ftps://h.com/p", "ftps://h.com/p",
    "explicit // present list NA NA", "explicit // present list abempty NA",
  "h.com:80/p", "h.com:80/p", "h.com:80/p", "h.com:80/p",
    "inferred - present list abempty 80", "explicit - absent list rootless NA",
  "h.com", NA, NA, NA, "inferred - present list abempty NA",
    "inferred - present list abempty NA",
  "u@h.com/p", NA, NA, NA, "inferred - present list abempty NA",
    "inferred - present list abempty NA",
  " \thttp://h.com/ ", "http://h.com/", NA, NA,
    "explicit // present list abempty NA", NA,
  "mailto:a@b.com?s#", "mailto:a@b.com?s#", "mailto:a@b.com?s#",
    "mailto:a@b.com?s#", "explicit - absent opaque NA NA",
    "explicit - absent list rootless NA",
  "foo:p ?q", "foo:p%20?q", NA, NA, "explicit - absent opaque NA NA", NA,
  "", NA, NA, NA, NA, NA
), ncol = 6L, byrow = TRUE)

rs_key_state <- function(standard) {
  function(x) {
    st <- .url_key_state_vec(x, url_key_policy(standard))
    f <- st$fields
    slashes <- ifelse(f$authority_delimiter_present == "T", "//", "-")
    out <- paste(f$scheme_presence, slashes, f$host_kind, f$path_kind,
                 f$rfc_path_form, f$port)
    ifelse(st$ok, out, NA)
  }
}

test_that("a URL whose parse is cached is not parsed again", {
  withr::defer(rs_reset())
  urls <- c("http://h.com/a?", "foo://u@h:080/p?#", "file:/p", "mailto:a@b.com",
            "http://h h/")
  none <- list(stage_a = character(), general = 0L)
  for (surface in names(rs_surfaces)) {
    f <- rs_surfaces[[surface]]
    rs_reset()
    expect_identical(rs_parses(f(urls)), list(stage_a = urls, general = 1L),
                     info = surface)
    expect_identical(rs_parses(f(urls)), none, info = surface)
    expect_identical(rs_parses(f(rep(rev(urls), 3L))), none, info = surface)
    # One new URL is the only one parsed.
    expect_identical(rs_parses(f(c(urls, "foo:new"))),
                     list(stage_a = "foo:new", general = 1L), info = surface)
    # No cache, no memory between calls, and still one parse per call.
    rurl_cache_config(full_parse = FALSE)
    for (i in 1:2) {
      expect_identical(rs_parses(f(urls)), list(stage_a = urls, general = 1L),
                       info = surface)
    }
  }
})

test_that("the parse surface and the serializer warm each other's cache", {
  withr::defer(rs_reset())
  urls <- c("http://h.com/a?", "foo://h:080/p?#", "h.com", "//h.com/")
  none <- list(stage_a = character(), general = 0L)
  rs_reset()
  safe_parse_urls(urls)
  expect_identical(rs_parses(serialize_url(urls)), none)
  expect_identical(rs_parses(format_url(urls)), none)
  safe_parse_urls(urls, profile = "rfc-syntax")
  expect_identical(rs_parses(serialize_url(urls, url_standard = "rfc3986")),
                   none)
  rs_reset()
  want <- safe_parse_urls(urls)
  rs_reset()
  serialize_url(urls)
  expect_identical(rs_parses(got <- safe_parse_urls(urls)), none)
  expect_identical(got, want)
})

test_that("postures that parse differently do not share a row", {
  withr::defer(rs_reset())
  urls <- c("h.com:80/p", "h.com", "//h.com/p", "http:h.com/p", "ftps://h.com")
  alone <- lapply(rs_surfaces, function(f) {
    rs_reset()
    f(urls)
  })
  rs_reset()
  # Rows of the other postures first, the browser's among them.
  safe_parse_urls(urls, profile = "browser")
  safe_parse_urls(urls, scheme_policy = "infer", scheme_acceptance = "web")
  safe_parse_urls(urls, url_standard = "rfc3986", scheme_policy = "infer",
                  scheme_relative_handling = "https")
  expect_identical(lapply(rs_surfaces, function(f) f(urls)), alone)
  expect_identical(lapply(rev(rs_surfaces), function(f) f(urls)), rev(alone))
})

test_that("each family serializes and keys as before, in every cache state", {
  url <- rs_table[, 1L]
  readers <- c(rs_surfaces[1:3],
               list(rs_key_state("whatwg"), rs_key_state("rfc3986")))
  for (i in seq_along(readers)) {
    got <- rs_every_state(readers[[i]], url)
    for (state in names(got)) {
      expect_identical(got[[state]], rs_table[, i + 1L], info = paste(i, state))
    }
  }
  for (surface in names(rs_surfaces)) {
    got <- rs_every_state(rs_surfaces[[surface]], url)
    for (state in names(got)) {
      expect_identical(got[[state]], got$off, info = paste(surface, state))
    }
  }
})

test_that("a file: path has one key under whatwg, however it is spelled", {
  k <- get_url_key(c("file:/p", "file:p", "file:///p", "file:\\p"))
  expect_identical(match(k, k), rep(1L, 4L))
})

test_that("every input representation answers alike from the cache", {
  rows <- unname(c(
    ib_parse_rows(),
    ib_str("http://h/", 0xe9), "http://h/<e9>",
    ib_str("http://h/", 0xc3, 0xa9, mark = "UTF-8"),
    ib_str("http://h/", 0xe9, mark = "latin1"),
    ib_str("http://h/", 0xc3, 0xa9, mark = "bytes"),
    ib_str("foo:", 0xc3, 0x28, "?", mark = "UTF-8"),
    ib_str("foo:", 0xe9, "?", mark = "latin1"), ib_str("foo://h", 0x80, "/")
  ))
  marked <- function(x) {
    list(attributes(x), Encoding(x), lapply(as.character(x), function(s) {
      if (is.na(s)) NA else charToRaw(s)
    }))
  }
  locales <- c("C", if (!is.na(hi_utf8_locale())) hi_utf8_locale())
  for (surface in names(rs_surfaces)) {
    f <- function(x) marked(rs_surfaces[[surface]](x))
    seen <- lapply(locales, function(loc) {
      expect_no_warning(got <- hi_in_ctype(loc, rs_every_state(f, rows)))
      for (state in names(got)) {
        expect_identical(got[[state]], got$off,
                         info = paste(surface, loc, state))
      }
      got$off
    })
    expect_identical(seen[[length(seen)]], seen[[1L]], info = surface)
  }
})

test_that("repeated rows and other shapes get their own row's answer", {
  withr::defer(rs_reset())
  u <- c("http://A/", "http://A/", "http://b/", "http://b/", "foo:x", "p")
  for (surface in names(rs_surfaces)) {
    f <- rs_surfaces[[surface]]
    want <- vapply(u, function(x) as.character(f(x)), "", USE.NAMES = FALSE)
    for (shape in list(u, matrix(u, 2L), I(u))) {
      rs_reset()
      # The shape does not hide a repeat: each distinct URL is parsed once.
      expect_identical(rs_parses(cold <- f(shape))$stage_a, unique(u),
                       info = surface)
      expect_identical(as.character(cold), want, info = surface)
      expect_identical(as.character(f(shape)), want, info = surface)
    }
  }
})

test_that("a URL too long for a cache key is still parsed once per call", {
  withr::defer(rs_reset())
  rs_reset()
  long <- paste0("foo:", strrep("a", 11000L), "?")
  for (surface in names(rs_surfaces)) {
    f <- rs_surfaces[[surface]]
    for (i in 1:2) {
      expect_identical(rs_parses(f(long)), list(stage_a = long, general = 1L),
                       info = surface)
    }
  }
})
