skip_on_cran()

# "javascript" and "vbscript" before a ":" are always a scheme, never the host
# of a `host:port` without a scheme, also when digits follow the colon (#139).
# WHATWG URL section 4.4 (scheme state); RFC 3986 section 3.1.

script_name_settings <- function() {
  s <- expand.grid(
    url_standard = c("whatwg", "rfc3986"),
    missing_scheme = c("http", NA),
    scheme_acceptance = c("web", "general"), stringsAsFactors = FALSE
  )
  # NA stands for an option that is left out.
  lapply(seq_len(nrow(s)), function(i) as.list(s[i, ])[!is.na(s[i, ])])
}

script_name_urls <- function() {
  c(
    "javascript:1/x", "JavaScript:1/x", "JAVASCRIPT:1", "javascript:08/x",
    "javascript:80/", "javascript:99999/x", "javascript:99999999999/x",
    "javascript:0", "javascript:1?x:0", "javascript:1#x", "javascript:1/x@h/",
    "javascript:1?x@h", "vbscript:1/x", "VBScript:1", "vbscript:65535/x",
    "vbscript:1?x", "vbscript:1#x"
  )
}

# The same URL with a letter behind the colon. It never looked like a host and a
# port, so it shows what each setting makes of this scheme.
with_letter <- function(url) sub(":", ":z", url, fixed = TRUE)

# get_clean_url() has the older option only.
script_clean <- function(url, ..., missing_scheme = NULL) {
  policy <- if (is.null(missing_scheme)) "require" else "infer"
  get_clean_url(url, ..., scheme_policy = policy)
}

is_script <- function(url) grepl("^([Jj][Aa][Vv][Aa]|[Vv][Bb])[Ss]", url)

test_that("the two names are read as a scheme under every setting", {
  urls <- script_name_urls()
  for (s in script_name_settings()) {
    what <- toString(s)
    ask <- function(f, x) do.call(f, c(list(x), s))
    expect_identical(
      ask(check_schemes, urls)[-1], ask(check_schemes, with_letter(urls))[-1],
      info = what
    )
    got <- do.call(check_schemes, c(list(urls, c("http", "https")), s))
    expect_false(any(got$web_scheme), info = what)
    expect_false(any(got$allowed), info = what)
    for (f in list(get_scheme, get_host, get_port, get_parse_status)) {
      expect_identical(ask(f, urls), ask(f, with_letter(urls)), info = what)
    }
    expect_true(all(is.na(ask(get_host, urls))), info = what)
    for (f in list(get_scheme, get_host, script_clean)) {
      alone <- unlist(lapply(urls, function(x) ask(f, x)))
      expect_identical(ask(f, urls), alone, info = what)
    }
    clean <- ask(script_clean, urls)
    expect_identical(is.na(clean), is.na(ask(script_clean, with_letter(urls))),
                     info = what)
    expect_true(all(is.na(clean) | is_script(clean)), info = what)
    codes <- unlist(ask(get_url_diagnostics, urls))
    expect_false("scheme-inferred" %in% codes, info = what)
  }
})

test_that("the two names are found after the WHATWG input steps", {
  urls <- c(
    " javascript:1/x", "\u0001javascript:1/x", "\t \n javascript:1/x",
    "java\tscript:1/x", "java\nscript:1/x", "javascript\r:1/x",
    "javascript:\t1/x", "javascript:1\n/x", "javascript:1/x ",
    " java\tscript:1?x", "javascript:1\\x", "vb\r\nscript:1/x"
  )
  names <- rep(c("javascript", "vbscript"), c(11L, 1L))
  for (scheme in list("http", NULL)) {
    for (acceptance in c("web", "general")) {
      what <- paste(scheme, acceptance)
      got <- check_schemes(
        urls, "http", missing_scheme = scheme, scheme_acceptance = acceptance
      )
      expect_false(any(got$allowed), info = what)
      expect_identical(
        got$scheme,
        if (acceptance == "general") names else rep(NA_character_, 12L),
        info = what
      )
    }
  }
})

test_that("the functions without these settings read the two names alike", {
  urls <- script_name_urls()
  expect_identical(is_valid_host(urls), is_valid_host(with_letter(urls)))
  for (p in c("seo", "browser", "rfc-syntax", "whatwg")) {
    clean <- get_clean_url(urls, profile = p)
    expect_identical(is.na(clean),
                     is.na(get_clean_url(with_letter(urls), profile = p)),
                     info = p)
    expect_true(all(is.na(clean) | is_script(clean)), info = p)
  }
  expect_true(all(is.na(suppressMessages(
    tidy_url(urls, missing_scheme = "https")
  ))))
  expect_identical(check_hosts(urls, missing_scheme = "https")$host,
                   rep(NA_character_, length(urls)))
  expect_identical(get_scheme(urls[1:3], missing_scheme = "https"),
                   rep("javascript", 3L))
  expect_identical(serialize_url(c("javascript:1/x", "vbscript:1")),
                   c("javascript:1/x", "vbscript:1"))
  expect_identical(resolve_url("javascript:1/x", "http://b.test/"),
                   "javascript:1/x")
})

test_that("any other name before a number is still a host and a port", {
  urls <- c(
    "localhost:3000/x", "example.com:8080/a", "data:9200/x", "intranet:80/x",
    "tel:1/x", "javascript.test:1/x", "javascriptx:1/x", "xvbscript:1/x"
  )
  hosts <- c(
    "localhost", "example.com", "data", "intranet",
    "tel", "javascript.test", "javascriptx", "xvbscript"
  )
  ports <- c(3000L, 8080L, 9200L, NA, 1L, 1L, 1L, 1L)
  expect_identical(get_host(urls, missing_scheme = "http"), hosts)
  expect_identical(get_port(urls, missing_scheme = "http"), ports)
  expect_true(all(check_schemes(urls, missing_scheme = "http")$web_scheme))
  # A written scheme or "//" makes the word a host.
  expect_identical(
    get_host(c("http://javascript:1/x", "https://vbscript/x")),
    c("javascript", "vbscript")
  )
})

test_that("a scheme that rurl supplied has a code of its own", {
  urls <- c(
    "example.com/a", "data:9200/x", "http://example.com/", "//example.com/",
    "mailto:a@example.com", "not a url", NA
  )
  told <- function(codes) {
    vapply(codes, function(x) "scheme-inferred" %in% x, NA)
  }
  for (std in c("whatwg", "rfc3986")) {
    # RFC 3986 section 3.1 reads `data:9200/x` as a scheme and a path.
    want <- c(TRUE, std == "whatwg", FALSE, FALSE, FALSE, FALSE, FALSE)
    slashes <- seq_along(urls) == 4L
    settings <- list(
      list(missing_scheme = "http"), list(missing_scheme = "https")
    )
    want <- want | slashes
    for (i in seq_along(settings)) {
      s <- settings[[i]]
      ask <- function(f) do.call(f, c(list(urls, url_standard = std), s))
      expect_identical(told(ask(check_schemes)$reasons), want, info = std)
      expect_identical(told(ask(get_url_diagnostics)), want, info = std)
    }
    none <- rep(FALSE, length(urls))
    expect_identical(told(check_schemes(urls, url_standard = std)$reasons),
                     none, info = std)
    expect_identical(told(get_url_diagnostics(urls, url_standard = std)), none,
                     info = std)
  }
  expect_identical(
    check_schemes("example.com", "http", missing_scheme = "http")$reasons[[1L]],
    c("special-scheme", "scheme-inferred")
  )
})
