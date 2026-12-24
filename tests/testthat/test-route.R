# Which parser owns each row, or why none does (`.route_urls()`, R/route.R;
# #41). GLOSSARY.md defines route and refusal.

rt_one <- function(url, ...) {
  got <- .route_urls(url, .parse_options(...))
  ifelse(is.na(got$route), paste("no:", got$refusal), got$route)
}

# Every setting the router reads, crossed.
rt_settings <- expand.grid(
  url_standard = c("whatwg", "rfc3986"),
  scheme_policy = c("infer", "require"),
  scheme_acceptance = c("web", "general"),
  scheme_relative_handling = c("keep", "http", "https", "error"),
  fixup_posture = c("none", "browser"),
  stringsAsFactors = FALSE
)

rt_urls <- local({
  cross <- expand.grid(
    scheme = c("", "http:", "HTTPS:", "ftps:", "ws:", "file:", "mailto:",
               "h.com:", "http;"),
    slashes = c("", "/", "//", "///", "\\\\"),
    rest = c("", "h.com/p", "u@h.com", "80", "80/x", "80?q", "010.1/",
             "[::1x]/", "asdf", "a b/", "%zz", "?q"),
    stringsAsFactors = FALSE
  )
  c(
    paste0(cross$scheme, cross$slashes, cross$rest),
    NA, " ", "\ufeffhttp://h.com/", "urn:ietf:rfc:2648", "a/", "http://h\n.com"
  )
})

test_that("every row has one route or one refusal, and no refused row parses", {
  # What each parser was handed, whatever it made of it.
  log <- new.env()
  web <- .parse_web_url_one
  file <- .parse_whatwg_file_urls_vec
  general <- .general_parse_vec
  local_mocked_bindings(
    .parse_web_url_one = function(url, ...) {
      log$read <- c(log$read, url)
      web(url, ...)
    },
    .parse_whatwg_file_urls_vec = function(url) {
      log$read <- c(log$read, url)
      file(url)
    },
    .general_parse_vec = function(url, general_rows, ...) {
      log$read <- c(log$read, url[general_rows])
      general(url, general_rows, ...)
    }
  )
  for (i in seq_len(nrow(rt_settings))) {
    opts <- do.call(.parse_options, as.list(rt_settings[i, ]))
    label <- paste(unlist(rt_settings[i, ]), collapse = " ")
    routed <- .route_urls(rt_urls, opts)
    refused <- is.na(routed$route)
    expect_identical(refused, !is.na(routed$refusal), label = label)
    expect_true(all(routed$route[!refused] %in% .ROUTE), label = label)
    expect_true(all(routed$refusal[refused] %in% .REFUSAL), label = label)
    # A refused row has nothing to parse, so no parser can override the refusal.
    expect_identical(is.na(routed$input), refused, label = label)

    log$read <- character()
    stage_a <- ._parse_stage_a_vec(rt_urls, opts)
    expect_true(all(stage_a$null_row[refused]), label = label)
    expect_true(all(is.na(stage_a$raw_scheme[refused])), label = label)
    expect_true(all(is.na(stage_a$raw_path[refused])), label = label)
    # One string per row, and one parser reads it once.
    expect_identical(
      sort(log$read), sort(routed$input[!refused]), label = label
    )
  }
})

test_that("a WHATWG row goes to the parser its scheme has", {
  url <- c(
    "http://h.com/", "http:h.com", "http:\\\\h.com", "ws://h/", "file:p",
    "ftps://h/", "foo:/a", "mailto:a@h.com", "//h.com/", "h.com/p",
    "h.com:80/p", "h.com:80?q", "localhost", "2130706433"
  )
  # Special schemes to the web parser, `file:` to the file states, any other
  # scheme to the opaque and non-special host parsers (WHATWG URL, scheme
  # state).
  expect_identical(
    rt_one(url, scheme_policy = "infer", scheme_relative_handling = "http"),
    c("web", "web", "web", "web", "whatwg_file", "general", "general",
      "general", rep("web", 6L))
  )
  # With inference off, text before a ":" is the scheme (RUL-014).
  expect_identical(
    rt_one(c("h.com:80/p", "tel:123", "h.com/p"), scheme_policy = "require"),
    c("general", "general", "no: no-scheme")
  )
})

test_that("an rfc3986 row goes to the web parser only with `//` and a host", {
  url <- c(
    "http://h.com/", "http://u@h:80?q", "ftps://h/",
    "http:h.com", "http:/a", "http:///a/b", "http:////a", "http://",
    "http://u@/p", "http://:80/x", "file:///p", "file:p", "ws://h/",
    "h.com:80/p", "//h.com/", "///p", "//"
  )
  want <- c(rep("web", 3L), rep("general", 11L), "web", "general", "general")
  for (policy in c("infer", "require")) {
    expect_identical(
      rt_one(url, url_standard = "rfc3986", scheme_policy = policy), want,
      info = policy
    )
  }
  # A reference has a route only where nothing would supply a scheme instead
  # (RFC 3986 section 4.2).
  reference <- c("a/../b", "?q", "", "/p", "h.com")
  expect_identical(
    rt_one(reference, url_standard = "rfc3986", scheme_policy = "require"),
    rep("general", 5L)
  )
  expect_identical(
    rt_one(reference, url_standard = "rfc3986", scheme_policy = "infer"),
    c(rep("no: not-a-host", 4L), "web")
  )
  # Web acceptance refuses schemes, and reads the ones it admits the same way.
  expect_identical(
    rt_one(url[1:14], url_standard = "rfc3986", scheme_policy = "require",
           scheme_acceptance = "web"),
    c(rep("web", 3L), rep("general", 9L), rep("no: scheme", 2L))
  )
})

test_that("the settings refuse a row before its route is picked", {
  expect_identical(
    rt_one(c("mailto:a@h.com", "ws://h/", "h.com:x", NA, "//h.com"),
           scheme_acceptance = "web", scheme_relative_handling = "error"),
    c(rep("no: scheme", 3L), "no: missing", "no: scheme-relative")
  )
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      rt_one(c("//h.com", "///p", "//"), url_standard = standard,
             scheme_relative_handling = "error"),
      rep("no: scheme-relative", 3L), info = standard
    )
    expect_identical(
      rt_one("h.com", url_standard = standard, scheme_policy = "require",
             scheme_acceptance = "web"),
      "no: no-scheme", info = standard
    )
  }
  # `ftps:80` has a supported scheme and no authority; under inference it is a
  # host named "ftps".
  ftps <- c("ftps:80/x", "ftps:80")
  expect_identical(
    rt_one(ftps, scheme_policy = "require", scheme_acceptance = "web"),
    rep("no: no-authority", 2L)
  )
  expect_identical(
    rt_one(ftps, scheme_policy = "infer", scheme_acceptance = "web"),
    rep("web", 2L)
  )
})

test_that("the checks on a host are asked of web rows only", {
  url <- c("http://[::1x]/", "[::1x]", "asdf", "urn:ietf:rfc:2648", "a/",
           "http:///[::1x]/")
  expect_identical(
    rt_one(url[1:3], url_standard = "rfc3986", scheme_policy = "infer"),
    c("no: malformed-ip", "no: malformed-ip", "no: not-a-host")
  )
  expect_identical(
    rt_one(url[3:6], url_standard = "rfc3986", scheme_policy = "require"),
    rep("general", 4L)
  )
  # A numeric host is judged after the parse, by the standard's own rule.
  expect_identical(
    rt_one(c("http://010.1/", "http://256.1.1.1/")), rep("web", 2L)
  )
})

test_that("the parser reads the source, plus the scheme a setting supplies", {
  input <- function(url, ...) .route_urls(url, .parse_options(...))$input
  expect_identical(
    input(c("example.com", "example.com:80/p", "https://h.com/p"),
          scheme_policy = "infer"),
    c("http://example.com", "http://example.com:80/p", "https://h.com/p")
  )
  # Under rfc3986 the same text is a scheme and a path, so nothing is supplied.
  expect_identical(
    input("example.com:80/p", url_standard = "rfc3986",
          scheme_policy = "infer"),
    "example.com:80/p"
  )
  for (handling in c("keep", "http", "https")) {
    scheme <- if (handling == "https") "https:" else "http:"
    # Under `whatwg` a relative reference needs a base, so "keep" refuses it.
    for (standard in c(if (handling != "keep") "whatwg", "rfc3986")) {
      expect_identical(
        input(c("//h.com/p", "///p"), url_standard = standard,
              scheme_relative_handling = handling),
        paste0(scheme, c("//h.com/p", "///p")), info = handling
      )
    }
  }
  # A `\` is a slash behind a special scheme only (WHATWG URL section 4.4).
  expect_identical(
    input(c("http:\\\\h\\p", "foo:\\\\h\\p", "file:\\\\h\\p")),
    c("http://h/p", "foo:\\\\h\\p", "file:\\\\h\\p")
  )
})

test_that("host:port keeps both its readings", {
  # The route reads a scheme and a path; keys and joins read a host and a port.
  got <- .route_urls("h.com:80/p", .parse_options(
    url_standard = "rfc3986", scheme_policy = "infer"
  ))
  expect_identical(got$route, "general")
  expect_true(got$looks_like_host_port)
  expect_false(got$scheme_inferred)
  got <- .route_urls("h.com:80/p", .parse_options(scheme_policy = "infer"))
  expect_identical(got$route, "web")
  expect_true(got$looks_like_host_port)
  expect_true(got$scheme_inferred)
  got <- .route_urls("h.com:80/p", .parse_options(scheme_policy = "require"))
  expect_false(got$looks_like_host_port)
})
