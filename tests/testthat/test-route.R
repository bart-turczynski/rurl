skip_on_cran()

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
    .general_parse_vec = function(url, ...) {
      log$read <- c(log$read, url)
      general(url, ...)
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
  # `ftps:80` is a URL without a host (#66); under inference it is a host named
  # "ftps".
  ftps <- c("ftps:80/x", "ftps:80")
  expect_identical(
    rt_one(ftps, scheme_policy = "require", scheme_acceptance = "web"),
    rep("no: scheme", 2L)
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
      # `whatwg` skips the third slash (#69); in RFC 3986 it starts the path.
      hostless <- if (standard == "whatwg") "//p" else "///p"
      expect_identical(
        input(c("//h.com/p", "///p"), url_standard = standard,
              scheme_relative_handling = handling),
        paste0(scheme, c("//h.com/p", hostless)), info = handling
      )
    }
  }
  # A `\` is a slash behind a special scheme only (WHATWG URL section 4.4).
  expect_identical(
    input(c("http:\\\\h\\p", "foo:\\\\h\\p", "file:\\\\h\\p")),
    c("http://h/p", "foo:\\\\h\\p", "file:\\\\h\\p")
  )
})

test_that("the row says whether a scheme or a // was written", {
  url <- c("example.com", "https://h.com/", "//h.com", "mailto:a@b.c", NA)
  flags <- function(...) .route_urls(url, .parse_options(...))
  got <- flags(scheme_policy = "infer")
  expect_identical(got$looks_like_protocol, c(FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(got$is_scheme_relative, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  # An assumed scheme counts as written.
  got <- flags(scheme_policy = "infer", scheme_relative_handling = "https")
  expect_identical(got$looks_like_protocol, c(FALSE, TRUE, TRUE, TRUE, FALSE))
})

test_that("host:port is a host under whatwg inference only", {
  # RFC 3986 section 3.1: a scheme and a path. Web acceptance takes no scheme
  # `h.com` or `tel` (#163), and inference puts nothing in front of one.
  url <- c("h.com:80/p", "tel:123", "localhost:3000", "http:80")
  for (policy in c("infer", "require")) {
    rfc <- function(...) {
      .route_urls(url, .parse_options(
        url_standard = "rfc3986", scheme_policy = policy, ...
      ))
    }
    got <- rfc()
    expect_identical(got$route, rep("general", 4L), info = policy)
    expect_false(any(got$looks_like_host_port), info = policy)
    expect_false(any(got$scheme_inferred), info = policy)
    got <- rfc(scheme_acceptance = "web")
    expect_identical(got$refusal, c(rep("scheme", 3L), NA), info = policy)
    expect_false(any(got$scheme_inferred), info = policy)
  }
  got <- .route_urls("h.com:80/p", .parse_options(scheme_policy = "infer"))
  expect_identical(got$route, "web")
  expect_true(got$looks_like_host_port)
  expect_true(got$scheme_inferred)
  got <- .route_urls("h.com:80/p", .parse_options(scheme_policy = "require"))
  expect_false(got$looks_like_host_port)
})

# --- The components (#42) ----------------------------------------------------

test_that("every parser fills the same columns, each for its own rows", {
  url <- c(
    "http://U:P@h.com:80/a/../b?#f", "file://h.com/p?q", "foo://u:p:x@h:080/p#",
    "mailto:a@b.c", "not a url", "http://h.com:99999/"
  )
  got <- .read_components(url, .parse_options(
    url_standard = "whatwg", scheme_policy = "infer"
  ))
  expect_identical(
    got$route, c("web", "whatwg_file", "general", "general", NA, "web")
  )
  expect_identical(got$parsed, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(got$scheme, c("http", "file", "foo", "mailto", NA, NA))
  # The userinfo divides at the first ":" (WHATWG URL, authority state).
  expect_identical(got$user, c("U", NA, "u", NA, NA, NA))
  expect_identical(got$password, c("P", NA, "p:x", NA, NA, NA))
  expect_identical(got$has_userinfo, c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(got$host, c("h.com", "h.com", "h", NA, NA, NA))
  expect_identical(got$port, c(80L, NA, 80L, NA, NA, NA))
  expect_identical(got$port_token, c("80", NA, "080", NA, NA, NA))
  expect_identical(got$userinfo, c("U:P", NA, "u:p:x", NA, NA, NA))
  expect_identical(got$path, c("/a/../b", "/p", "/p", "a@b.c", NA, NA))
  # An empty part and an absent one differ in the kind alone.
  expect_identical(got$query, c(NA, "q", NA, NA, NA, NA))
  expect_identical(got$query_kind[1:4],
                   c("empty", "present", "absent", "absent"))
  expect_identical(got$fragment, c("f", NA, NA, NA, NA, NA))
  expect_identical(got$fragment_kind[1:4],
                   c("present", "absent", "empty", "absent"))
  expect_identical(got$path_kind[1:4], c("list", "list", "list", "opaque"))
  expect_true(all(is.na(got$rfc_path_form)))
})

test_that("rfc3986 rows carry the RFC path form, and file userinfo is whole", {
  url <- c("http://h.com", "http:a/b", "file://u:p@h/x", "a/../b", "//h.com/p")
  got <- .read_components(url, .parse_options(
    url_standard = "rfc3986", scheme_policy = "require"
  ))
  expect_identical(got$route, c("web", rep("general", 3L), "web"))
  expect_identical(
    got$rfc_path_form, c("abempty", "rootless", "abempty", "rootless",
                         "abempty")
  )
  expect_true(all(is.na(got$path_kind)))
  # RFC 8089 appendix E.1 draws no line between a user and a password.
  expect_identical(got$user[3L], "u:p")
  expect_identical(got$password[3L], NA_character_)
  expect_false(got$userinfo_split[3L])
  expect_identical(got$scheme[4L], NA_character_)
  expect_identical(got$path, c("", "a/b", "/x", "a/../b", "/p"))
})

test_that("a failed row keeps what its parser read, and Stage A drops it", {
  # A raw space is in no RFC 3986 production, so the row fails; its recipients
  # are still reported (RUL-031).
  opts <- .parse_options(url_standard = "rfc3986")
  url <- c("mailto:a b@c.org", "http://h.com/p", "mailto:a@c.org")
  got <- .read_components(url, opts)
  expect_identical(got$parsed, c(FALSE, TRUE, TRUE))
  expect_identical(got$path, c("a b@c.org", "/p", "a@c.org"))
  kept <- .without_failed_general(got)
  expect_identical(kept$path, c(NA, "/p", "a@c.org"))
  expect_identical(kept$scheme, c(NA, "http", "mailto"))
  # The route and the refusal are not components: they stand.
  expect_identical(kept$route, got$route)
  expect_true(is.na(._parse_stage_a_vec(url, opts)$raw_path[1L]))
})

test_that("Stage A keeps a web row only the grammar gate failed", {
  opts <- .parse_options(url_standard = "rfc3986")
  got <- ._parse_stage_a_vec("http://h.com/a|b?x=1", opts)
  expect_true(got$null_row)
  expect_identical(got$raw_query, "x=1")
  # So a pattern that cannot be compiled stops the call there as on any row.
  bad <- "\xff*"
  Encoding(bad) <- "bytes"
  expect_error(safe_parse_urls(
    "http://h.com/a|b?x=1", url_standard = "rfc3986",
    query_handling = "filter", params_keep = bad
  ))
})

test_that("get_mailto_recipients() reads only rows spelled like a mailto:", {
  seen <- new.env()
  route <- .route_urls
  local_mocked_bindings(.route_urls = function(urls, opts) {
    seen$urls <- c(seen$urls, urls)
    route(urls, opts)
  })
  links <- c("http://h.com/p", "file:///p", "x-mailto:a@b.c", "a/mailto:b", NA)
  expect_identical(nrow(get_mailto_recipients(links)), 0L)
  expect_null(seen$urls)
  # WHATWG step 1 strips what surrounds and splits the scheme.
  odd <- c(" mailto:a@b.c", "ma\tilto:a@b.c", "\x01MAIL\r\nTO\t:a@b.c")
  got <- get_mailto_recipients(c(links, odd), url_standard = "whatwg")
  expect_identical(got$url, odd)
  expect_identical(nrow(get_mailto_recipients(odd)), 0L)
})

test_that("only the readers in R/route.R call a parser", {
  # all.names() sees a parser handed to lapply() as well as one called.
  parsers <- c(
    ".parse_web_url_one", ".parse_whatwg_file_urls_vec", ".general_parse_vec"
  )
  ns <- asNamespace("rurl")
  callers <- Filter(function(name) {
    f <- get(name, envir = ns)
    is.function(f) && any(parsers %in% all.names(body(f)))
  }, ls(ns, all.names = TRUE))
  expect_setequal(
    callers, c(".read_web_rows", ".read_whatwg_file_rows", ".read_general_rows")
  )
})
