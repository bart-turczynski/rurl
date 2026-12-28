skip_on_cran()

# The diagnostics (#40) and the host and scheme policy helpers (#53) read the
# Stage A rows the full_parse cache keeps: a URL whose row is cached is not
# parsed again, and the answer is the same whatever the cache holds.

dc_reset <- function() {
  rurl_cache_config(
    full_parse = TRUE, puny_encode = TRUE, puny_decode = TRUE,
    max_full_parse = .FULL_PARSE_MAX_DEFAULT
  )
  rurl_clear_caches()
}

# The strings `code` hands to the three parsers.
dc_parsed <- function(code) {
  log <- new.env()
  log$read <- character()
  web <- .parse_web_url_one
  file <- .parse_whatwg_file_urls_vec
  general <- .general_parse_vec
  local_mocked_bindings(
    .parse_web_url_one = function(url, ...) {
      log$read <- c(log$read, url)
      web(url, ...)
    },
    .parse_whatwg_file_urls_vec = function(urls) {
      log$read <- c(log$read, urls)
      file(urls)
    },
    .general_parse_vec = function(urls, ...) {
      log$read <- c(log$read, urls)
      general(urls, ...)
    }
  )
  force(code)
  log$read
}

# One URL or more for every token, plus every route and refusal.
dc_urls <- c(
  "http://h.com/", "https://www.h.co.uk:443/a?b#c", "http://h.com:81/%2e/%2F",
  "http://2130706433/", "http://0x7f.1/", "http://010.0.0.1/", "http://1.2.3/",
  "http://256.1.1.1/", "http://[::FFFF:1.2.3.4]/", "http://[v1.fe80::1]/",
  "http:\\\\h.com\\p", " http://h.com/a\tb ", "http://a!b.com/",
  "http://a..b.com/", "http://a_b.com/", "http://ab--c.com/",
  "http://xn--0.com/", paste0("http://", strrep("a", 64), ".com/"),
  paste0("http://", strrep("a.", 130), "com/"), "http://u:p@h.com/%zz",
  "ws://u@h.com/#f", "wss://h.com/#", "file:///a", "file:a?q", "file:/a#",
  "file:u@1.2.3.999", "file://u@h:80/a?q#f", "ftps://h.com:990/", "ftps:h.com",
  "mailto:a@b.c#", "mailto:a@b.c", "data:text", "data:,x", "tel:123",
  "tel:+123", "tel:1;PHONE-context=x", "foo:a", "foo:/a", "foo://u@1.2.3.4:/",
  "//h.com:81/", "h.com/p", "h.com:81/p", "u@h.com", "a/b", "?q", "#",
  "http://b\u00fc.de/", "http://h.com/\u00e9|", "http://h.com:99999999999/",
  "h.com:99999999999/p", "//h.com:2147483648/", "foo://h:99999999999/",
  "http:99999999999/p", "http://h h/", "http:", "http://", "", NA,
  "http://EXAMPLE.Com/", "http://a%5Fb.com/", "http://B%C3%BCcher.de/",
  "http://a%2F_b.com/"
)

dc_options <- expand.grid(
  url_standard = c("whatwg", "rfc3986"),
  missing_scheme = c(NA, "http"),
  scheme_acceptance = c("general", "web"),
  stringsAsFactors = FALSE
)
# NA stands for an option that is left out.
dc_options <- lapply(seq_len(nrow(dc_options)), function(i) {
  as.list(dc_options[i, ])[!is.na(dc_options[i, ])]
})

dc_facts <- function(urls, options) {
  options <- as.list(options)
  list(
    do.call(get_url_diagnostics, c(list(urls), options)),
    do.call(get_host_type, c(list(urls), options)),
    do.call(is_valid_host, c(list(urls), options)),
    dc_columns(do.call(check_hosts, c(list(urls), options))),
    dc_columns(do.call(check_schemes, c(list(urls, "HTTP"), options)))
  )
}

# A data frame as one row per URL, so that `rev()` turns the rows around.
dc_columns <- function(frame) {
  lapply(seq_len(nrow(frame)), function(i) as.list(frame[i, ]))
}

test_that("a cached row that parsed is not parsed again", {
  withr::defer(dc_reset())
  for (i in seq_along(dc_options)) {
    options <- dc_options[[i]]
    label <- toString(options)
    dc_reset()
    rows <- do.call(safe_parse_urls, c(list(dc_urls), options))
    ok <- dc_urls[rows$parse_status != "error" & nzchar(dc_urls)]
    expect_gt(length(ok), 10L)
    entries <- rurl_cache_info()$entries[1L]
    expect_identical(dc_parsed(dc_facts(ok, options)), character(),
                     label = label)
    expect_identical(rurl_cache_info()$entries[1L], entries, label = label)
  }
})

test_that("the diagnostics fill the cache the parse reads", {
  withr::defer(dc_reset())
  dc_reset()
  urls <- c("http://h.com/", "file:a", "foo:a", "foo://h h/")
  expect_setequal(dc_parsed(get_url_diagnostics(urls)), urls)
  expect_identical(rurl_cache_info()$entries[1L], 4L)
  expect_identical(dc_parsed(safe_parse_urls(urls)), character())
  # With the cache off nothing is kept, and every call parses.
  rurl_cache_config(full_parse = FALSE)
  rurl_clear_caches()
  expect_setequal(dc_parsed(get_url_diagnostics(urls)), urls)
  expect_identical(rurl_cache_info()$entries[1L], 0L)
})

test_that("only a failed row's repaired twin is parsed", {
  withr::defer(dc_reset())
  dc_reset()
  urls <- c("http://b\u00fc.de/", "http://h.com:99999999999/", "http://h h/",
            "http://h.com/")
  get_url_diagnostics(urls, url_standard = "rfc3986")
  got <- NULL
  expect_identical(
    dc_parsed(got <- get_url_diagnostics(urls, url_standard = "rfc3986")),
    c("http://b%C3%BC.de/", "http://h.com:0/")
  )
  expect_identical(got, list(
    "unicode-outside-rfc3986-uri", "port-out-of-integer-range",
    character(), character()
  ))
})

test_that("the answer does not depend on what the cache holds", {
  withr::defer(dc_reset())
  some <- seq(1L, length(dc_urls), 2L)
  for (i in seq_along(dc_options)) {
    options <- dc_options[[i]]
    label <- toString(options)
    rurl_cache_config(full_parse = FALSE)
    rurl_clear_caches()
    plain <- dc_facts(dc_urls, options)
    dc_reset()
    expect_identical(dc_facts(dc_urls, options), plain, label = label)
    expect_identical(dc_facts(rev(dc_urls), options), lapply(plain, rev),
                     label = label)
    # Rows made by the parse, for half of the URLs.
    dc_reset()
    do.call(safe_parse_urls, c(list(dc_urls[some]), options))
    expect_identical(dc_facts(dc_urls, options), plain, label = label)
    # A cache too small to hold the batch.
    dc_reset()
    rurl_cache_config(max_full_parse = 3)
    expect_identical(dc_facts(dc_urls, options), plain, label = label)
  }
})

test_that("a row cached under other options never answers", {
  withr::defer(dc_reset())
  rurl_cache_config(full_parse = FALSE)
  rurl_clear_caches()
  plain <- lapply(seq_along(dc_options), function(i) {
    dc_facts(dc_urls, dc_options[[i]])
  })
  # The options change the answers, so a shared entry would show.
  expect_identical(anyDuplicated(plain), 0L)
  dc_reset()
  # Every option of the cache key at another value, then every set of options.
  for (profile in names(.URL_PROFILES)) {
    safe_parse_urls(dc_urls, profile = profile)
  }
  safe_parse_urls(dc_urls, protocol_handling = "strip")
  safe_parse_urls(dc_urls, protocol_handling = "https")
  safe_parse_urls(dc_urls, tld_source = "icann")
  safe_parse_urls(dc_urls, url_standard = "rfc3986",
                  scheme_relative_handling = "https")
  for (i in c(seq_along(dc_options), rev(seq_along(dc_options)))) {
    expect_identical(dc_facts(dc_urls, dc_options[[i]]), plain[[i]],
                     label = toString(dc_options[[i]]))
  }
})

test_that("a failed row keeps its route, and the bare-host reading its rule", {
  withr::defer(dc_reset())
  dc_reset()
  # RFC 3986 sections 3.1 and 3.3: `h.com:99999999999/p` is a scheme and a
  # rootless path, so its digits are no port and it parses. Behind `http://`,
  # as inference reads a host without a scheme, they are one.
  opts <- .parse_options(url_standard = "rfc3986", scheme_policy = "infer")
  urls <- c("http://h.com:99999999999/", "u@h.com:99999999999/p",
            "h.com:99999999999/p", "foo://h:99999999999/", "h|/")
  for (pass in c("cold", "warm")) {
    row <- ._stage_a_rows_cached(urls, opts)$columns
    expect_identical(row$null_row, c(TRUE, TRUE, FALSE, TRUE, TRUE))
    expect_identical(row$route, c("web", "web", "general", "general", NA))
    expect_identical(is.na(row$refusal), !is.na(row$route))
    expect_identical(is.na(row$parse_state), row$null_row)
    expect_identical(
      get_url_diagnostics(urls[1:4], url_standard = "rfc3986",
                          missing_scheme = "http"),
      list("port-out-of-integer-range", "port-out-of-integer-range",
           "transform-skipped-ineligible-scheme", "port-out-of-integer-range"),
      info = pass
    )
  }
})

test_that("a matrix and a named vector give one answer per element", {
  urls <- matrix(rep(c("http://h.com/", "foo:a", "http://127.1/"), 2), 2)
  want <- get_url_diagnostics(as.vector(urls))
  expect_identical(get_url_diagnostics(urls), want)
  expect_identical(get_url_diagnostics(c(a = "http://h.com/", b = "foo:a")),
                   want[1:2])
})

test_that("each policy helper reads the parse once and renders nothing else", {
  withr::defer(dc_reset())
  dc_reset()
  log <- new.env()
  read <- ._stage_a_rows_cached
  local_mocked_bindings(
    ._stage_a_rows_cached = function(...) {
      log$reads <- log$reads + 1L
      read(...)
    },
    ._parse_stage_b_vec = function(...) stop("Stage B ran")
  )
  helpers <- list(check_hosts, is_valid_host, check_schemes)
  for (helper in helpers) {
    for (std in c("whatwg", "rfc3986")) {
      log$reads <- 0L
      helper(dc_urls, url_standard = std)
      expect_identical(log$reads, 1L)
    }
  }
})

test_that("the policy helpers agree with the accessors", {
  withr::defer(dc_reset())
  dc_reset()
  for (i in seq_along(dc_options)) {
    options <- dc_options[[i]]
    label <- toString(options)
    get <- function(f, ...) do.call(f, c(list(dc_urls, ...), options))
    hosts <- get(check_hosts)
    schemes <- get(check_schemes)
    scheme <- get(get_scheme)
    parsed <- get(safe_parse_urls)
    expect_identical(hosts$host, get(get_host), label = label)
    expect_identical(Encoding(hosts$host), Encoding(get(get_host)),
                     label = label)
    expect_identical(hosts$host_type, get(get_host_type), label = label)
    expect_identical(schemes$scheme, scheme, label = label)
    expect_identical(schemes$scheme_class, get(get_scheme_class), label = label)
    # RFC 3986 section 3 and WHATWG's opaque path: no `//`, no authority. A
    # special scheme has one under `whatwg` however it is written, and inference
    # supplies a host without a scheme with one.
    told <- vapply(schemes$reasons, function(x) "no-authority" %in% x, NA)
    special <- scheme %in% .WHATWG_SPECIAL_SCHEMES
    slashes <- grepl("^[[:space:]]*[a-z]+:(//|\\\\)", dc_urls)
    want <- !is.na(scheme) & !slashes & is.na(parsed$host) &
      !(options$url_standard == "whatwg" & special)
    expect_identical(told, want, label = label)
  }
})

test_that("a policy helper answers each element of any character vector", {
  urls <- c("http://h_1.com/", "foo:a", "http://h_1.com/")
  want <- check_hosts(urls)
  expect_identical(check_hosts(c(a = urls[1L], urls[2:3]))$reasons,
                   want$reasons)
  # Up to pslr 1.2.2 this host has no registrable domain (pslr#42).
  registrable <- !is.na(pslr::registrable_domain("h_1.com", unknown = "na"))
  expect_identical(want$reasons[[3L]],
                   c("domain-std3-violation",
                     if (!registrable) "not-registrable",
                     "underscore-label"))
  expect_identical(want$registrable[[3L]], registrable)
  # A public suffix is not registrable with any pslr.
  expect_identical(check_hosts("http://com/")$reasons[[1L]], "not-registrable")
  # No name in the batch, one row, and no row at all.
  expect_true(is_valid_host("http://127.0.0.1/"))
  expect_true(is_valid_host("http://h.com/", "dns"))
  expect_null(names(is_valid_host("http://h.com/")))
  expect_identical(is_valid_host(character()), logical())
  expect_identical(check_schemes(character(), "http")$allowed, logical())
  expect_identical(check_schemes(character())$reasons, list())
})

test_that("a host type follows the session's suffix list", {
  # With every pslr: these answers ask it on each call. The cached ones need a
  # pslr that names its list (test-psl-use-cache.R).
  withr::defer({
    pslr::psl_use("bundled")
    dc_reset()
  })
  dc_reset()
  list_path <- withr::local_tempfile(fileext = ".dat", lines = c(
    "// ===BEGIN ICANN DOMAINS===", "com", "zzcustom",
    "// ===END ICANN DOMAINS===",
    "// ===BEGIN PRIVATE DOMAINS===", "blogspot.com",
    "// ===END PRIVATE DOMAINS==="
  ))
  urls <- c("http://a.foo.zzcustom/", "http://h.co.uk/", "http://h.com/",
            "foo://h.com/")
  for (std in c("whatwg", "rfc3986")) {
    pslr::psl_use("bundled")
    expect_identical(get_host_type(urls, url_standard = std),
                     c("reg-name", "domain", "domain", "reg-name"))
    pslr::psl_use("path", list_path)
    expect_identical(get_host_type(urls, url_standard = std),
                     c("domain", "reg-name", "domain", "reg-name"))
    expect_identical(is_valid_host(urls, "registrable", url_standard = std),
                     c(TRUE, FALSE, TRUE, FALSE))
    expect_identical(check_hosts(urls, url_standard = std)$reasons,
                     list(character(), "not-registrable", character(),
                          "not-registrable"))
  }
})
