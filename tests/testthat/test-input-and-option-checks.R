# Options, inputs, diagnostics and statuses that every function reads alike
# (#137).

# --- options -----------------------------------------------------------------

test_that("check_hosts() names a rule it does not know", {
  url <- "http://a.example/"
  expect_error(check_hosts(url, rules = c("web", "registrble")),
               "`rules` takes .*\"registrable\".*, not \"registrble\"")
  expect_error(check_hosts(url, rules = "registrble"), "not \"registrble\"")
  expect_error(check_hosts(url, rules = character()), "`rules` takes")
  expect_error(check_hosts(url, rules = NA_character_), "`rules` takes")
  expect_error(check_hosts(url, rules = 1), "`rules` takes")
  expect_identical(check_hosts(url, rules = NULL), check_hosts(url))
  expect_named(check_hosts(url, rules = c("seo", "reg")),
               c("url", "host", "host_type", "seo", "registrable", "reasons"))
})

test_that("query_param_summary() checks its options", {
  url <- "http://a.example/?a=1"
  for (option in c("params_keep", "params_drop")) {
    call <- function(value) {
      do.call(query_param_summary, c(url, stats::setNames(list(value), option)))
    }
    expect_error(call(factor("a")),
                 paste(option, "must be NULL or a character vector"))
    expect_identical(call("a")$would_drop, option == "params_drop")
  }
  for (option in c("params_case_sensitive", "decode_plus")) {
    expect_error(
      do.call(query_param_summary, c(url, stats::setNames(list(NA), option))),
      paste(option, "must be a single logical")
    )
  }
})

test_that("url_profile() shows every option that the call adds", {
  knobs <- setdiff(.PROFILE_KNOBS, names(.URL_STANDARD_PROFILES$whatwg))
  for (profile in .url_profile_choices) {
    for (knob in knobs) {
      value <- if (knob == "url_standard") "whatwg" else .OPTIONS[[knob]][[2L]]
      added <- stats::setNames(list(value), knob)
      got <- do.call(url_profile, c(profile, added))
      expect_true(got$customized, info = paste(profile, knob))
      expect_identical(got[[knob]], value, info = paste(profile, knob))
    }
  }
  got <- url_profile("seo", scheme_policy = "infer")
  expect_identical(got$scheme_policy, "infer")
  expect_identical(url_profile("seo", path_normalization = "both")
                   $path_normalization, "both")
  expect_false(url_profile("seo")$customized)
})

test_that("rurl_cache_config() sets every value it was given or none", {
  before <- rurl_cache_info()
  withr::defer(rurl_cache_config(
    full_parse = before$enabled[before$cache == "full_parse"],
    max_full_parse = before$max_entries[before$cache == "full_parse"]
  ))
  expect_error(rurl_cache_config(full_parse = FALSE, max_full_parse = 0),
               "max_full_parse")
  expect_identical(rurl_cache_info(), before)
  after <- rurl_cache_config(full_parse = FALSE, max_full_parse = 7)
  row <- after$cache == "full_parse"
  expect_false(after$enabled[row])
  expect_identical(after$max_entries[row], 7)
  expect_identical(after[!row, ], before[!row, ])
})

test_that("a flag that is no single TRUE or FALSE is an error by its name", {
  url <- "http://a.example/?a=1"
  for (option in c("decode", "sort_params", "params_case_sensitive",
                   "decode_plus")) {
    for (value in list(NA, "yes", c(TRUE, FALSE), NULL)) {
      args <- c(list(url, query = "drop_trackers"),
                stats::setNames(list(value), option))
      if (option != "decode" && is.null(value)) {
        # For an option behind `...`, NULL is the default.
        expect_identical(do.call(get_query, args), "a=1")
      } else {
        expect_error(do.call(get_query, args),
                     paste(option, "must be a single logical"))
      }
    }
  }
  for (option in c("params_keep", "params_drop")) {
    args <- c(list(url), stats::setNames(list(1), option))
    expect_error(do.call(get_query, args),
                 paste(option, "must be NULL or a character vector"))
  }
  # Whether or not an address has a subdomain.
  expect_error(get_subdomain("http://example.com/", include_www = "yes"),
               "include_www must be a single logical")
})

test_that("subdomain_levels_to_keep is a finite number", {
  for (value in c(Inf, NaN)) {
    expect_error(
      get_clean_url("http://a.example/", subdomain_levels_to_keep = value),
      "subdomain_levels_to_keep must be NULL or a non-negative integer"
    )
  }
})

test_that("path_normalization = NULL is the default", {
  url <- "http://a.example/x/..//b"
  expect_identical(get_clean_url(url, path_normalization = NULL),
                   get_clean_url(url))
  expect_identical(safe_parse_url(url, path_normalization = NULL),
                   safe_parse_url(url))
  expect_identical(safe_parse_urls(url, path_normalization = NULL,
                                   profile = "seo"),
                   safe_parse_urls(url, profile = "seo"))
  expect_identical(tidy_url(url, path_normalization = NULL), tidy_url(url))
  expect_identical(
    resolve_clean("c", url, path_normalization = NULL),
    resolve_clean("c", url)
  )
  expect_identical(url_profile("seo", path_normalization = NULL),
                   url_profile("seo"))
  # The two spellings together: a given one beside NULL is no conflict.
  expect_identical(
    get_clean_url(url, path_normalization = "both", path_normalisation = NULL),
    get_clean_url(url, path_normalization = "both")
  )
  expect_identical(
    get_clean_url(url, path_normalization = NULL, path_normalisation = "both"),
    get_clean_url(url, path_normalization = "both")
  )
  both <- url_profile("seo", path_normalization = "both")
  expect_identical(url_profile("seo", path_normalization = "both",
                               path_normalisation = NULL), both)
  expect_identical(url_profile("seo", path_normalization = NULL,
                               path_normalisation = "both"), both)
})

test_that("url_profile() takes each option once", {
  twice <- list("seo", "keep", "drop")
  names(twice) <- c("", "query_handling", "query_handling")
  expect_error(do.call(url_profile, twice), "`query_handling` comes twice")
})

test_that("a join refuses a value it does not know with its own class", {
  x <- data.frame(u = "http://a.example/")
  for (option in c("relationship", "multiple", "invalid", "warnings")) {
    args <- c(list(x, x, by = "u"), stats::setNames(list("al1"), option))
    err <- expect_error(do.call(url_inner_join, args),
                        class = "rurl_url_join_input_error")
    expect_s3_class(err, "rurl_url_join_error")
    expect_match(conditionMessage(err), paste0("`", option, "` must be one of"))
  }
  expect_error(url_inner_join(x, x, by = "u", engine = 1), "engine must be",
               class = "rurl_url_join_input_error")
})

# --- inputs ------------------------------------------------------------------

# Every function that takes a vector of URLs, by the name of its first argument.
strings_readers <- list(
  get_parse_status, get_clean_url, get_domain, get_scheme, get_host, get_path,
  get_query, get_fragment, get_port, get_user, get_password, get_userinfo,
  get_subdomain, get_tld, get_host_type, get_url_diagnostics, get_scheme_class,
  get_parse_verdicts, check_hosts, check_schemes, is_valid_host, tidy_url,
  query_param_summary, get_mailto_recipients, safe_parse_urls, serialize_url,
  get_url_key, format_url, url_readings
)

test_that("a column of nothing but NA reads as missing URLs", {
  for (i in seq_along(strings_readers)) {
    read <- strings_readers[[i]]
    expect_identical(read(c(NA, NA)), read(c(NA_character_, NA)), info = i)
    expect_identical(read(logical()), read(character()), info = i)
  }
  expect_identical(get_host(c(NA, NA)), c(NA_character_, NA))
  expect_identical(check_hosts(NA)$url, NA_character_)
})

test_that("a factor reads as its labels", {
  url <- c("http://b.example/?q=1", "mailto:a@b.example", "http://a.example/")
  for (i in seq_along(strings_readers)) {
    read <- strings_readers[[i]]
    suppressMessages(expect_identical(read(factor(url)), read(url), info = i))
  }
  expect_identical(safe_parse_url(factor(url[[1L]])), safe_parse_url(url[[1L]]))
})

test_that("anything else is an error that names the argument", {
  parsed <- safe_parse_url("http://a.example/")
  for (value in list(parsed, 1, c(NA, TRUE))) {
    expect_error(get_host(value), "`url` must be a character vector")
    expect_error(check_hosts(value), "`url` must be a character vector")
    expect_error(query_param_summary(value), "`urls` must be a character")
  }
})

test_that("get_mailto_recipients() takes a named vector", {
  url <- c(first = "mailto:a@b.example,c@d.example")
  expect_no_warning(got <- get_mailto_recipients(url))
  expect_identical(got, get_mailto_recipients(unname(url)))
  expect_identical(nrow(got), 2L)
})

# --- diagnostics and status --------------------------------------------------

test_that("a suffix without a dot is a public suffix", {
  url <- c("http://com/", "http://com./", "http://co.uk/", "http://localhost/")
  expect_identical(get_parse_status(url), c(
    rep("warning-public-suffix", 3L), "warning-no-tld"
  ))
  expect_identical(get_parse_verdicts(url)$layer3_annotation_state,
                   c(rep("known", 3L), "unknown"))
})

test_that("a URL that web acceptance refuses for its host has no parts", {
  url <- c("http:example.com", "ftp:a", "http:///p", "file:etc", "//")
  args <- list(url_standard = "rfc3986", scheme_acceptance = "web")
  call <- function(fn, x = url) do.call(fn, c(list(x), args))
  for (u in url) {
    expect_null(call(safe_parse_url, u), info = u)
  }
  none <- rep(NA_character_, length(url))
  for (fn in list(get_scheme, get_host, get_path, get_host_type)) {
    expect_identical(call(fn), none)
  }
  expect_identical(call(get_parse_status), rep("error", length(url)))
  verdicts <- call(get_parse_verdicts)
  expect_identical(verdicts$layer1_syntax_verdict, rep("fail", length(url)))
  expect_false("rejected-scheme" %in% verdicts$layer2_policy_verdict)
  # A `file:` URL needs none, with an absolute path.
  expect_identical(call(get_path, c("file:/etc", "file:///etc")),
                   c("/etc", "/etc"))
})

test_that("the path facts are about the path that the URL has", {
  has <- function(url, token, ...) token %in% get_url_diagnostics(url, ...)
  dot <- "encoded-dot-segment"
  byte <- "encoded-reserved-path-byte"
  # No segment of an opaque path is resolved, nor one of a reference.
  expect_false(has("data:,a/%2e%2e/b", dot))
  expect_false(has("a/%2e%2e/b", dot, url_standard = "rfc3986"))
  for (standard in c("whatwg", "rfc3986")) {
    expect_true(has("http://h.example/%2e%2e/b", dot, url_standard = standard))
    expect_false(has("http://h.example/a%2Fb/../c", byte,
                     url_standard = standard))
    expect_true(has("http://h.example/a%2Fb/./c", byte,
                    url_standard = standard))
  }
  expect_true(has("mailto:a%2Fb/../c", byte))
})

test_that("a bracketed mail domain holds printable ASCII alone", {
  form <- function(domain) {
    get_mailto_recipients(paste0("mailto:a@", domain))$mailto_domain_form
  }
  for (code in c(9L, 10L, 13L, 32L, 91L, 92L, 93L, 127L)) {
    expect_identical(form(sprintf("%%5Bx%%%02Xy%%5D", code)), "invalid",
                     info = code)
  }
  expect_identical(form("%5Bx%E2%98%83%5D"), "invalid")
  expect_identical(form("%5B%5D"), "bracketed-domain")
  expect_identical(form("%5B!Z%5E~%5D"), "bracketed-domain")
})

test_that("an empty fragment is a fragment on a WebSocket URL", {
  for (url in c("ws://e.example/#", "wss://e.example/#", "ws://e.example/#a")) {
    expect_true("ws-fragment-forbidden" %in% get_url_diagnostics(url))
  }
  expect_false(
    "ws-fragment-forbidden" %in% get_url_diagnostics("ws://e.example/")
  )
})

# --- parameter patterns ------------------------------------------------------

test_that("a pattern with several stars is fast on a very long name", {
  names <- strrep("a", 1e5)
  for (glob in c("*a*a*a*b", "*a*b*", "*a*ab*ac*x")) {
    for (case in c(TRUE, FALSE)) {
      seconds <- cpu_seconds(
        hit <- .param_matches(names, .compile_param_matcher(glob, case))
      )
      expect_false(hit)
      expect_lt(seconds, 5)
    }
  }
})

test_that("a pattern with several stars finds what one regex would", {
  glob <- c("*a*b*", "a*b*a", "*ab*ab", "a**b", "**", "*a", "a*", "*ab*b*")
  letters <- c("", "a", "b")
  name <- unique(apply(expand.grid(rep(list(letters), 6L)), 1L, paste,
                       collapse = ""))
  for (g in glob) {
    plain <- paste0("^", gsub("*", ".*", g, fixed = TRUE), "$")
    for (case in c(TRUE, FALSE)) {
      expect_identical(.param_matches(name, .compile_param_matcher(g, case)),
                       grepl(plain, name), info = g)
    }
  }
})
