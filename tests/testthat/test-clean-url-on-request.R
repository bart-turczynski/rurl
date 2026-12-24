# The clean URL is built only for a caller that returns it (#39, ADR 0003).
# `.clean_url_vec()` and `.cleaned_host_vec()` are the module's two entries
# (R/clean-url.R), so counting calls to them shows who goes in.

cor_urls <- c(
  "http://www.h.com/a/index.html?id=1", "foo:/a/..//b", "mailto:a@h.com",
  "https://b.co.uk:8443/", "not a url", NA
)

cor_entries <- function(code) {
  log <- new.env()
  log$calls <- character()
  build <- .clean_url_vec
  clean_host <- .cleaned_host_vec
  local_mocked_bindings(
    .clean_url_vec = function(...) {
      log$calls <- c(log$calls, "clean_url")
      build(...)
    },
    .cleaned_host_vec = function(...) {
      log$calls <- c(log$calls, "host")
      clean_host(...)
    }
  )
  force(code)
  unique(log$calls)
}

test_that("get_host() without host cleaning never enters the module", {
  for (standard in c("whatwg", "rfc3986")) {
    for (acceptance in c("general", "web")) {
      expect_identical(cor_entries(get_host(
        cor_urls, url_standard = standard, scheme_acceptance = acceptance
      )), character())
    }
  }
})

test_that("no other function that returns a column or verdict enters it", {
  for (f in list(
    get_domain, get_subdomain, get_tld, get_scheme, get_path, get_query,
    get_fragment, get_port, get_user, get_password, get_userinfo,
    get_parse_status, get_parse_verdicts, query_param_summary,
    check_schemes, get_mailto_recipients
  )) {
    expect_identical(cor_entries(f(cor_urls)), character())
  }
  sides <- data.frame(url = cor_urls)
  expect_identical(
    cor_entries(url_inner_join(sides, sides, by = "url", warnings = "reject",
                               invalid = "drop")),
    character()
  )
  # The status and the parsed path ignore these options, so nothing is built.
  expect_identical(
    cor_entries(get_parse_status(cor_urls, www_handling = "strip")),
    character()
  )
  expect_identical(
    cor_entries(get_path(cor_urls, index_page_handling = "strip")),
    character()
  )
})

test_that("the host check uses the host-cleaning step and nothing more", {
  urls <- "https://a.example.com/"
  expect_identical(
    cor_entries(get_host(urls, www_handling = "strip")), "host"
  )
  expect_identical(
    cor_entries(get_domain(urls, subdomain_levels_to_keep = 0)), "host"
  )
  # It still refuses on one row among many, and only where that row changes.
  urls <- c(urls, "https://www.example.com/", "foo://www.h.com/")
  expect_error(get_host(urls, www_handling = "strip"),
               "www_handling would change the host", fixed = TRUE)
  expect_identical(get_host(urls[-2L], www_handling = "strip"),
                   c("a.example.com", "www.h.com"))
})

test_that("the functions that return clean_url still build it", {
  expect_true("clean_url" %in% cor_entries(get_clean_url(cor_urls)))
  expect_true("clean_url" %in% cor_entries(safe_parse_urls(cor_urls)))
  expect_true("clean_url" %in% cor_entries(safe_parse_url(cor_urls[[1L]])))
})

test_that("a result without the clean URL has no such column", {
  opts <- .parse_options()
  all <- ._parse_urls_cached(cor_urls, opts)
  rest <- ._parse_urls_cached(cor_urls, opts, with_clean_url = FALSE)
  expect_identical(setdiff(names(all), names(rest)), "clean_url")
  expect_identical(rest[names(rest)], all[names(rest)])
  expect_identical(attr(rest, "verdicts"), attr(all, "verdicts"))
  expect_identical(attr(rest, "null_row"), attr(all, "null_row"))
})
