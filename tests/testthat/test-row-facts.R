# The row facts (`.row_facts_vec()`, #39; GLOSSARY.md): the route a row took and
# which options may touch it, as Stage B reads them.

rf_seen <- function(urls, ...) {
  opts <- .parse_options(...)
  a <- ._stage_a_rows_cached(urls, opts)$columns
  facts <- .row_facts_vec(a, !a$null_row, opts)
  state <- facts$state
  facts$state <- NULL
  list(rows = data.frame(url = urls, facts), state = state)
}

rf_table <- function(...) {
  cells <- matrix(c(...), ncol = 7L, byrow = TRUE)
  data.frame(
    url = cells[, 1L], route = cells[, 2L], path_kind = cells[, 3L],
    host_kind = cells[, 4L], path_eligible = cells[, 5L] == "yes",
    host_transform_eligible = cells[, 6L] == "yes",
    semantic_transform_eligible = cells[, 7L] == "yes"
  )
}

rf_columns <- c(
  "url", "route", "path_kind", "host_kind", "path_eligible",
  "host_transform_eligible", "semantic_transform_eligible"
)

test_that("the facts follow the WHATWG parser that read the row", {
  got <- rf_seen(c(
    "http://h.com/a", "http://127.0.0.1/", "ftp://h.com/a", "file:///a",
    "foo://h.com/a", "foo:///a", "foo:/a", "mailto:a@h.com", "not a url"
  ))$rows
  expect_identical(got[rf_columns], rf_table(
    # url, route, path, host, then: path, host and HTTP(S) cleaning options
    "http://h.com/a",    "web",     "list",   "present", "yes", "yes", "yes",
    "http://127.0.0.1/", "web",     "list",   "present", "yes", "no",  "yes",
    "ftp://h.com/a",     "web",     "list",   "present", "yes", "yes", "no",
    "file:///a",         "web",     "list",   "empty",   "yes", "no",  "no",
    "foo://h.com/a",     "general", "list",   "present", "yes", "no",  "no",
    "foo:///a",          "general", "list",   "empty",   "yes", "no",  "no",
    "foo:/a",            "general", "list",   "absent",  "yes", "no",  "no",
    "mailto:a@h.com",    "general", "opaque", "absent",  "no",  "no",  "no",
    "not a url",         "refused", "opaque", "absent",  "no",  "no",  "no"
  ))
})

test_that("an rfc3986 relative path is a reference, and no path is opaque", {
  got <- rf_seen(
    c("http://h.com/a", "mailto:a@h.com", "//h.com/a", "a/../b"),
    url_standard = "rfc3986"
  )$rows
  # `//h.com/a` names a host, so the web parser reads it without its scheme.
  expect_identical(got$route, c("web", "general", "web", "reference"))
  expect_identical(got$path_kind, rep("list", 4L))
  expect_identical(got$host_kind, c("present", "absent", "present", "absent"))
  expect_false(any(got$rfc_file_bare, got$rfc_file_local))
})

test_that("web acceptance has one route for what it parses", {
  url <- c(
    "http://h.com/a", "file:/p", "file:p", "file:", "file:///p", "foo:/a"
  )
  got <- rf_seen(url, url_standard = "rfc3986", scheme_acceptance = "web")
  expect_null(got$state)
  rows <- got$rows
  # Web acceptance refuses `foo:` before any parser reads it.
  expect_identical(rows$route, c(rep("web", 5L), "refused"))
  expect_true(all(
    rows$path_eligible, rows$host_transform_eligible,
    rows$semantic_transform_eligible
  ))
  # RFC 8089 section 2 admits only the absolute path among the bare shapes.
  expect_identical(rows$rfc_file_bare, c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(rows$rfc_file_local, c(FALSE, TRUE, rep(FALSE, 4L)))
  # WHATWG gives every `file:` URL a host, so none is bare there.
  expect_false(any(
    rf_seen(url, scheme_acceptance = "web")$rows$rfc_file_bare
  ))
})

test_that("every fact has one element per row, with no rows too", {
  for (acceptance in c("general", "web")) {
    opts <- .parse_options(scheme_acceptance = acceptance)
    for (urls in list(character(), "http://h.com/", c("foo:/a", "x", NA))) {
      a <- ._stage_a_rows_cached(urls, opts)$columns
      facts <- .row_facts_vec(a, !a$null_row, opts)
      facts <- c(facts[names(facts) != "state"], facts$state)
      expect_identical(unique(lengths(facts)), length(urls))
    }
  }
})

test_that("no cleaning or rendering option changes a fact", {
  url <- c(
    "http://www.h.com/a//index.html?utm_source=x", "foo:/a/..//b",
    "mailto:a@h.com", "file:/p", "a/../b", "http://b\u00fccher.example/"
  )
  for (standard in c("whatwg", "rfc3986")) {
    for (acceptance in c("general", "web")) {
      facts <- function(...) {
        rf_seen(url, url_standard = standard, scheme_acceptance = acceptance,
                ...)
      }
      expect_identical(
        facts(
          www_handling = "strip", protocol_handling = "strip",
          index_page_handling = "strip", trailing_slash_handling = "strip",
          query_handling = "drop", port_handling = "strip_all",
          subdomain_levels_to_keep = 0, host_encoding = "unicode",
          path_encoding = "decode"
        ),
        facts(), info = paste(standard, acceptance)
      )
    }
  }
})
