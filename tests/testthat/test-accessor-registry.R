skip_on_cran()

# A function for one part returns the column that safe_parse_urls() has for it,
# under every option that moves that column (RURL-lipzdisu). An accessor without
# one of them can't reach a value that its column carries, and nothing else in
# the suite would notice: get_port() once missed the default port that "whatwg"
# leaves out, and get_password() the way it writes a password (RURL-bznwelxn).

ar_urls <- c(
  "http://u'v:p\"w@WWW.b.Example.com:80/A%41//x/../%7Eb?b='2%20#f<g",
  "https://www.blog.example.co.uk:8443/a/?q#",
  "http://b\u00fccher.blogspot.com",
  "http://xn--bcher-kva.example/caf%C3%A9", "ftp://example.org/p", "foo:bar",
  "//example.com/p", "example.com/q", "http://1.2.3/", "not a url", NA
)

# The accessor of each column.
ar_columns <- c(
  get_scheme = "scheme", get_host = "host", get_port = "port",
  get_path = "path", get_query = "query", get_fragment = "fragment",
  get_user = "user", get_password = "password", get_domain = "domain",
  get_tld = "tld", get_parse_status = "parse_status"
)

# The options that say which URL is read, by which standard and list, and how a
# part is written. The others shape the clean URL alone.
ar_options <- list(
  url_standard = c("whatwg", "rfc3986"),
  scheme_acceptance = c("general", "web"),
  missing_scheme = c("http", "https"),
  tld_source = c("all", "icann", "private"),
  host_encoding = c("keep", "idna", "unicode"),
  path_encoding = c("keep", "decode", "encode")
)

test_that("an accessor takes each option that moves its column", {
  moved <- list()
  for (fn in names(ar_columns)) {
    accessor <- get(fn)
    column <- ar_columns[[fn]]
    plain <- safe_parse_urls(ar_urls)[[column]]
    for (option in names(ar_options)) {
      for (value in ar_options[[option]]) {
        arg <- stats::setNames(list(value), option)
        want <- do.call(safe_parse_urls, c(list(ar_urls), arg))[[column]]
        if (!identical(want, plain)) {
          moved[[fn]] <- union(moved[[fn]], option)
          got <- do.call(accessor, c(list(ar_urls), arg))
          # The column of an empty query or fragment is NA, its accessor's
          # answer is "" (`?get_query`).
          if (fn %in% c("get_query", "get_fragment")) {
            got[which(got == "")] <- NA
          }
          expect_identical(got, want, info = paste(fn, option, value))
        }
      }
    }
  }
  # The corpus moves them, so that the loop has something to compare.
  expect_true("tld_source" %in% moved$get_domain)
  expect_true("host_encoding" %in% moved$get_host)
  expect_true("path_encoding" %in% moved$get_path)
  expect_true("url_standard" %in% moved$get_password)
  expect_true(all(vapply(moved, function(x) "missing_scheme" %in% x, NA)[
    c("get_scheme", "get_host", "get_path", "get_domain", "get_tld")
  ]))
})

test_that("the accessors that return lists offer them in `format`", {
  expect_true("list" %in% eval(formals(get_query)$format))
  expect_true("labels" %in% eval(formals(get_subdomain)$format))
})
