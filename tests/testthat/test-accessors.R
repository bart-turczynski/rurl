test_that("get_clean_url returns expected values", {
  urls <- c("example.com", "http://test.com/page")
  expect_equal(
    unname(get_clean_url(urls, scheme_policy = "infer")),
    c("http://example.com/", "http://test.com/page")
  )
})

test_that("get_clean_url lowercases scheme + host but keeps path by default", {
  # Default is "lower_host" (RFC 3986 6.2.2.1): scheme and host fold to
  # lowercase, the case-sensitive path is preserved.
  expect_equal(
    unname(get_clean_url("Http://Example.Com/MyPath/")),
    "http://example.com/MyPath/"
  )
})

test_that("get_clean_url preserves all casing with case_handling = 'keep'", {
  # ADR 0020 D4a: under the default whatwg the parsed host is already folded,
  # so "keep" cannot be confined to clean_url and errors; rfc-syntax offers it.
  expect_error(
    get_clean_url("Http://Example.Com/MyPath/", case_handling = "keep"),
    "governs `case_handling`"
  )
  expect_equal(
    unname(get_clean_url("Http://Example.Com/MyPath/", case_handling = "keep",
                         profile = "rfc-syntax")),
    "http://Example.Com/MyPath/"
  )
})

test_that("get_clean_url handles host:port without explicit scheme", {
  expect_equal(
    unname(get_clean_url(
      "example.com:8080/path", scheme_policy = "infer",
      trailing_slash_handling = "keep"
    )),
    "http://example.com/path/"
  )
})

test_that("get_clean_url drops the query by default (byte-identical)", {
  # query_handling defaults to "drop", so a query-bearing URL cleans to the
  # historical scheme/host/path key with no "?".
  expect_equal(
    unname(get_clean_url("http://example.com/p?utm_source=nl&id=42")),
    "http://example.com/p"
  )
})

test_that("get_clean_url forwards the query engine (parity w/ safe_parse)", {
  urls <- c(
    "http://example.com/p?utm_source=nl&id=42",
    "https://Example.COM/Path/?b=2&a=1&fbclid=xyz",
    "http://e.com/nopath",
    "http://e.com/?ref=&keep=1",
    "not-a-url"
  )
  # For every engine mode + companion arg, the accessor must equal the
  # safe_parse_url(...)$clean_url it wraps.
  profiles <- list(
    list(query_handling = "keep"),
    list(query_handling = "drop"),
    list(query_handling = "filter"),
    list(query_handling = "filter", params_drop = "id"),
    list(query_handling = "filter", params_keep = "fbclid"),
    list(query_handling = "allow", params_keep = "a"),
    list(query_handling = "filter", sort_params = TRUE),
    list(query_handling = "filter", empty_param_handling = "drop"),
    list(query_handling = "keep", decode_plus = TRUE),
    list(query_handling = "filter", params_case_sensitive = TRUE)
  )
  for (p in profiles) {
    via_accessor <- unname(do.call(get_clean_url, c(list(urls), p)))
    via_engine <- vapply(
      urls,
      function(u) {
        # Scalar safe_parse_url returns clean_url = NULL on an unparseable
        # input; the accessor pins those null rows to NA (its documented
        # contract), so normalize length-0 to NA before comparing.
        cu <- do.call(safe_parse_url, c(list(u), p))$clean_url
        if (length(cu) == 0L) NA_character_ else cu
      },
      character(1),
      USE.NAMES = FALSE
    )
    expect_equal(via_accessor, via_engine, info = p$query_handling)
  }
})

test_that("get_clean_url filter mode keeps a shaped query on the clean URL", {
  expect_equal(
    unname(get_clean_url(
      "http://example.com/p?utm_source=nl&id=42",
      query_handling = "filter"
    )),
    "http://example.com/p?id=42"
  )
})

test_that("get_clean_url validates the query enum args early", {
  expect_error(get_clean_url("http://e.com/?a=1", query_handling = "bogus"))
  expect_error(
    get_clean_url("http://e.com/?a=1", empty_param_handling = "bogus")
  )
})

test_that("get_domain works with subdomains", {
  expect_equal(unname(get_domain("https://sub.example.co.uk")), "example.co.uk")
  expect_equal(unname(get_domain("http://localhost")), NA_character_)
})

test_that("get_scheme returns the parsed scheme under any protocol_handling", {
  # protocol_handling only presents the scheme in clean_url (ADR 0010,
  # With inference enabled a bare host parses as http under every value.
  expect_equal(unname(get_scheme("https://x.com")), "https")
  expect_equal(get_scheme("x.com", "http", scheme_policy = "infer"), "http")
  expect_equal(get_scheme("x.com", "none", scheme_policy = "infer"), "http")
  expect_equal(unname(get_scheme("http://x.com", "https")), "http")
})

test_that("get_parse_status returns 'ok' or 'error'", {
  expect_equal(unname(get_parse_status("example.com")), "error")
  expect_equal(unname(get_parse_status("not a url")), "error")
})

test_that("get_parse_status flags ftp correctly", {
  expect_equal(unname(get_parse_status("ftp://example.com")), "ok-ftp")
})

test_that("get_parse_status validates allowed schemes only", {
  expect_equal(unname(get_parse_status("http://example.com")), "ok")
  expect_equal(unname(get_parse_status("https://example.com")), "ok")
  expect_equal(unname(get_parse_status("ftp://example.com")), "ok-ftp")
  expect_equal(unname(get_parse_status("ftps://example.com")), "ok-ftp")
  expect_equal(unname(get_parse_status("file:///home/user/file.txt")), "ok")
})

test_that("web policy rejects otherwise valid scheme tokens", {
  x <- c("mailto:x@example.com", "s3://bucket-name", "data:text/plain,hello",
         "htp://fake.com")
  expect_identical(get_parse_status(x), rep("ok", length(x)))
  expect_identical(get_parse_status(x, scheme_acceptance = "web"),
                   rep("error", length(x)))
  # The WHATWG special authority slashes state handles ftp without slashes.
  expect_equal(unname(get_parse_status("ftp:example.com")), "ok-ftp")
})

test_that("safe_parse_url returns NULL for NA, non-character, or empty input", {
  expect_null(safe_parse_url(NA_character_))
  expect_null(safe_parse_url(""))
  expect_null(safe_parse_url(12345))
})

test_that("safe_parse_url enforces scalar input", {
  expect_error(
    safe_parse_url(c("example.com", "test.com")),
    "single URL"
  )
})

test_that("safe_parse_urls returns a data.frame with expected fields", {
  res <- safe_parse_urls(c("http://example.com", "//example.org/path", NA))
  expect_s3_class(res, "data.frame")
  expect_true(all(c(
    "original_url", "host", "clean_url", "parse_status"
  ) %in% names(res)))
  expect_equal(res$host[1], "example.com")
  expect_true(is.na(res$clean_url[2]))
  expect_equal(res$parse_status[3], "error")
})

test_that("a network-path reference needs a base under WHATWG only", {
  x <- "//example.com/path"
  expect_null(safe_parse_url(x))
  expect_identical(get_parse_status(x), "error")
  expect_identical(
    resolve_url(x, "https://other.org/", output = "clean"),
    "https://example.com/path"
  )
  res <- safe_parse_url(x, url_standard = "rfc3986")
  expect_equal(res$clean_url, "http://example.com/path")
  expect_true(is.na(res$scheme))
  expect_equal(res$parse_status, "ok-scheme-relative")
})

test_that("keep leaves the reference without a scheme, even under WHATWG", {
  x <- c("//example.com/p", "https://example.com/p")
  for (std in list(NULL, "whatwg", c(named = "whatwg"))) {
    result <- safe_parse_urls(x, url_standard = std)
    expect_identical(result$parse_status, c("error", "ok"))
    expect_identical(result$host, c(NA, "example.com"))
    expect_identical(
      get_clean_url(x, url_standard = std, scheme_relative_handling = "keep"),
      c(NA, "https://example.com/p")
    )
    expect_identical(
      safe_parse_urls(x, url_standard = std, scheme_relative_handling = "k"),
      result
    )
  }
})

test_that("profile switches follow the selector and preserve repairs", {
  x <- "//example.com/p"
  expect_null(safe_parse_url(x, profile = "rfc-syntax", url_standard = NULL))
  expect_identical(
    url_profile("rfc-syntax", url_standard = NULL)$scheme_relative_handling,
    "error"
  )
  expect_identical(
    safe_parse_url(x, profile = "whatwg", url_standard = "rfc3986")$host,
    "example.com"
  )
  expect_identical(safe_parse_url(x, profile = "browser")$scheme, "http")
  expect_null(safe_parse_url(x, profile = "browser",
                             scheme_relative_handling = "keep"))
  expect_identical(
    get_clean_url(x, profile = "whatwg", scheme_relative_handling = "https"),
    "https://example.com/p"
  )
})

test_that("web policy rejects even a special scheme outside the list", {
  expect_identical(get_parse_status("ws://example.com",
                                    scheme_acceptance = "web"), "error")
})

test_that("get_parse_status detects no-TLD hosts", {
  expect_equal(unname(get_parse_status("http://just-a-path")), "warning-no-tld")
  expect_equal(unname(get_parse_status("http://localhost")), "warning-no-tld")
  expect_equal(unname(get_parse_status("http://example.com")), "ok")
  expect_equal(
    unname(get_parse_status("http://example.invalidtld")),
    "warning-invalid-tld"
  )
  expect_equal(
    unname(get_parse_status("http://co.uk")),
    "warning-public-suffix"
  )
})

test_that(
  "get_clean_url returns NA if the URL is rejected",
  {
    expect_true(is.na(get_clean_url("mailto:user@example.com",
                                    scheme_acceptance = "web")))
    expect_true(is.na(get_clean_url("")))
  }
)

test_that("get_domain returns NA when parsed or host is missing", {
  expect_true(is.na(get_domain("mailto:user@example.com")))
  expect_true(is.na(get_domain("http:///nohost")))
  expect_true(is.na(get_domain("not a url")))
})

test_that("get_scheme returns NA when parsing fails", {
  expect_true(is.na(get_scheme("mailto:user@example.com",
                               scheme_acceptance = "web")))
  expect_true(is.na(get_scheme("not a url")))
})

test_that("get_host extracts host or returns NA", {
  expect_equal(unname(get_host("http://example.com/path")), "example.com")
  expect_equal(unname(get_host("https://sub.domain.org/")), "sub.domain.org")
  expect_equal(
    unname(get_host("Http://User:Pass@MyHost.Com:8080/SomeWhere")),
    "myhost.com"
  )
  expect_true(is.na(get_host("mailto:user@example.com")))
  expect_true(is.na(get_host("not a url")))
})

test_that("get_host respects case_handling", {
  # The host is a parsed component that url_standard governs (ADR 0020 D4a):
  # "upper" cannot be confined to clean_url here, so it errors; "lower" folds
  # the host as "lower_host" does.
  expect_error(
    get_host("http://Example.Com", case_handling = "upper"),
    "governs `case_handling`"
  )
  expect_equal(
    unname(get_host("http://Example.Com", case_handling = "lower")),
    "example.com"
  )
})

test_that("get_path extracts path or returns NA", {
  expect_equal(unname(get_path("http://example.com/test")), "/test")
  expect_equal(unname(get_path("https://x.org/hello/world")), "/hello/world")
  # Default "lower_host" preserves path casing (paths are case-sensitive).
  expect_equal(unname(get_path("HTTP://EXAMPLE.NET/A/B/C/?p=1")), "/A/B/C/")
  expect_identical(get_path("mailto:user@example.com"), "user@example.com")
  expect_true(is.na(get_path("mailto:user@example.com",
                             scheme_acceptance = "web")))
  expect_true(is.na(get_path("not a url")))
})

test_that("get_path respects case_handling", {
  expect_equal(
    unname(get_path("http://example.com/MyPath", case_handling = "keep")),
    "/MyPath"
  )
})

test_that("get_query returns string or parsed list", {
  expect_equal(unname(get_query("http://example.com/path?a=1&b=2")), "a=1&b=2")
  parsed <- get_query("http://example.com/path?a=1&a=2&b=3", format = "list")
  expect_type(parsed, "list")
  expect_equal(parsed[[1]]$a, c("1", "2"))
  expect_equal(parsed[[1]]$b, "3")
})

test_that("get_query(format = 'list') preserves encoded '&' (%26) in values", {
  # Regression: an encoded ampersand inside a value must not be treated as a
  # pair delimiter when splitting the query string.
  expect_equal(
    get_query("http://example.com/?a=1%262", format = "list")[[1]],
    list(a = "1&2")
  )
  # Scalar (string) form keeps the reserved %26 as written (RURL-utkkuuaz).
  expect_equal(
    unname(get_query("http://example.com/?a=1%262")),
    "a=1%262"
  )
})

test_that("get_query defaults reproduce the faithful raw-query edges", {
  # The fast path must keep the edges the canonical engine normalizes away.
  expect_equal(unname(get_query("http://e.com/?flag")), "flag") # not flag=
  expect_equal(unname(get_query("http://e.com/?a=b&")), "a=b&") # trailing &
  expect_equal(unname(get_query("http://e.com/?a&b=2")), "a&b=2")
  expect_true(is.na(get_query("http://e.com/nopath"))) # no query -> NA
  # Fast path (default) and identity engine invocation agree on a plain query.
  expect_equal(
    unname(get_query("http://e.com/?a=1&b=2", sort_params = TRUE)),
    "a=1&b=2"
  )
})

test_that("get_query filter mode drops trackers and keeps contentful params", {
  expect_equal(
    unname(get_query(
      "http://e.com/?utm_source=nl&id=42&fbclid=xyz",
      query_handling = "filter"
    )),
    "id=42"
  )
  # params_drop extends the denylist; params_keep rescues over it.
  expect_equal(
    unname(get_query(
      "http://e.com/?keepme=1&junk=2",
      query_handling = "filter", params_drop = "junk"
    )),
    "keepme=1"
  )
  expect_equal(
    unname(get_query(
      "http://e.com/?utm_source=nl&id=42",
      query_handling = "filter", params_keep = "utm_source"
    )),
    "utm_source=nl&id=42"
  )
})

test_that("get_query allow mode keeps only params_keep matches", {
  expect_equal(
    unname(get_query(
      "http://e.com/?a=1&id=2&b=3",
      query_handling = "allow", params_keep = "id"
    )),
    "id=2"
  )
  # Glob support (only '*').
  expect_equal(
    unname(get_query(
      "http://e.com/?p_a=1&p_b=2&q=3",
      query_handling = "allow", params_keep = "p_*"
    )),
    "p_a=1&p_b=2"
  )
  # No match -> empty query, but a present query is "" (not NA).
  expect_equal(
    unname(get_query(
      "http://e.com/?a=1", query_handling = "allow", params_keep = "zzz"
    )),
    ""
  )
})

test_that("get_query drop mode empties the query but preserves the NA row", {
  expect_equal(
    unname(get_query("http://e.com/?a=1&b=2", query_handling = "drop")),
    ""
  )
  expect_true(is.na(get_query("http://e.com/nopath", query_handling = "drop")))
  expect_equal(
    get_query("http://e.com/?a=1", query_handling = "drop", format = "list"),
    list(list())
  )
})

test_that("get_query drop-empty rescues via params_keep", {
  expect_equal(
    unname(get_query("http://e.com/?a=&b=2", empty_param_handling = "drop")),
    "b=2"
  )
  # In filter mode params_keep rescues an empty param over empty-dropping.
  expect_equal(
    unname(get_query(
      "http://e.com/?ref=&b=2",
      query_handling = "filter",
      empty_param_handling = "drop", params_keep = "ref"
    )),
    "ref=&b=2"
  )
  # In allow mode params_keep is inclusion-only: an allowed empty still drops.
  expect_equal(
    unname(get_query(
      "http://e.com/?ref=&b=2",
      query_handling = "allow",
      empty_param_handling = "drop", params_keep = c("ref", "b")
    )),
    "b=2"
  )
})

test_that("get_query sort_params stably sorts by decoded key", {
  expect_equal(
    unname(get_query("http://e.com/?c=3&a=1&b=2", sort_params = TRUE)),
    "a=1&b=2&c=3"
  )
  # Stable: repeated keys keep their original relative order.
  expect_equal(
    unname(get_query("http://e.com/?b=1&a=x&b=2", sort_params = TRUE)),
    "a=x&b=1&b=2"
  )
})

test_that("get_query decode = FALSE renders the canonical re-encoded form", {
  # Uppercase hex, unreserved decoded, reserved re-encoded.
  expect_equal(
    unname(get_query(
      "http://e.com/?a=%2f&b=%41", sort_params = TRUE, decode = FALSE
    )),
    "a=%2F&b=A"
  )
  # decode = TRUE decodes unreserved triplets only: %41 is A, and the reserved
  # %2f stays as written, hex case included (RURL-utkkuuaz).
  expect_equal(
    unname(get_query("http://e.com/?a=%2f&b=%41", sort_params = TRUE)),
    "a=%2f&b=A"
  )
  # %26 inside a value stays encoded under decode = TRUE (RURL-utkkuuaz).
  expect_equal(
    unname(get_query("http://e.com/?a=x%26y", query_handling = "filter")),
    "a=x%26y"
  )
  expect_equal(
    unname(get_query(
      "http://e.com/?a=x%26y", query_handling = "filter", decode = FALSE
    )),
    "a=x%26y"
  )
})

test_that("get_query passes opaque tokens through byte-for-byte", {
  # Malformed %zz and a lone % are opaque: unchanged in both render modes. The
  # default whatwg record keeps the two characters after a `%` that starts no
  # triplet as written (WHATWG query state; RUL-026).
  expect_equal(
    unname(get_query("http://e.com/?a=%zz", query_handling = "filter")),
    "a=%zz"
  )
  expect_equal(
    unname(get_query(
      "http://e.com/?a=%zz", query_handling = "filter", decode = FALSE
    )),
    "a=%zz"
  )
  expect_equal(
    unname(get_query("http://e.com/?a=50%", query_handling = "filter")),
    "a=50%"
  )
})

test_that("get_query decode_plus converts '+' to space in values only", {
  expect_equal(
    unname(get_query("http://e.com/?q=a+b", decode_plus = TRUE)),
    "q=a b"
  )
  expect_equal(
    unname(get_query("http://e.com/?q=a+b", decode_plus = FALSE)),
    "q=a+b"
  )
  # Canonical form (engine active): '+' -> %20 under decode_plus, else the
  # '+' as written. decode_plus = TRUE alone activates the
  # engine; the decode_plus = FALSE case needs another opt-in (sort_params) to
  # leave the raw-passthrough fast path.
  expect_equal(
    unname(get_query(
      "http://e.com/?q=a+b", decode = FALSE, decode_plus = TRUE
    )),
    "q=a%20b"
  )
  expect_equal(
    unname(get_query(
      "http://e.com/?q=a+b", decode = FALSE, decode_plus = FALSE,
      sort_params = TRUE
    )),
    "q=a+b"
  )
  # The default keep path with decode = FALSE returns the raw query verbatim.
  expect_equal(
    unname(get_query("http://e.com/?q=a+b", decode = FALSE)),
    "q=a+b"
  )
})

test_that("get_query filter mode works for format = 'list'", {
  # Multi-valued surviving param expands; grouping preserves order.
  expect_equal(
    get_query(
      "http://e.com/?utm_source=x&id=1&id=2",
      query_handling = "filter", format = "list"
    )[[1]],
    list(id = c("1", "2"))
  )
  # decode = FALSE keeps the raw spelling in the list.
  expect_equal(
    get_query(
      "http://e.com/?a=%26&b=1",
      sort_params = TRUE, format = "list", decode = FALSE
    )[[1]],
    list(a = "%26", b = "1")
  )
  # A present query whose params are all filtered out becomes an empty list.
  expect_equal(
    get_query(
      "http://e.com/?utm_source=x",
      query_handling = "filter", format = "list"
    )[[1]],
    list()
  )
})

test_that("get_query is vectorized across the engine path", {
  urls <- c(
    "http://e.com/?utm_source=x&id=1",
    "http://e.com/nopath",
    "http://e.com/?fbclid=y"
  )
  expect_equal(
    unname(get_query(urls, query_handling = "filter")),
    c("id=1", NA, "")
  )
})

test_that("get_fragment, get_port, get_user, get_password, get_userinfo work", {
  expect_equal(unname(get_fragment("http://example.com/path#frag")), "frag")
  expect_equal(unname(get_port("http://example.com:8080/path")), 8080L)
  expect_equal(unname(get_user("http://user:pass@example.com")), "user")
  expect_equal(unname(get_password("http://user:pass@example.com")), "pass")
  expect_equal(
    unname(get_userinfo("http://user:pass@example.com")),
    "user:pass"
  )
})

test_that("get_domain respects PSL source options", {
  expect_equal(
    unname(get_domain("http://sub.blogspot.com", source = "all")),
    "sub.blogspot.com"
  )
  expect_equal(
    unname(get_domain("http://sub.blogspot.com", source = "private")),
    "sub.blogspot.com"
  )
  expect_equal(
    unname(get_domain("http://sub.blogspot.com", source = "icann")),
    "blogspot.com"
  )
})

test_that("get_subdomain returns expected values", {
  expect_equal(
    unname(get_subdomain("http://www.blog.example.co.uk")),
    "www.blog"
  )
  expect_equal(
    unname(get_subdomain("http://www.blog.example.co.uk", include_www = TRUE)),
    "www.blog"
  )
  expect_true(is.na(unname(get_subdomain("http://www.example.co.uk"))))
  expect_equal(
    unname(get_subdomain("http://www.example.co.uk", include_www = TRUE)),
    "www"
  )
  labels <- get_subdomain("http://www.blog.example.co.uk", format = "labels")
  expect_equal(labels[[1]], c("www", "blog"))
})

test_that(".psl_registered_domain handles known cases correctly", {
  expect_equal(rurl:::.psl_registered_domain("example.com"), "example.com")
  expect_equal(
    rurl:::.psl_registered_domain("sub.example.co.uk"),
    "example.co.uk"
  )
  expect_equal(
    rurl:::.psl_registered_domain("sub.dev-builder.code.com"),
    NA_character_
  )
  expect_equal(
    rurl:::.psl_registered_domain("city.kawasaki.jp"),
    "city.kawasaki.jp"
  )
  expect_equal(
    rurl:::.psl_registered_domain("foo.bar.city.kawasaki.jp"),
    "city.kawasaki.jp"
  )
  expect_equal(rurl:::.psl_registered_domain("unknown.tld"), NA_character_)
  expect_equal(rurl:::.psl_registered_domain("localhost"), NA_character_)
})

test_that(".psl_registered_domain handles suffix-only domains", {
  expect_true(is.na(rurl:::.psl_registered_domain("com")))
  expect_true(is.na(rurl:::.psl_registered_domain("co.uk")))
})

test_that("PSL seam helpers handle NA/empty/section edge cases", {
  expect_true(is.na(rurl:::.psl_registered_domain(NA_character_, "all")))
  expect_true(is.na(rurl:::.psl_registered_domain("", "all")))
  expect_equal(
    rurl:::.psl_registered_domain("sub.example.com", "all"),
    "example.com"
  )
  # example.net is ICANN-only, so under the private section it has no suffix.
  expect_true(is.na(rurl:::.psl_registered_domain("example.net", "private")))

  expect_true(is.na(rurl:::.psl_public_suffix(NA_character_, "all")))
  expect_true(is.na(rurl:::.psl_public_suffix("", "all")))
  expect_equal(rurl:::.psl_public_suffix("sub.example.com", "all"), "com")
})

test_that("get_parse_status falls through to final error", {
  # A disallowed scheme (gopher) is rejected in phase 1, so the row is a null
  # row and get_parse_status reports its "error" null_value. (Previously this
  # mocked safe_parse_url to return a schemeless list; accessors now route
  # through the vector engine, so the contract is exercised with a real input.)
  expect_identical(get_parse_status("gopher://example.com",
                                    scheme_acceptance = "web"), "error")
})

test_that("get_tld matches correct TLDs across sources", {
  # Simple domains
  expect_identical(unname(get_tld("https://sub.pl")), "pl")
  expect_identical(unname(get_tld("https://sub.com.pl")), "com.pl")
  expect_identical(unname(get_tld("https://sub.google")), "google")

  # Blogspot (private)
  expect_identical(
    unname(get_tld("https://sub.blogspot.com", source = "all")),
    "blogspot.com"
  )
  expect_identical(
    unname(get_tld("https://sub.blogspot.com", source = "private")),
    "blogspot.com"
  )
  expect_identical(get_tld("https://sub.blogspot.com", source = "icann"), "com")

  # Wordpress (not a PSL private domain)
  expect_identical(get_tld("https://sub.wordpress.com", source = "all"), "com")
  expect_identical(
    unname(get_tld("https://sub.wordpress.com", source = "private")),
    NA_character_
  )
  expect_identical(
    unname(get_tld("https://sub.wordpress.com", source = "icann")),
    "com"
  )

  # Warszawa.pl (ICANN only)
  expect_identical(
    unname(get_tld("https://sub.warszawa.pl", source = "all")),
    "warszawa.pl"
  )
  expect_identical(
    unname(get_tld("https://sub.warszawa.pl", source = "private")),
    NA_character_
  )
  expect_identical(
    unname(get_tld("https://sub.warszawa.pl", source = "icann")),
    "warszawa.pl"
  )

  # Deep subdomains
  expect_identical(
    unname(get_tld("https://sub.sub.warszawa.pl", source = "all")),
    "warszawa.pl"
  )
  expect_identical(
    unname(get_tld("https://sub.sub.warszawa.pl", source = "private")),
    NA_character_
  )
  expect_identical(
    unname(get_tld("https://sub.sub.warszawa.pl", source = "icann")),
    "warszawa.pl"
  )
})

test_that("get_tld handles NA and edge cases", {
  expect_identical(unname(get_tld(NA_character_)), NA_character_)
  expect_identical(unname(get_tld("not a url")), NA_character_)
  expect_identical(unname(get_tld("http://localhost")), NA_character_)
  expect_identical(unname(get_tld("")), NA_character_)
  expect_identical(
    unname(get_tld("ftp://example.com")),
    "com"
  ) # Non-http scheme
  expect_identical(
    unname(get_tld("http://192.168.1.1")),
    NA_character_
  ) # IP address
  expect_identical(
    unname(get_tld("http://example.")),
    NA_character_
  ) # Trailing dot
})

test_that("get_tld handles internationalized domain names (IDNs)", {
  # Default host_encoding = "keep" under the default whatwg is the ASCII host
  # the host parser records (RUL-034), so a U-label host yields an A-label TLD;
  # "unicode" renders the U-label.
  expect_identical(unname(get_tld("https://石川.jp")), "xn--5rtp49c.jp")
  expect_identical(
    unname(get_tld("https://石川.jp", host_encoding = "unicode")), "石川.jp"
  )
  expect_identical(unname(get_tld("https://münchen.de")), "de")
  expect_identical(unname(get_tld("https://παράδειγμα.ελ")), "xn--qxam")
  expect_identical(
    unname(get_tld("https://παράδειγμα.ελ", host_encoding = "unicode")), "ελ"
  )
  expect_identical(unname(get_tld("https://中国.中国")), "xn--fiqs8s")
  expect_identical(
    unname(get_tld("https://中国.中国", host_encoding = "unicode")), "中国"
  )
  # An A-label host yields an A-label TLD.
  expect_identical(
    unname(get_tld("https://xn--hxajbheg2az3al.xn--qxam")), "xn--qxam"
  )
  expect_identical(get_tld("https://xn--fiqs8s.xn--fiqs8s"), "xn--fiqs8s")
  # host_encoding = "unicode" decodes A-label hosts back to Unicode.
  expect_identical(
    get_tld("https://xn--hxajbheg2az3al.xn--qxam", host_encoding = "unicode"),
    "ελ"
  )
  expect_identical(
    get_tld("https://xn--fiqs8s.xn--fiqs8s", host_encoding = "unicode"), "中国"
  )
})

test_that("domain accessors honor host_encoding (keep/idna/unicode)", {
  uni <- "https://café.münchen.de/x"
  ace <- "https://xn--caf-dma.xn--mnchen-3ya.de/x"

  # keep: under the default whatwg, the ASCII host the host parser records,
  # whichever spelling the input used (RUL-034).
  expect_identical(unname(get_domain(uni)), "xn--mnchen-3ya.de")
  expect_identical(unname(get_domain(ace)), "xn--mnchen-3ya.de")
  expect_identical(unname(get_subdomain(uni)), "xn--caf-dma")
  expect_identical(unname(get_subdomain(ace)), "xn--caf-dma")

  # idna: force A-labels regardless of input spelling.
  expect_identical(
    unname(get_domain(uni, host_encoding = "idna")), "xn--mnchen-3ya.de"
  )
  expect_identical(
    unname(get_subdomain(uni, host_encoding = "idna")), "xn--caf-dma"
  )
  expect_identical(
    unname(get_tld(ace, host_encoding = "idna")), "de"
  )

  # unicode: decode regardless of input spelling.
  expect_identical(
    unname(get_domain(ace, host_encoding = "unicode")), "münchen.de"
  )
  expect_identical(
    unname(get_subdomain(ace, host_encoding = "unicode")), "café"
  )

  # A pure-ASCII host is identical across all three encodings.
  for (enc in c("keep", "idna", "unicode")) {
    expect_identical(
      unname(get_domain("https://sub.example.co.uk/", host_encoding = enc)),
      "example.co.uk"
    )
  }
})

test_that("get_tld handles edge cases and unexpected inputs gracefully", {
  expect_identical(unname(get_tld(NA_character_)), NA_character_)
  expect_identical(unname(get_tld("")), NA_character_)
  expect_identical(unname(get_tld("not a url")), NA_character_)
  expect_identical(unname(get_tld("http://localhost")), NA_character_)
  expect_identical(unname(get_tld("http://example.")), NA_character_)
  expect_identical(unname(get_tld("http://192.168.1.1")), NA_character_)
  expect_identical(unname(get_tld("ftp://example.com")), "com")

  # IDN edge cases (host_encoding = "unicode" decodes A-labels)
  expect_identical(
    get_tld("https://xn--fiqs8s.xn--fiqs8s", host_encoding = "unicode"), "中国"
  )
  expect_identical(
    unname(get_tld("https://中国.中国", host_encoding = "unicode")), "中国"
  )
  expect_identical(
    get_tld("https://xn--hxajbheg2az3al.xn--qxam", host_encoding = "unicode"),
    "ελ"
  )
  expect_identical(
    unname(get_tld("https://παράδειγμα.ελ", host_encoding = "unicode")), "ελ"
  )

  # Weird but valid cases
  expect_identical(unname(get_tld(".com")), NA_character_)
  expect_true(is.na(rurl:::.psl_registered_domain(".com")))
  expect_identical(unname(get_tld("example")), NA_character_)
  expect_identical(unname(get_tld("example..com")), NA_character_)
})

test_that(
  ".normalize_and_punycode handles Unicode normalization and punycode encoding",
  {
    expect_match(
      unname(rurl:::.normalize_and_punycode("παράδειγμα.ελ")),
      "^xn--"
    )
    expect_identical(
      unname(rurl:::.normalize_and_punycode("ascii-only.com")),
      "ascii-only.com"
    )
  }
)

test_that(".normalize_and_punycode returns NA_character_ on error", {
  fail_encode <- function(x) stop("fail")

  result <- rurl:::.normalize_and_punycode(
    "παράδειγμα.ελ",
    encode_fn = fail_encode
  )
  expect_identical(unname(result), NA_character_)
})

test_that(".normalize_and_punycode recovers via non-strict retry", {
  # Force the strict encode to fail, then succeed on the non-strict retry,
  # exercising the inner tryCatch recovery branch (strict error -> non-strict
  # success). A non-default encode_fn bypasses the shared cache by design.
  strict_fail_encode <- function(x, strict = TRUE) {
    if (isTRUE(strict)) {
      stop("strict encode failed")
    }
    "recovered-host.example"
  }

  result <- rurl:::.normalize_and_punycode(
    "παράδειγμα.ελ",
    encode_fn = strict_fail_encode
  )
  expect_identical(unname(result), "recovered-host.example")
})

test_that(".normalize_and_punycode handles NA and empty input", {
  expect_identical(
    unname(rurl:::.normalize_and_punycode(NA_character_)),
    NA_character_
  )
  expect_identical(unname(rurl:::.normalize_and_punycode("")), "")

  identity_encode <- function(x, strict = TRUE) x
  expect_identical(
    unname(rurl:::.normalize_and_punycode(
      NA_character_, encode_fn = identity_encode
    )),
    NA_character_
  )
  expect_identical(
    unname(rurl:::.normalize_and_punycode("", encode_fn = identity_encode)),
    ""
  )
})

test_that("safe_parse_url handles www_handling options correctly", {
  # www_handling strip mode
  expect_equal(
    safe_parse_url("http://www.example.com", www_handling = "strip")$clean_url,
    "http://example.com/"
  )
  expect_equal(
    get_clean_url("http://www123.example.com", www_handling = "strip"),
    "http://example.com/"
  )
  expect_equal(
    safe_parse_url("http://example.com", www_handling = "strip")$clean_url,
    "http://example.com/"
  ) # No www to strip
  # Test with IP, strip should not apply
  expect_equal(
    safe_parse_url("http://1.2.3.4", www_handling = "strip")$clean_url,
    "http://1.2.3.4/"
  )

  # www_handling keep mode
  expect_equal(
    safe_parse_url("http://example.com", www_handling = "keep")$clean_url,
    "http://www.example.com/"
  )
  expect_equal(
    get_clean_url("http://www123.example.com", www_handling = "keep"),
    "http://www.example.com/"
  )
  expect_equal(
    safe_parse_url("http://www.example.com", www_handling = "keep")$clean_url,
    "http://www.example.com/"
  )
  # Test with empty raw_host for keep - should remain empty or NA
  # safe_parse_url with an effectively empty host after protocol strip might be
  # tricky to set up directly
  # Let's test the helper directly if possible, or ensure this path is hit.
  # For safe_parse_url, if the input is just "http://", parsed_web$host might
  # be NA or empty.
  # If input is "", it returns NULL early. If input is "http://", host is NA.
  expect_null(safe_parse_url("http://", www_handling = "keep")$host)
  # Test with IP, keep should not apply
  expect_equal(
    safe_parse_url("http://1.2.3.4", www_handling = "keep")$clean_url,
    "http://1.2.3.4/"
  )

  # www_handling = "none" (default, for completeness)
  expect_equal(
    safe_parse_url("http://www.example.com", www_handling = "none")$host,
    "www.example.com"
  )
  expect_equal(
    safe_parse_url("http://www123.example.com", www_handling = "none")$host,
    "www123.example.com"
  )
  expect_equal(
    safe_parse_url("http://example.com", www_handling = "none")$host,
    "example.com"
  )
})

test_that("case_handling lower_host keeps path casing", {
  res <- safe_parse_url(
    "http://Example.COM/Some/Path/",
    case_handling = "lower_host",
    path_encoding = "keep"
  )
  expect_equal(res$clean_url, "http://example.com/Some/Path/")
})

test_that("path_encoding decode and encode work as expected", {
  res_decode <- safe_parse_url(
    "http://example.com/a%20b",
    path_encoding = "decode"
  )
  # "decode" keeps `%20`: space is not an unreserved octet (RURL-eokizmdi).
  expect_equal(res_decode$path, "/a%20b")
  expect_equal(res_decode$clean_url, "http://example.com/a%20b")

  res_encode <- safe_parse_url(
    "http://example.com/a%20b",
    path_encoding = "encode"
  )
  expect_equal(res_encode$path, "/a%20b")
  expect_equal(res_encode$clean_url, "http://example.com/a%20b")
})

test_that("path_normalization collapses slashes and resolves dot segments", {
  # The knob's own semantics, on the arm that offers every value.
  res_slashes <- safe_parse_url(
    "http://example.com//a///b",
    path_normalization = "collapse_slashes",
    profile = "rfc-syntax"
  )
  expect_equal(res_slashes$path, "/a/b")
  # Under the default whatwg (ADR 0020 D4a) "both" collapses slashes in
  # clean_url only; the parsed path is the WHATWG path, and
  # "collapse_slashes" cannot be confined, so it errors.
  res_both <- safe_parse_url(
    "http://example.com//a///b",
    path_normalization = "both"
  )
  expect_equal(res_both$path, "//a///b")
  expect_equal(res_both$clean_url, "http://example.com/a/b")
  expect_error(
    safe_parse_url("http://example.com//a///b",
                   path_normalization = "collapse_slashes"),
    "governs `path_normalization`"
  )

  res_dot <- safe_parse_url(
    "http://example.com/a/b/../c",
    path_normalization = "dot_segments"
  )
  expect_equal(res_dot$path, "/a/c")
})

test_that("index_page_handling strips index/default pages", {
  res_strip <- safe_parse_url(
    "http://example.com/index.html",
    index_page_handling = "strip",
    trailing_slash_handling = "strip"
  )
  # The dials shape clean_url only; the path column is the parsed path
  # (ADR 0017 D2 rows 5-6, RURL-sudxboym).
  expect_equal(res_strip$path, "/index.html")
  expect_equal(res_strip$clean_url, "http://example.com")

  res_strip_keep <- safe_parse_url(
    "http://example.com/index.html/",
    index_page_handling = "strip",
    trailing_slash_handling = "keep"
  )
  expect_equal(res_strip_keep$path, "/index.html/")
  expect_equal(res_strip_keep$clean_url, "http://example.com/")
})

test_that("trailing_slash_handling strips root slash in clean_url", {
  res_strip <- safe_parse_url(
    "http://example.com",
    trailing_slash_handling = "strip"
  )
  expect_equal(res_strip$path, "/")
  expect_equal(res_strip$clean_url, "http://example.com")
})

test_that("scheme_relative_handling https forces https output", {
  res_https <- safe_parse_url(
    "//example.com/path",
    scheme_relative_handling = "https"
  )
  expect_equal(res_https$scheme, "https")
  expect_equal(res_https$clean_url, "https://example.com/path")
})

test_that("scheme_relative_handling error rejects scheme-relative URLs", {
  expect_null(safe_parse_url(
    "//example.com/path",
    scheme_relative_handling = "error"
  ))
})

test_that("host_encoding handles IDNA round-trips", {
  res_idna <- safe_parse_url(
    "http://münich.com/path",
    host_encoding = "idna"
  )
  expect_match(res_idna$clean_url, "xn--")

  res_unicode <- safe_parse_url(
    "http://xn--mnich-kva.com/path",
    host_encoding = "unicode"
  )
  expect_equal(res_unicode$clean_url, "http://münich.com/path")
})

test_that("safe_parse_url handles specific error conditions", {
  # The scalar and vector surfaces agree on an explicit web rejection.
  x <- "gopher://example.com"
  expect_null(safe_parse_url(x, scheme_acceptance = "web"))
  expect_identical(get_parse_status(x, scheme_acceptance = "web"), "error")
})

test_that(".punycode_to_unicode handles various inputs and known TLDs", {
  # Test NA input (line 278)
  expect_equal(rurl:::.punycode_to_unicode(NA_character_), NA_character_)

  # Test specific Punycode TLDs that have workarounds
  # .ελ (xn--qxam) is already covered by existing get_tld tests indirectly if
  # they pass.
  # Let's ensure direct test too for the function itself.
  expect_equal(rurl:::.punycode_to_unicode("xn--qxam"), "ελ") # .ελ

  # .рф (xn--p1ai) - Line 289
  expect_equal(rurl:::.punycode_to_unicode("xn--p1ai"), "рф")
  expect_equal(
    rurl:::.punycode_to_unicode("сайт.xn--p1ai"),
    "сайт.рф"
  )

  # .مصر (xn--wgbh1c) - Line 291
  expect_equal(rurl:::.punycode_to_unicode("xn--wgbh1c"), "مصر")
  expect_equal(
    rurl:::.punycode_to_unicode("موقع.xn--wgbh1c"),
    "موقع.مصر"
  )

  # .გე (xn--node) - Line 293
  expect_equal(rurl:::.punycode_to_unicode("xn--node"), "გე")
  expect_equal(
    rurl:::.punycode_to_unicode("საიტი.xn--node"),
    "საიტი.გე"
  )

  # Test standard punycode decoding via the default punycode backend
  expect_equal(rurl:::.punycode_to_unicode("xn--mnchen-3ya.de"), "münchen.de")
})

test_that(".punycode_to_unicode scalar seam handles decode test doubles", {
  decode_map <- function(x, strict = FALSE) {
    out <- x
    out[x == "xn--p1ai"] <- "рф"
    out[x == "bad"] <- NA_character_
    out
  }

  expect_identical(
    rurl:::.punycode_to_unicode(NA_character_, decode_fn = decode_map),
    NA_character_
  )
  expect_identical(rurl:::.punycode_to_unicode("", decode_fn = decode_map), "")
  expect_identical(
    rurl:::.punycode_to_unicode("site.xn--p1ai", decode_fn = decode_map),
    "site.рф"
  )
  expect_identical(
    rurl:::.punycode_to_unicode("bad.xn--p1ai", decode_fn = decode_map),
    "bad.рф"
  )

  wrong_shape_decode <- function(x, strict = FALSE) character(0)
  expect_identical(
    rurl:::.punycode_to_unicode(
      "xn--p1ai.example", decode_fn = wrong_shape_decode
    ),
    "xn--p1ai.example"
  )
})

test_that(".punycode_to_unicode_vec falls back after batch decode failure", {
  rurl_clear_caches()
  withr::defer(rurl_clear_caches())

  decode_one <- function(x, strict = FALSE) {
    if (length(x) > 1L) {
      stop("batch decode failed")
    }
    out <- x
    out[x == "xn--p1ai"] <- "рф"
    out[x == "xn--wgbh1c"] <- "مصر"
    out
  }

  testthat::local_mocked_bindings(
    puny_decode = decode_one,
    .package = "punycoder"
  )

  expect_identical(
    rurl:::.punycode_to_unicode_vec(c("xn--p1ai", "xn--wgbh1c")),
    c("рф", "مصر")
  )
})

test_that("Internal TLD helpers handle NA/empty/error conditions", {
  # .psl_public_suffix handles NA and empty input
  expect_equal(
    rurl:::.psl_public_suffix(NA_character_, "all"),
    NA_character_
  )
  expect_equal(
    rurl:::.psl_public_suffix("", "all"),
    NA_character_
  )

  # get_tld returns NA for edge cases (uses safe_parse_url internally now)
  expect_equal(unname(get_tld("")), NA_character_)
  expect_equal(unname(get_tld(NA_character_)), NA_character_)
})

test_that("safe_parse_url validates and applies subdomain_levels_to_keep", {
  # Validation errors
  expect_error(
    safe_parse_url("example.com", subdomain_levels_to_keep = -1),
    "subdomain_levels_to_keep must be NULL or a non-negative integer"
  )
  expect_error(
    safe_parse_url("example.com", subdomain_levels_to_keep = 1.5),
    "subdomain_levels_to_keep must be NULL or a non-negative integer"
  )
  expect_error(
    safe_parse_url("example.com", subdomain_levels_to_keep = "one"),
    "subdomain_levels_to_keep must be NULL or a non-negative integer"
  )

  # Functional behavior: strip all subdomains
  res_strip <- safe_parse_url(
    "http://deep.sub.domain.example.com",
    subdomain_levels_to_keep = 0
  )
  expect_equal(res_strip$clean_url, "http://example.com/")
  expect_equal(res_strip$domain, "example.com")

  # Functional behavior: keep N rightmost subdomain labels (counted from the
  # registered domain outward), per documented behavior.
  res_keep1 <- safe_parse_url(
    "http://deep.sub.domain.example.com",
    subdomain_levels_to_keep = 1
  )
  expect_equal(res_keep1$clean_url, "http://domain.example.com/")
  expect_equal(res_keep1$domain, "example.com")

  res_keep2 <- safe_parse_url(
    "http://deep.sub.domain.example.com",
    subdomain_levels_to_keep = 2
  )
  expect_equal(res_keep2$clean_url, "http://sub.domain.example.com/")

  # Requesting more levels than available keeps all subdomains (capped).
  res_keep_over <- safe_parse_url(
    "http://deep.sub.domain.example.com",
    subdomain_levels_to_keep = 9
  )
  expect_equal(res_keep_over$clean_url, "http://deep.sub.domain.example.com/")

  # www is preserved by www_handling = "keep" and is orthogonal to the
  # subdomain level count.
  res_www_keep1 <- safe_parse_url(
    "http://www.deep.sub.domain.example.com",
    www_handling = "keep",
    subdomain_levels_to_keep = 1
  )
  expect_equal(res_www_keep1$clean_url, "http://www.domain.example.com/")

  # Interaction with www_handling = keep
  res_www <- safe_parse_url(
    "http://www1.deep.example.com",
    www_handling = "keep",
    subdomain_levels_to_keep = 0
  )
  expect_equal(res_www$clean_url, "http://www.example.com/")

  # Cache hit path: second call should return cached result
  res_first <- safe_parse_url("example.com", subdomain_levels_to_keep = 1)
  res_second <- safe_parse_url("example.com", subdomain_levels_to_keep = 1)
  expect_identical(res_first, res_second)
})

test_that("port is returned as integer and vectorizes without error", {
  # Regression: the parse returns port as character; it must be coerced so that
  # scalar, vector, and accessor paths all yield integer / NA_integer_.
  res <- safe_parse_url("http://example.com:8080/path")
  expect_identical(res$port, 8080L)

  vec <- safe_parse_urls(c("http://example.com", "http://example.com:8080"))
  expect_identical(vec$port, c(NA_integer_, 8080L))

  expect_identical(unname(get_port("http://example.com:8080/path")), 8080L)
  expect_identical(unname(get_port("http://example.com/path")), NA_integer_)
})

test_that("bracketed IPv6 hosts are detected as IP hosts", {
  # Regression: the IPv6 detector regex was over-escaped and never matched, so
  # IPv6 hosts fell through to TLD derivation and got a spurious warning.
  res <- safe_parse_url("http://[2001:db8::1]/x")
  expect_true(res$is_ip_host)
  expect_equal(res$parse_status, "ok")
  expect_true(is.na(res$domain))
  expect_true(is.na(res$tld))
  expect_identical(unname(get_domain("http://[2001:db8::1]/x")), NA_character_)
  expect_identical(unname(get_tld("http://[2001:db8::1]/x")), NA_character_)
  # IPv4 parity (already worked; guards against regressions).
  expect_true(safe_parse_url("http://192.168.1.1/x")$is_ip_host)
})

test_that("IPv6 literals with embedded dotted-quad IPv4 are detected", {
  # RURL-tvfpeocg: ::ffff:127.0.0.1 and friends used to fall through to the
  # TLD path (is_ip_host = FALSE, warning-invalid-tld). Both the dotted and
  # hex spellings of the same address must now classify identically.
  for (u in c(
    "http://[::ffff:127.0.0.1]/", "http://[::ffff:7f00:1]/",
    "http://[::ffff:0808:0808]/", "http://[64:ff9b::8.8.8.8]/",
    "http://[::127.0.0.1]/"
  )) {
    res <- safe_parse_url(u)
    expect_true(res$is_ip_host, info = u)
    expect_equal(res$parse_status, "ok", info = u)
    expect_true(is.na(res$tld), info = u)
  }
})

test_that("get_*() accessors error if passed a parsed object, not a string", {
  # Use a hand-constructed list so the test does not depend on safe_parse_url()
  # being callable in the current R environment.
  p <- list(
    scheme = "https", host = "example.com", port = NA_integer_,
    path = "/x", query = NA_character_, fragment = NA_character_,
    user = NA_character_, password = NA_character_, domain = "example.com",
    tld = "com", is_ip_host = FALSE, clean_url = "https://example.com/x",
    parse_status = "ok", original_url = "https://example.com/x"
  )

  # .extract_from_urls path
  expect_error(get_host(p), "character vector")
  expect_error(get_clean_url(p), "character vector")
  expect_error(get_domain(p), "character vector")
  expect_error(get_scheme(p), "character vector")
  expect_error(get_path(p), "character vector")
  expect_error(get_fragment(p), "character vector")
  expect_error(get_port(p), "character vector")
  expect_error(get_user(p), "character vector")
  expect_error(get_password(p), "character vector")
  expect_error(get_userinfo(p), "character vector")
  expect_error(get_tld(p), "character vector")
  expect_error(get_parse_status(p), "character vector")

  # lapply paths
  expect_error(get_query(p), "character vector")
  expect_error(get_subdomain(p), "character vector")
})

# ---------------------------------------------------------------------------
# The standards axis on get_password() / get_query() / get_fragment() /
# get_port() (RURL-bznwelxn, epic RURL-rnobeauh)
#
# These four accessors took only presentation dials, so each was unable to
# return a value its own safe_parse_url() column carries. The tests below pin
# BOTH halves of every fix: the WHATWG spelling is reachable, and the
# source-preserving rfc3986 branch is byte-for-byte what it was. The default
# (and NULL) is "whatwg" since ADR 0020, so a call with no url_standard gets
# the WHATWG spelling.
# ---------------------------------------------------------------------------

test_that("get_userinfo() keeps a password without a user name (#85)", {
  # RFC 3986 section 3.2.1: the userinfo is what stands before the "@".
  url <- c(
    "http://:p@h.test/", "foo://:p@h.test/", "ftp://:p@h.test/",
    "http://u:p@h.test/", "http://u:@h.test/", "http://u@h.test/",
    "http://@h.test/", "http://:@h.test/", "http://h.test/", "http://[/", NA
  )
  for (standard in c("whatwg", "rfc3986")) {
    expect_identical(
      get_userinfo(url, url_standard = standard),
      c(":p", ":p", ":p", "u:p", "u", "u", NA, NA, NA, NA, NA),
      info = standard
    )
  }
})

test_that("get_password() reaches the WHATWG userinfo spelling", {
  u <- "http://u:p:q@example.com/"
  # A ":" inside the password is percent-encoded by the userinfo encode set.
  expect_identical(get_password(u, url_standard = "whatwg"), "p%3Aq")
  # ... and NOT under the source-preserving profiles.
  expect_identical(get_password(u, url_standard = "rfc3986"), "p:q")
  expect_identical(get_password(u), "p%3Aq")
  # The accessor now agrees with the column it mirrors.
  expect_identical(
    get_password(u, url_standard = "whatwg"),
    safe_parse_url(u, url_standard = "whatwg")$password
  )
})

test_that("get_query() reaches the WHATWG query spelling", {
  u <- "http://example.com/p?a=b\"c"
  # Shown undecoded here; under decode = TRUE a triplet such as %22 stays
  # encoded too (RURL-utkkuuaz), so the spellings can show there as well.
  expect_identical(
    get_query(u, decode = FALSE, url_standard = "whatwg"), "a=b%22c"
  )
  expect_identical(get_query(u, decode = FALSE), "a=b%22c")
  expect_identical(
    get_query(u, decode = FALSE, url_standard = "whatwg"),
    safe_parse_url(u, url_standard = "whatwg")$query
  )
  # The axis threads through the filtering engine too, not just the fast path.
  expect_identical(
    get_query("http://example.com/?utm_source=n&id=4\"2",
      query_handling = "filter", decode = FALSE, url_standard = "whatwg"
    ),
    "id=4%222"
  )
  # ... and through the list shape.
  expect_identical(
    get_query(u, format = "list", decode = FALSE,
      url_standard = "whatwg")[[1]]$a,
    "b%22c"
  )
})

test_that("get_fragment() reaches the WHATWG fragment spelling", {
  u <- "http://example.com/p#a\"b"
  expect_identical(get_fragment(u, url_standard = "whatwg"), "a%22b")
  expect_identical(get_fragment(u), "a%22b")
  expect_identical(
    get_fragment(u, url_standard = "whatwg"),
    safe_parse_url(u, url_standard = "whatwg")$fragment
  )
  # The fragment encode set is NOT the query set: "^" is a query-set byte but
  # a fragment-set survivor, so this pins that the right encoder is wired.
  expect_identical(get_fragment("http://example.com/p#a^b",
    url_standard = "whatwg"), "a^b")
})

test_that("get_port() reports the WHATWG default-port drop", {
  # WHATWG discards a default port during PARSING, so it is absent from the
  # parsed URL entirely -- distinct from port_handling, which only governs
  # whether a port is rendered into clean_url.
  expect_identical(get_port("http://example.com:80/",
    url_standard = "whatwg"), NA_integer_)
  expect_identical(get_port("http://example.com:80/",
    url_standard = "rfc3986"), 80L)
  expect_identical(get_port("http://example.com:80/"), NA_integer_)
  # A non-default port is unaffected in every profile.
  for (std in list(NULL, "rfc3986", "whatwg")) {
    expect_identical(
      get_port("http://example.com:8080/", url_standard = std), 8080L
    )
  }
})

test_that("the new axes leave the default output byte-identical", {
  urls <- c(
    "http://u:p@example.com:8080/a/b?x=1&y=2#frag",
    "https://example.com/",
    "ftp://alice:secret@ftp.example.com/file.txt",
    "not a url"
  )
  # Passing the arguments at their documented defaults must be a no-op, which
  # (NULL reads as the default "whatwg", ADR 0020).
  expect_identical(
    get_password(urls),
    get_password(urls, scheme_policy = "infer", scheme_acceptance = "web",
      url_standard = NULL)
  )
  expect_identical(
    get_port(urls),
    get_port(urls, scheme_policy = "infer", scheme_acceptance = "web",
      url_standard = NULL)
  )
  expect_identical(
    get_fragment(urls),
    get_fragment(urls, scheme_policy = "infer", scheme_acceptance = "web",
      url_standard = NULL)
  )
  expect_identical(
    get_query(urls, decode = FALSE),
    get_query(urls, decode = FALSE, scheme_policy = "infer",
      scheme_acceptance = "web", url_standard = NULL)
  )
})
