# Tests for the public `profile` axis and the url_profile() inspector
# (ADR 0012 Layer 6b, RURL-djmgzjmr).

test_that("url_profile() resolves each bundle to its exact knob set", {
  expect_identical(
    url_profile("browser"),
    list(
      url_standard = "whatwg",
      scheme_acceptance = "general",
      scheme_policy = "infer",
      scheme_relative_handling = "http",
      fixup_posture = "browser",
      credential_handling = "strip",
      customized = FALSE
    )
  )
  expect_identical(
    url_profile("whatwg"),
    list(
      url_standard = "whatwg",
      scheme_acceptance = "general",
      scheme_policy = "require",
      scheme_relative_handling = "error",
      credential_handling = "strip",
      customized = FALSE
    )
  )
  expect_identical(
    url_profile("rfc-syntax"),
    list(
      url_standard = "rfc3986",
      scheme_acceptance = "general",
      scheme_policy = "require",
      scheme_relative_handling = "keep",
      path_normalization = "none",
      case_handling = "keep",
      path_identity = "none",
      credential_handling = "strip",
      customized = FALSE
    )
  )
  expect_identical(
    url_profile("seo"),
    list(
      url_standard = "whatwg",
      scheme_acceptance = "web",
      protocol_handling = "https",
      www_handling = "strip",
      trailing_slash_handling = "strip",
      index_page_handling = "strip",
      host_encoding = "unicode",
      query_handling = "drop",
      port_handling = "exclude",
      credential_handling = "strip",
      customized = FALSE
    )
  )
})

test_that("canonical is an alias resolving identically to seo", {
  expect_identical(url_profile("canonical"), url_profile("seo"))
})

test_that("explicit overrides win and flag customized", {
  res <- url_profile("browser", scheme_policy = "require")
  expect_identical(res$scheme_policy, "require")
  expect_true(res$customized)
  # a pure bundle is not customized
  expect_false(url_profile("browser")$customized)
})

test_that("a url_standard = NULL override reads as \"whatwg\" (ADR 0020 D4)", {
  # NULL means "whatwg" everywhere, so url_profile() reports the standard the
  # parse uses. It used to resolve NULL with match.arg(), which picks the
  # first choice, "rfc3986".
  expect_identical(
    url_profile("seo", url_standard = NULL)$url_standard, "whatwg"
  )
  expect_identical(
    url_profile("rfc-syntax", url_standard = NULL)$url_standard, "whatwg"
  )
  expect_identical(
    url_profile("rfc-syntax", url_standard = NULL)$url_standard,
    rurl:::.parse_options(url_standard = NULL)$url_standard
  )
})

test_that("url_profile() rejects unknown profiles and overrides", {
  expect_error(url_profile("nope"), "profile must be NULL")
  expect_error(url_profile(), "requires a profile name")
  expect_error(
    url_profile("browser", not_a_knob = "x"),
    "does not recognize override"
  )
})

test_that("profile = NULL is byte-identical to omitting the argument", {
  url <- "http://www.Example.com/index.html?utm_source=x&id=1"
  expect_identical(
    safe_parse_url(url, profile = NULL),
    safe_parse_url(url)
  )
  expect_identical(
    get_clean_url(url, profile = NULL),
    get_clean_url(url)
  )
  expect_identical(
    safe_parse_urls(c(url, "example.com"), profile = NULL),
    safe_parse_urls(c(url, "example.com"))
  )
})

test_that("browser profile repairs and http-prepends", {
  # `;` -> `:` repair via the bounded fixer
  fixed <- safe_parse_url("http;//example.com", profile = "browser")
  expect_identical(fixed$parse_status, "ok")
  expect_identical(fixed$scheme, "http")
  expect_identical(fixed$host, "example.com")
  # scheme-less host-shaped input gains http (scheme_policy = "infer")
  prepended <- safe_parse_url("example.com", profile = "browser")
  expect_identical(prepended$parse_status, "ok")
  expect_identical(prepended$scheme, "http")
})

test_that("whatwg profile rejects scheme-less input", {
  # safe_parse_url() returns NULL for a rejected scalar input (existing scalar
  # contract), so the rejection surfaces as a NULL result.
  expect_null(safe_parse_url("example.com", profile = "whatwg"))
  # in the vectorized wrapper the same input becomes an "error" row.
  res <- safe_parse_urls("example.com", profile = "whatwg")
  expect_identical(res$parse_status, "error")
})

test_that("rfc-syntax profile parses without normalizing", {
  res <- safe_parse_url("http://EXAMPLE.com/a/../b", profile = "rfc-syntax")
  expect_identical(res$parse_status, "ok")
  # case preserved (case_handling = "keep")
  expect_true(grepl("EXAMPLE", res$clean_url, fixed = TRUE))
  # dot-segments preserved (path_normalization = "none")
  expect_true(grepl("/a/../b", res$clean_url, fixed = TRUE))
})

test_that("rfc-syntax authorized exception is profile-only", {
  # A DIRECT (no-profile) call combining rfc3986 with path_normalization="none"
  # must STILL be rejected exactly as today (ADR 0007 conflict matrix intact).
  expect_error(
    safe_parse_url(
      "http://example.com/a/../b",
      url_standard = "rfc3986",
      path_normalization = "none"
    ),
    "governs"
  )
})

test_that("seo profile cleans origin URLs", {
  out <- get_clean_url(
    "http://www.example.com/index.html?utm_source=x",
    profile = "seo"
  )
  # seo strips the trailing slash (trailing_slash_handling = "strip")
  expect_identical(out, "https://example.com")
})

# --- the clean-URL definition (RURL-hcntbqku, ADR 0017) ----------------------
#
# A clean URL is a LOSSY POLICY PROJECTION of a WHATWG-parsed URL, never a
# separate, weaker construction. These pin the definition items the `seo`
# bundle carries; each was verified to FAIL against the pre-change bundle.

test_that("seo: folders resolve -- no dot segment survives cleaning", {
  expect_identical(
    get_clean_url("http://example.com/a/./b/../c", profile = "seo"),
    "https://example.com/a/c"
  )
  # the compounding case: index-page strip on a path that still needs resolving
  expect_identical(
    get_clean_url("http://example.com/a/./b/../index.html", profile = "seo"),
    "https://example.com/a"
  )
  # corpus sweep: no cleaned SEO output carries "/./" or "/../"
  corpus <- read.csv(
    testthat::test_path("fixtures", "parse-corpus.csv"),
    stringsAsFactors = FALSE
  )$url
  cleaned <- get_clean_url(corpus, profile = "seo")
  cleaned <- cleaned[!is.na(cleaned)]
  expect_false(any(grepl("/\\./|/\\.\\./", cleaned)))
  expect_false(any(grepl("/\\.$|/\\.\\.$", cleaned)))
})

test_that("seo: the trailing-slash strip never leaves a dots-only authority", {
  # RUL-005 (ADR 0017 D1, RURL-otwfjvnf). The parse is untouched: `.` stays an
  # accepted host at `warning-invalid-tld`. On the cleaning surface, D2 row 5
  # does not apply when stripping would leave an authority that is only dots.
  rows <- c(
    "http://./" = "https://./",
    "http://." = "https://./", # WHATWG parse gives path "/"
    "http://../" = "https://../",
    "http://.../" = "https://.../",
    "http://a./" = "https://a.", # root-dot FQDN: unaffected
    "http://example.com./" = "https://example.com.", # unaffected
    "http://./x/" = "https://./x" # non-empty path still strips
  )
  out <- get_clean_url(names(rows), profile = "seo")
  expect_identical(out, unname(rows))
  # No seo output ever ends in "://" followed by dots alone.
  expect_false(any(grepl("://\\.+$", out)))
})

test_that("seo: the domain is Unicode regardless of the input spelling", {
  # host_encoding = "keep" echoed whichever spelling the input used, so the
  # same site yielded xn-- from one row and Unicode from the next.
  expect_identical(
    get_clean_url("https://xn--mnchen-3ya.de/a", profile = "seo"),
    "https://münchen.de/a"
  )
  for (host in c("łódź.pl", "домен.рф", "münchen.de", "例え.テスト")) {
    unicode_url <- paste0("http://", host, "/a")
    puny_host <- get_host(
      unicode_url,
      url_standard = "whatwg", host_encoding = "idna"
    )
    expect_identical(
      get_clean_url(unicode_url, profile = "seo"),
      get_clean_url(paste0("http://", puny_host, "/a"), profile = "seo")
    )
  }
})

# The port (RUL-045, #107). `:8080` can be another site, and the help says so;
# the tidy form drops every port all the same, as it drops the query.
.seo_port_urls <- c(
  "http://example.com:80/a", "http://example.com:443/a",
  "http://example.com:8080/a#top", "https://example.com:80/a",
  "https://example.com:443/a", "https://example.com:8443/a"
)

test_that("seo: neither the fragment nor any port survives", {
  one <- rep("https://example.com/a", length(.seo_port_urls))
  for (profile in c("seo", "canonical")) {
    expect_no_condition(
      out <- get_clean_url(.seo_port_urls, profile = profile)
    )
    expect_identical(out, one, info = profile)
    expect_identical(
      safe_parse_urls(.seo_port_urls, profile = profile)$clean_url, one
    )
    expect_identical(
      safe_parse_url(.seo_port_urls[3L], profile = profile)$clean_url, one[1L]
    )
    expect_identical(
      resolve_url("/a", "http://example.com:8080/", profile = profile,
                  output = "clean"), one[1L]
    )
  }
  # The port itself is a part, which no profile changes.
  expect_identical(
    safe_parse_urls(.seo_port_urls, profile = "seo")$port,
    c(NA, 443L, 8080L, 80L, NA, 8443L)
  )
})

test_that("seo: an http URL that shows a port stays http", {
  # RUL-016 (b) still decides which port is the default one: that of the scheme
  # as read, so `:443` on an http URL is none.
  kept <- c(
    "https://example.com/a", "http://example.com:443/a",
    "http://example.com:8080/a", "https://example.com:80/a",
    "https://example.com/a", "https://example.com:8443/a"
  )
  literal <- c(
    "http://example.com:80/a", "http://example.com:443/a",
    "http://example.com:8080/a", "https://example.com:80/a",
    "https://example.com:443/a", "https://example.com:8443/a"
  )
  clean <- function(...) {
    out <- get_clean_url(.seo_port_urls, profile = "seo", ...)
    expect_identical(
      safe_parse_urls(.seo_port_urls, profile = "seo", ...)$clean_url, out
    )
    expect_identical(
      safe_parse_url(.seo_port_urls[2L], profile = "seo", ...)$clean_url,
      out[2L]
    )
    out
  }
  expect_identical(clean(port_handling = "strip_default"), kept)
  expect_identical(clean(port_handling = "keep"), literal)
  expect_identical(
    clean(port_handling = "strip_default", url_standard = "rfc3986"), kept
  )
  # A URL without a port is https as ever, and so is one whose port is dropped.
  expect_identical(
    get_clean_url(
      c("http://example.com/a", "http://example.com:/a"), profile = "seo",
      port_handling = "keep"
    ),
    rep("https://example.com/a", 2L)
  )
  expect_identical(
    clean(port_handling = "strip_all"), rep("https://example.com/a", 6L)
  )
})

test_that("seo: the rules for a port hold beyond http(s) and web hosts", {
  x <- c("ftp://example.com:22/a", "ws://example.com:81/a", "foo://h.test:81/a",
         "ftp://example.com:21/a")
  clean <- function(...) {
    get_clean_url(x, profile = "seo", scheme_acceptance = "general", ...)
  }
  expect_identical(clean(), c("ftp://example.com/a", "ws://example.com/a",
                              "foo://h.test/a", "ftp://example.com/a"))
  expect_identical(clean(port_handling = "strip_default"),
                   c(x[1:3], "ftp://example.com/a"))
  # RFC 3986 allows an http URL without a host, which the general route writes.
  for (port in c("strip_default", "keep")) {
    expect_identical(
      get_clean_url("http://:8080/a", profile = "seo", port_handling = port,
                    url_standard = "rfc3986", scheme_acceptance = "general"),
      "http://:8080/a"
    )
  }
})

test_that("seo: a protocol_handling the call names holds for every URL", {
  url <- "http://example.com:8080/a"
  named <- function(value) {
    get_clean_url(url, profile = "seo", port_handling = "strip_default",
                  protocol_handling = value)
  }
  expect_identical(named("https"), "https://example.com:8080/a")
  expect_identical(named("http"), url)
  expect_identical(named("keep"), url)
  expect_identical(named("strip"), "example.com:8080/a")
  expect_identical(
    get_clean_url("https://example.com:8443/a", profile = "seo",
                  port_handling = "keep", protocol_handling = "http"),
    "http://example.com:8443/a"
  )
  # Without a profile nothing asks for https.
  expect_identical(
    get_clean_url(url, port_handling = "keep", protocol_handling = "https"),
    "https://example.com:8080/a"
  )
  # The profile's list keeps its https, whatever else is named.
  expect_identical(
    url_profile("seo", port_handling = "keep")$protocol_handling, "https"
  )
})

test_that("seo: http beside a port follows the case rule and repairs", {
  expect_identical(
    get_clean_url(
      c("example.com:8080/a", "//example.com:8080/a", "HTTP://[::1]:81/a"),
      profile = "seo", port_handling = "strip_default",
      scheme_policy = "infer", scheme_relative_handling = "http"
    ),
    c("http://example.com:8080/a", "http://example.com:8080/a",
      "http://[::1]:81/a")
  )
  expect_identical(
    get_clean_url("http://example.com:8080/a", profile = "seo",
                  port_handling = "keep", case_handling = "upper"),
    "HTTP://EXAMPLE.COM:8080/A"
  )
})

test_that("seo: the whole query goes, not just names on the denylist", {
  # ADR 0017 D3. `filter` was name-matched, so it kept every parameter it did
  # not recognize -- including `utm=x`, which LOOKS like a tracker and is not
  # on the list. `drop` is the projection the definition asks for.
  expect_identical(
    get_clean_url("https://example.com/p?utm_source=nl&id=7&ref=x",
                  profile = "seo"),
    "https://example.com/p"
  )
  expect_identical(
    get_clean_url("https://example.com/p?utm=x&id=1", profile = "seo"),
    "https://example.com/p"
  )
  # a URL with no tracker at all used to come back completely untouched
  expect_identical(
    get_clean_url("https://example.com/p?a=1&b=2", profile = "seo"),
    "https://example.com/p"
  )
})

test_that("seo is never LESS clean on parameters than passing no profile", {
  # The anomaly that decided item 7: asking for the SEO preset used to buy
  # strictly less parameter cleaning than asking for nothing. This is the
  # regression pin, stated as the relation rather than as two literals.
  urls <- c(
    "https://example.com/p?utm_source=nl&id=7&ref=x",
    "https://example.com/p?a=1&b=2",
    "https://example.com/p?utm=x&id=1",
    "https://example.com/p"
  )
  expect_identical(
    get_clean_url(urls, profile = "seo"),
    get_clean_url(urls, protocol_handling = "https")
  )
})

test_that("seo: tracker-only removal survives as an explicit opt-in", {
  # `filter` is not the preset any more, but it is not gone: a caller who wants
  # semantic parameters preserved says so, and the iron rule makes it win.
  expect_identical(
    get_clean_url("https://example.com/p?utm_source=nl&id=7",
                  profile = "seo", query_handling = "filter"),
    "https://example.com/p?id=7"
  )
})

test_that("seo: an explicit dial still overrides the profile (iron rule)", {
  # the two knobs the definition added must stay overridable
  expect_identical(
    get_clean_url(
      "https://xn--mnchen-3ya.de/a",
      profile = "seo", host_encoding = "keep"
    ),
    "https://xn--mnchen-3ya.de/a"
  )
  # a governed one overrides within what the bundle's standard allows (#62)
  expect_identical(
    get_clean_url(
      "http://example.com/a//b/../c",
      profile = "seo", path_normalization = "both"
    ),
    "https://example.com/a/c"
  )
  res <- url_profile("seo", host_encoding = "keep")
  expect_true(res$customized)
  expect_identical(res$host_encoding, "keep")
})

test_that("seo enrichment stays inside the bundle", {
  # The definition is delivered entirely inside the `seo` bundle, so a caller
  # who passes no profile gets the plain default (whatwg since ADR 0020) and
  # none of seo's editorial knobs. Sentinels chosen from the rows the seo
  # column actually moved: the default keeps the A-label spelling
  # (host_encoding = "keep") and the root-dot host, and resolves the dot
  # segments as the WHATWG path state does.
  expect_identical(
    safe_parse_urls("https://xn--mnchen-3ya.de/")$clean_url,
    "https://xn--mnchen-3ya.de/"
  )
  expect_identical(
    safe_parse_urls("https://example.com/a/./b/../c")$clean_url,
    "https://example.com/a/c"
  )
  expect_identical(
    safe_parse_urls("https://example.com./")$clean_url,
    "https://example.com./"
  )
})

test_that("a url_standard override is validated as at every entry point", {
  # match.arg() would partial-match "rfc" or pick the first of two values;
  # safe_parse_url() refuses both, and so does url_profile() (RURL-mbhuhwzk
  # second-pass review).
  expect_error(url_profile("seo", url_standard = "rfc"), "url_standard must be")
  expect_error(
    url_profile("seo", url_standard = c("whatwg", "rfc3986")),
    "url_standard must be"
  )
  expect_identical(
    url_profile("seo", url_standard = "rfc3986")$url_standard, "rfc3986"
  )
})
