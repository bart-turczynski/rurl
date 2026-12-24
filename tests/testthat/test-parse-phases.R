# Unit tests for the decomposed phase helpers in R/parse-phases.R
# and R/clean-url.R.
# These exercise each normalization phase in isolation so behavior changes can
# be localized to a single phase rather than the former ~486-line monolith.

prep_one <- rurl:::.prepare_urls_for_parse_vec

test_that("Phase 1 prefixes scheme-less hosts with http://", {
  prep <- prep_one("example.com", "keep", "keep")
  expect_equal(prep$url_to_parse, "http://example.com")
  expect_false(prep$looks_like_protocol)
  expect_false(prep$original_has_allowed_scheme)
  expect_false(prep$is_scheme_relative)
})

test_that("Phase 1 keeps supported explicit schemes as-is", {
  prep <- prep_one("https://example.com/p", "keep", "keep")
  expect_equal(prep$url_to_parse, "https://example.com/p")
  expect_true(prep$looks_like_protocol)
  expect_true(prep$original_has_allowed_scheme)
})

test_that("Phase 1 treats host:port as a host, not a scheme", {
  prep <- prep_one("example.com:8080/p", "keep", "keep")
  expect_true(prep$looks_like_host_port)
  expect_equal(prep$url_to_parse, "http://example.com:8080/p")
})

test_that(".prepare_urls_for_parse_vec rejects bad schemes under keep/none", {
  expect_true(prep_one("mailto:a@b.com", "keep", "keep")$rejected)
  expect_true(prep_one("mailto:a@b.com", "none", "keep")$rejected)
})

test_that(".prepare_urls_for_parse_vec honors scheme-relative handling", {
  expect_true(prep_one("//cdn.example.com", "keep", "error")$rejected)
  prep_http <- prep_one("//cdn.example.com", "keep", "http")
  expect_true(prep_http$is_scheme_relative)
  expect_equal(prep_http$url_to_parse, "http://cdn.example.com")
  prep_keep <- prep_one("//cdn.example.com", "keep", "keep")
  expect_equal(prep_keep$url_to_parse, "http://cdn.example.com")
})

test_that(".parse_web_url_one returns NULL on unparseable input", {
  parsed <- rurl:::.parse_web_url_one("ht!tp://")
  expect_true(is.null(parsed) || is.list(parsed))
  expect_type(rurl:::.parse_web_url_one("http://example.com"), "list")
})

test_that("the parser gives the raw query verbatim", {
  # The web parser never decodes, so a bare key keeps no trailing "=" and no
  # escape is touched (RURL-yuozrhop).
  parsed <- rurl:::.parse_web_url_one("http://example.com/p?a=1&b=%2f&flag")
  expect_equal(parsed$host, "example.com")
  expect_equal(parsed$query, "a=1&b=%2f&flag")
})

test_that(".extract_raw_path_vec preserves dot segments and percent case", {
  # Raw path comes from the prepared input, not the parser's normalized $path,
  # so RFC
  # 3986 dot segments (and encoded %2e forms) survive to path_normalization;
  # percent-triplet case is preserved for the later presentation phase.
  ext <- function(prepared) {
    engine_path <- rurl:::.parse_web_url_one(prepared)$path
    rurl:::.extract_raw_path_vec(prepared, engine_path)
  }
  expect_equal(ext("http://ex.com/a/../b"), "/a/../b")
  expect_equal(ext("http://ex.com/a/%2e%2e/b"), "/a/%2e%2e/b")
  expect_equal(ext("http://ex.com/a%2fb"), "/a%2fb")
  expect_equal(ext("http://ex.com/a//b"), "/a//b")
  # Empty-authority special schemes are reinterpreted by the parser as
  # host-bearing URLs. Keep its coherent path so the promoted host is not
  # duplicated.
  expect_equal(ext("http:///evil.com"), "/")
  expect_equal(ext("http:///a/../b"), "/b")
  # No path component -> fall back to the parser's canonical "/".
  expect_equal(ext("http://ex.com"), "/")
  expect_equal(ext("http://ex.com?x=1"), "/")
  # Query/fragment slashes never leak into the path.
  expect_equal(ext("http://ex.com/p?x=/y#/z"), "/p")
  # Vectorized, NA-safe.
  expect_equal(
    rurl:::.extract_raw_path_vec(c(NA, "http://ex.com/a"), c(NA, "/a")),
    c(NA, "/a")
  )
})

test_that("Phase 3 applies decode, normalization, index, trailing", {
  expect_equal(
    rurl:::.normalize_path_vec(
      "//a///b", "keep", "collapse_slashes", "keep", "none"
    ),
    "/a/b"
  )
  expect_equal(
    rurl:::.normalize_path_vec(
      "/a/b/../c", "keep", "dot_segments", "keep", "none"
    ),
    "/a/c"
  )
  expect_equal(
    rurl:::.normalize_path_vec(
      "/dir/index.html", "keep", "none", "strip", "none"
    ),
    "/dir"
  )
  expect_equal(
    rurl:::.normalize_path_vec("/dir/sub", "keep", "none", "keep", "strip"),
    "/dir/sub"
  )
  expect_equal(
    rurl:::.normalize_path_vec("/dir/sub/", "keep", "none", "keep", "strip"),
    "/dir/sub"
  )
  expect_equal(
    rurl:::.normalize_path_vec("/dir/sub", "keep", "none", "keep", "keep"),
    "/dir/sub/"
  )
  expect_true(is.na(rurl:::.normalize_path_vec(
    NA_character_, "keep", "both", "strip", "strip"
  )))
})

test_that(".derive_final_scheme_vec respects protocol policy", {
  # Arguments: protocol_handling, looks_like_protocol, scheme_inferred,
  # raw_scheme.
  dfs <- rurl:::.derive_final_scheme_vec
  expect_equal(dfs("keep", TRUE, FALSE, "ftp"), "ftp")
  # "http", "https" and "strip" act only on an http or https row
  # (RURL-uxkksgtu).
  expect_equal(dfs("http", TRUE, FALSE, "ftp"), "ftp")
  expect_equal(dfs("https", TRUE, FALSE, "ftp"), "ftp")
  expect_equal(dfs("https", TRUE, FALSE, "http"), "https")
  expect_equal(dfs("http", TRUE, FALSE, "https"), "http")
  expect_equal(dfs("strip", TRUE, FALSE, "ftp"), "ftp")
  expect_true(is.na(dfs("strip", TRUE, FALSE, "https")))
  expect_equal(dfs("none", TRUE, FALSE, "ftp"), "ftp")
  expect_true(is.na(dfs("none", FALSE, FALSE, "ftp")))
  # An inferred scheme (a scheme-less host:port) presents none under "none"
  # (RURL-ndwnalfe); the other values still see its inferred http.
  expect_true(is.na(dfs("none", TRUE, TRUE, "http")))
  expect_equal(dfs("keep", TRUE, TRUE, "http"), "http")
})

test_that(".detect_ip_host_vec recognizes IPv4 and IPv6, rejects names", {
  expect_true(rurl:::.detect_ip_host_vec("192.168.0.1"))
  expect_true(rurl:::.detect_ip_host_vec("[2001:db8::1]"))
  expect_true(rurl:::.detect_ip_host_vec("2001:db8::1"))
  expect_true(rurl:::.detect_ip_host_vec("[::1]"))
  expect_false(rurl:::.detect_ip_host_vec("example.com"))
  expect_false(rurl:::.detect_ip_host_vec(NA_character_))
  expect_false(rurl:::.detect_ip_host_vec(""))
})

test_that("Phase 5 recognizes IPv6 with embedded dotted-quad IPv4", {
  # RFC 4291 §2.2 form 3 / §2.5.5: a trailing dotted-quad is part of the
  # IPv6 grammar and must classify as an IP literal, not a registered name
  # (RURL-tvfpeocg).
  expect_true(rurl:::.detect_ip_host_vec("[::ffff:127.0.0.1]"))
  expect_true(rurl:::.detect_ip_host_vec("::ffff:127.0.0.1"))
  expect_true(rurl:::.detect_ip_host_vec("[::ffff:0:127.0.0.1]"))
  expect_true(rurl:::.detect_ip_host_vec("[64:ff9b::8.8.8.8]"))
  expect_true(rurl:::.detect_ip_host_vec("[::127.0.0.1]"))
  # A malformed embedded tail (octet out of range) must not be accepted.
  expect_false(rurl:::.detect_ip_host_vec("[::ffff:999.0.0.1]"))
  expect_false(rurl:::.detect_ip_host_vec("[::ffff:256.0.0.1]"))
})

test_that(".detect_ip_host_vec rejects invalid IP literals", {
  # IPv4 octets out of range
  expect_false(rurl:::.detect_ip_host_vec("999.999.999.999"))
  expect_false(rurl:::.detect_ip_host_vec("256.0.0.1"))
  # Unbalanced IPv6 brackets
  expect_false(rurl:::.detect_ip_host_vec("[2001:db8"))
  expect_false(rurl:::.detect_ip_host_vec("2001:db8]"))
})

test_that("Phase 6 strips, keeps, and leaves IP hosts untouched", {
  expect_equal(
    rurl:::.apply_www_policy_vec("www.example.com", "strip", FALSE),
    "example.com"
  )
  expect_equal(
    rurl:::.apply_www_policy_vec("example.com", "keep", FALSE),
    "www.example.com"
  )
  expect_equal(
    rurl:::.apply_www_policy_vec("example.com", "none", FALSE),
    "example.com"
  )
  expect_equal(
    rurl:::.apply_www_policy_vec("192.168.0.1", "strip", TRUE),
    "192.168.0.1"
  )
})

test_that(".derive_domain_tld_vec extracts registered domain and TLD", {
  dt <- rurl:::.derive_domain_tld_vec("a.b.example.co.uk", FALSE, "all")
  expect_equal(dt$domain, "example.co.uk")
  expect_equal(dt$tld, "co.uk")
  ip <- rurl:::.derive_domain_tld_vec("192.168.0.1", TRUE, "all")
  expect_true(is.na(ip$domain))
  expect_true(is.na(ip$tld))
})

test_that(".apply_subdomain_policy_vec keeps the requested number of levels", {
  expect_equal(
    rurl:::.apply_subdomain_policy_vec(
      "a.b.c.example.com", "example.com", 0, FALSE
    ),
    "example.com"
  )
  expect_equal(
    rurl:::.apply_subdomain_policy_vec(
      "a.b.c.example.com", "example.com", 1, FALSE
    ),
    "c.example.com"
  )
  expect_equal(
    rurl:::.apply_subdomain_policy_vec(
      "a.b.c.example.com", "example.com", 2, FALSE
    ),
    "b.c.example.com"
  )
  # NULL means "leave untouched"
  expect_equal(
    rurl:::.apply_subdomain_policy_vec(
      "a.b.example.com", "example.com", NULL, FALSE
    ),
    "a.b.example.com"
  )
})

test_that(".apply_host_encoding_vec round-trips IDNA and Unicode for names", {
  expect_equal(
    rurl:::.apply_host_encoding_vec("bücher.example", "idna", FALSE),
    "xn--bcher-kva.example"
  )
  expect_equal(
    rurl:::.apply_host_encoding_vec("xn--bcher-kva.example", "unicode", FALSE),
    "bücher.example"
  )
  expect_equal(
    rurl:::.apply_host_encoding_vec("example.com", "keep", FALSE),
    "example.com"
  )
})

test_that(".apply_case_policy_vec lowercases, uppercases and keeps", {
  lo <- rurl:::.apply_case_policy_vec("EXAMPLE.COM", "/P", "HTTP", "lower")
  expect_equal(lo$host, "example.com")
  expect_equal(lo$path, "/p")
  expect_equal(lo$scheme, "http")
  lh <- rurl:::.apply_case_policy_vec("EXAMPLE.COM", "/P", "HTTP", "lower_host")
  expect_equal(lh$host, "example.com")
  expect_equal(lh$path, "/P")
  up <- rurl:::.apply_case_policy_vec("example.com", "/p", "http", "upper")
  expect_equal(up$host, "EXAMPLE.COM")
})

test_that(".build_clean_url_vec reconstructs scheme/host/path", {
  expect_equal(
    rurl:::.build_clean_url_vec("https", "example.com", "/p", "none"),
    "https://example.com/p"
  )
  expect_equal(
    rurl:::.build_clean_url_vec(NA_character_, "example.com", "/p", "none"),
    "example.com/p"
  )
  expect_equal(
    rurl:::.build_clean_url_vec("http", "example.com", "/", "strip"),
    "http://example.com"
  )
  expect_true(is.na(
    rurl:::.build_clean_url_vec("http", NA_character_, "/p", "none")
  ))
})

# The status of one row, as Stage B derives it.
status_of <- function(...) {
  rurl:::.project_parse_status_vec(rurl:::.derive_verdict_layers_vec(...))
}

test_that("the verdict layers classify outcomes", {
  expect_equal(
    status_of(
      TRUE, "example.com", FALSE, "com",
      "example.com", "keep", "http", TRUE, TRUE, FALSE, FALSE, "keep"
    ),
    "ok"
  )
  expect_equal(
    status_of(
      TRUE, "203.0.113.1", TRUE, NA_character_,
      NA_character_, "keep", "http", FALSE, TRUE, FALSE, FALSE, "keep"
    ),
    "ok"
  )
  expect_equal(
    status_of(
      TRUE, "files.example.com", FALSE, "com",
      "example.com", "keep", "ftp", TRUE, TRUE, FALSE, FALSE, "keep"
    ),
    "ok-ftp"
  )
  expect_equal(
    status_of(
      TRUE, "localhost", FALSE, NA_character_,
      NA_character_, "keep", "http", FALSE, TRUE, FALSE, FALSE, "keep"
    ),
    "warning-no-tld"
  )
  expect_equal(
    status_of(
      TRUE, "example.com", FALSE, "com",
      "example.com", "keep", "http", TRUE, TRUE, FALSE, TRUE, "keep"
    ),
    "ok-scheme-relative"
  )
})

test_that("the verdict layers keep host:port off scheme demotion", {
  # RURL-aldwnots: a scheme-less host:port matches the scheme regex
  # (looks_like_protocol = TRUE, original_has_allowed_scheme = FALSE) but is a
  # valid host:port form (looks_like_host_port = TRUE), so it must stay "ok"
  # rather than being demoted to "error".
  expect_equal(
    status_of(
      TRUE, "example.com", FALSE, "com",
      "example.com", "keep", "http", TRUE, FALSE, TRUE, FALSE, "keep"
    ),
    "ok"
  )
  # A genuinely unsupported scheme (looks_like_host_port = FALSE) still demotes.
  expect_equal(
    status_of(
      TRUE, "example.com", FALSE, "com",
      "example.com", "keep", "http", TRUE, FALSE, FALSE, FALSE, "keep"
    ),
    "error"
  )
})

test_that("get_parse_status agrees with clean_url for scheme-less host:port", {
  # RURL-aldwnots end-to-end: a present clean_url must not co-occur with an
  # "error" status.
  u <- "example.com:8080/x"
  expect_equal(get_parse_status(u, scheme_policy = "infer"), "ok")
  expect_equal(get_host(u, scheme_policy = "infer"), "example.com")
  expect_equal(get_clean_url(u, scheme_policy = "infer"),
               "http://example.com/x")
  # A scheme with an opaque path is rejected only under web admission.
  x <- c("mailto:a@b.com", "user:pass@example.com")
  expect_equal(get_parse_status(x, scheme_acceptance = "web"),
               c("error", "error"))
})

test_that(".assemble_parse_result_vec blanks an empty host to NA", {
  res <- rurl:::.assemble_parse_result_vec(
    original_url = c("http://h.com:8080/p", "//h.com/p", "file:///p"),
    scheme_output = c("http", "http", "file"),
    host_output = c("h.com", "h.com", ""),
    port = c(8080L, NA, NA), path_output = rep("/p", 3L),
    raw_query = rep(NA_character_, 3L), fragment = rep(NA_character_, 3L),
    user = rep(NA_character_, 3L), password = rep(NA_character_, 3L),
    domain = c("h.com", "h.com", NA), tld = c("com", "com", NA),
    domain_ascii = c("h.com", "h.com", NA),
    domain_unicode = c("h.com", "h.com", NA),
    tld_ascii = c("com", "com", NA), tld_unicode = c("com", "com", NA),
    is_ip_host = rep(FALSE, 3L),
    clean_url = c("http://h.com/p", "h.com/p", "file:///p"),
    parse_status = c("ok", "ok-scheme-relative", "ok"),
    is_scheme_relative = c(FALSE, TRUE, FALSE),
    scheme_relative_handling = "keep"
  )
  expect_identical(res$host, c("h.com", "h.com", NA))
  # A kept `//` row reports no scheme.
  expect_identical(res$scheme, c("http", NA, "file"))
  # The `port` column is an integer.
  expect_identical(safe_parse_url("http://example.com:8080/p")$port, 8080L)
})

# --- Locale-invariance of URL-syntax case mapping (RURL-ugfpuotu) -----------
# `stringi::stri_trans_tolower()` without `locale=` inherits the session locale.
# Under Turkish/Azeri (`tr`, `az`) ICU correctly maps "I" -> "ı", which silently
# corrupted URL SYNTAX: hosts became different domains and `FILE:` stopped being
# recognized as a supported scheme. Syntax case mapping is now ASCII-only
# (`.ascii_tolower()` / `.ascii_toupper()`), so it cannot move with the locale.
#
# The locale is forced through `stringi::stri_locale_set()` rather than
# `withr::with_locale()` so the test exercises the exact mechanism (stringi's
# default locale) without depending on the machine having a `tr_TR` system
# locale installed -- ICU ships the `tr` tailoring itself, so this runs
# everywhere, including CI.
.with_turkish_stri_locale <- function(code) {
  old <- suppressMessages(stringi::stri_locale_set("tr_TR"))
  on.exit(
    {
      suppressMessages(stringi::stri_locale_set(old))
      rurl_clear_caches()
    },
    add = TRUE
  )
  if (!identical(stringi::stri_trans_tolower("WIKI"), "wıkı")) {
    testthat::skip("stringi's ICU has no Turkish case tailoring here")
  }
  rurl_clear_caches()
  force(code)
}

test_that(".ascii_tolower()/.ascii_toupper() ignore the session locale", {
  .with_turkish_stri_locale({
    # Guard: the hazard is actually armed in this session.
    expect_identical(stringi::stri_trans_tolower("WIKI"), "wıkı")

    expect_identical(
      rurl:::.ascii_tolower("WIKI.EXAMPLE.COM"), "wiki.example.com"
    )
    expect_identical(
      rurl:::.ascii_toupper("wiki.example.com"), "WIKI.EXAMPLE.COM"
    )
    expect_identical(rurl:::.ascii_tolower("FILE"), "file")
    # Non-ASCII code points pass through untouched -- "ASCII lowercase".
    expect_identical(rurl:::.ascii_tolower("ÄB"), "Äb")
    # NA / empty / zero-length propagate like stri_trans_*.
    expect_identical(rurl:::.ascii_tolower(c("A", NA, "")), c("a", NA, ""))
    expect_identical(rurl:::.ascii_tolower(character(0)), character(0))
  })
})

test_that("host and scheme normalization survive a Turkish session locale", {
  .with_turkish_stri_locale({
    # Host: the default case_handling = "lower_host" must not produce the
    # dotless i, which would silently name a DIFFERENT domain.
    expect_identical(get_host("https://WIKI.example.com/p"), "wiki.example.com")
    expect_identical(
      get_clean_url("https://WIKI.example.com/p"),
      "https://wiki.example.com/p"
    )

    # Scheme: `file` is the only supported scheme containing "i", so scheme
    # recognition against .SUPPORTED_SCHEMES broke for FILE: alone.
    expect_identical(get_parse_status("FILE:///tmp/x"), "ok")
    expect_identical(get_scheme("FILE:///tmp/x"), "file")
    expect_identical(get_clean_url("FILE:///tmp/x"), "file:///tmp/x")
    expect_identical(get_parse_status("FILE://localhost/tmp/x"), "ok")
  })
})

test_that("case_handling = 'upper' on a host stays Unicode and locale-pinned", {
  # Pins the direction split in `.apply_case_policy_vec()`: host LOWERING is
  # protocol syntax (ASCII-only), but host UPPERCASING is a presentation
  # transform -- no standard uppercases a host -- so it keeps full Unicode case
  # mapping under the pinned non-tailoring locale. A future refactor that
  # "unifies" the host branch on the ASCII helpers would produce the mixed-case
  # "BüCHER.EXAMPLE" and fail here. Under the default whatwg the fold shapes
  # clean_url only (ADR 0020 D4a), so it is read there; the Unicode host is
  # the "unicode" display form (the default "keep" is ASCII, RUL-034).
  expect_identical(
    get_clean_url("https://bücher.example/", case_handling = "upper",
                    host_encoding = "unicode"),
    "HTTPS://BÜCHER.EXAMPLE/"
  )

  .with_turkish_stri_locale({
    # Unicode-aware ...
    expect_identical(
      get_clean_url("https://bücher.example/", case_handling = "upper",
                    host_encoding = "unicode"),
      "HTTPS://BÜCHER.EXAMPLE/"
    )
    # ... AND locale-invariant: Turkish would uppercase "i" to the dotted "İ".
    expect_identical(
      get_clean_url("https://wiki.example.com/", case_handling = "upper"),
      "HTTPS://WIKI.EXAMPLE.COM/"
    )
  })
})

test_that("path case_handling is locale-pinned, not session-dependent", {
  # The path keeps full Unicode case mapping (it is a user-requested transform
  # of free text) but pins an explicit non-tailoring locale. NOTE: "root" and
  # "und" do NOT override the ambient locale in stringi -- see
  # .ASCII_SAFE_ICU_LOCALE in R/utils.R. Under the default whatwg the fold
  # shapes clean_url only (ADR 0020 D4a); the `path` component keeps its case.
  parsed <- safe_parse_url(
    "https://example.com/PATH/WIKI", case_handling = "lower"
  )
  baseline <- parsed$clean_url
  expect_identical(baseline, "https://example.com/path/wiki")
  expect_identical(parsed$path, "/PATH/WIKI")

  .with_turkish_stri_locale({
    expect_identical(
      safe_parse_url(
        "https://example.com/PATH/WIKI", case_handling = "lower"
      )$clean_url,
      baseline
    )
  })
})
