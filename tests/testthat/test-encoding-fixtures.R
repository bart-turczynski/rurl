# Curated WHATWG/WPT-derived encoding fixture suite (RURL-zzihiumo).
#
# A small, inspectable set of path/query/userinfo cases with EXPLICIT expected
# outputs (unlike the whole-corpus characterization snapshot, which pins
# whatever the code currently emits). It documents rurl's intended contract for
# percent-encoding and path structure and pins it against engine drift.
#
# rurl's default is the WHATWG URL Standard (ADR 0020). The fixture CSV's
# `expected` column was written for the retired frozen `url_standard = NULL`
# profile, which diverged from WHATWG (encoded-dot resolution,
# backslash-as-separator).

test_that("path/encoding fixtures match explicit expectations", {
  path <- testthat::test_path("fixtures", "encoding-fixtures.csv")
  fx <- utils::read.csv(
    path, stringsAsFactors = FALSE, colClasses = "character"
  )

  for (i in seq_len(nrow(fx))) {
    actual <- get_clean_url(
      fx$input[i],
      path_encoding = fx$path_encoding[i],
      path_normalization = fx$path_normalization[i]
    )
    expect_identical(
      actual, fx$expected[i],
      label = sprintf(
        "[%s] %s (path_encoding=%s, path_normalization=%s): %s",
        fx$id[i], fx$input[i], fx$path_encoding[i],
        fx$path_normalization[i], fx$note[i]
      )
    )
  }
})

test_that("path_encoding picks readable vs browser path form (ada-003/022)", {
  # The presentation choice the WHATWG-vs-readable divergence (ada-003 /ecole,
  # ada-022 /"quoted") comes down to. é is U+00E9; its UTF-8 percent-encoding is
  # %C3%A9. The default "keep" is a faithful passthrough -- it forces NEITHER
  # readable nor encoded; "encode" renders the browser/percent-encoded form;
  # "decode" renders the readable form. (Source is UTF-8; see DESCRIPTION.)
  readable <- "http://ex.com/école"
  encoded <- "http://ex.com/%C3%A9cole"

  # A readable (non-ASCII) path: keep leaves it readable; encode -> browser.
  expect_identical(get_clean_url(readable, path_encoding = "keep"), readable)
  expect_identical(get_clean_url(readable, path_encoding = "encode"), encoded)

  # A percent-encoded path: keep preserves the bytes; decode -> readable;
  # encode -> the normalized browser form.
  expect_identical(get_clean_url(encoded, path_encoding = "keep"), encoded)
  expect_identical(get_clean_url(encoded, path_encoding = "decode"), readable)
  expect_identical(get_clean_url(encoded, path_encoding = "encode"), encoded)

  # ada-022: ASCII bytes outside the path-safe set (double quotes).
  expect_identical(
    get_clean_url("http://ex.com/\"quoted\"", path_encoding = "keep"),
    "http://ex.com/\"quoted\""
  )
  expect_identical(
    get_clean_url("http://ex.com/\"quoted\"", path_encoding = "encode"),
    "http://ex.com/%22quoted%22"
  )
})

test_that("the WHATWG record encodes the path while clean_url stays readable", {
  # WHATWG path state, ADR 0011 amendment (#4). The readable default
  # belongs to the cleaning surface, even when both share one parse.
  readable <- "http://ex.com/école"
  expect_identical(get_path(readable, url_standard = "whatwg"), "/%C3%A9cole")
  expect_identical(get_path(readable), "/%C3%A9cole")
  expect_identical(safe_parse_url(readable)$path, "/%C3%A9cole")
  expect_identical(get_path(readable, path_encoding = "decode"), "/école")
  expect_identical(get_path("http://ex.com/a%2Fb"), "/a%2Fb")
  parsed <- safe_parse_urls(
    "https://example.com/a<b>c?q<r>#f<>", profile = "whatwg"
  )
  expect_identical(parsed$path, "/a%3Cb%3Ec")
  expect_identical(parsed$query, "q%3Cr%3E")
  expect_identical(parsed$fragment, "f%3C%3E")
  expect_identical(get_clean_url(readable, url_standard = "whatwg"), readable)
  # rfc3986 rejects the raw code point (RFC 3986 sections 2, 2.5; RUL-030,
  # owner ruling 2026-10-12, RURL-pntbujzc); its percent-encoded UTF-8 twin
  # keeps the encoded spelling, not a decoded or re-encoded one.
  expect_identical(get_clean_url(readable, url_standard = "rfc3986"),
                   NA_character_)
  expect_identical(
    get_clean_url("http://ex.com/%C3%A9cole", url_standard = "rfc3986"),
    "http://ex.com/%C3%A9cole"
  )
})

test_that("only list paths take the WHATWG path percent-encode set", {
  u <- c(
    "https://ex.com/old/%2e%2e/é%2f%25%zz/\"^`{}",
    "file:///C:/é", "wss://ex.com/<", "ftp://ex.com/é",
    "foo://H/a^", "foo:/a^", "foo:a^ <é>", NA_character_
  )
  expected <- c(
    "/%C3%A9%2f%25%zz/%22%5E%60%7B%7D",
    "/C:/%C3%A9", "/%3C", "/%C3%A9",
    "/a%5E", "/a%5E", "a^ <%C3%A9>", NA_character_
  )
  expect_identical(safe_parse_urls(u, profile = "whatwg")$path, expected)
  expect_identical(get_path(u, scheme_acceptance = "general"), expected)
  expect_identical(
    get_path(u, scheme_acceptance = "general", path_encoding = "encode"),
    expected
  )
  # The serializer and key already encode their own record exactly once.
  serialized <- paste0("https://ex.com", expected[1L])
  twins <- c(u[1L], serialized)
  expect_identical(serialize_url(twins), rep(serialized, 2L))
  expect_identical(duplicated(get_url_key(twins)), c(FALSE, TRUE))
})

test_that("raw query fidelity honors the decode flag", {
  # get_query returns the raw query string; decode=FALSE keeps percent-encoding,
  # decode=TRUE decodes the unreserved triplets only: %2F stays (RURL-utkkuuaz).
  expect_identical(
    get_query("http://ex.com/p?x=a%2Fb&y=1", decode = FALSE), "x=a%2Fb&y=1"
  )
  expect_identical(
    get_query("http://ex.com/p?x=a%2Fb&y=1", decode = TRUE), "x=a%2Fb&y=1"
  )
  # The default whatwg record keeps an existing triplet's hex case (WHATWG
  # query state copies `%` unchanged; RUL-026).
  expect_identical(
    get_query("http://ex.com/p?x=a%2fb", decode = FALSE), "x=a%2fb"
  )
  # A bare key keeps no fabricated "=" (raw pass-through).
  expect_identical(get_query("http://ex.com/p?flag", decode = FALSE), "flag")
  # Repeated keys are preserved verbatim.
  expect_identical(
    get_query("http://ex.com/p?a=1&a=2", decode = FALSE), "a=1&a=2"
  )
})

test_that("userinfo percent-triplets are never decoded or double-encoded", {
  expect_identical(get_user("http://u%40ser:p%40ss@ex.com/x"), "u%40ser")
  expect_identical(get_password("http://u%40ser:p%40ss@ex.com/x"), "p%40ss")
  expect_identical(get_user("http://user:pass@ex.com/x"), "user")
  expect_identical(get_password("http://user:pass@ex.com/x"), "pass")
  # Idempotency holds under `whatwg` too, where the userinfo percent-encode set
  # IS applied: the encoder re-emits an existing triplet verbatim rather than
  # re-encoding its "%" (so no `%2540` / `%2525`).
  res <- safe_parse_urls(
    c("http://u%40ser:p%40ss@ex.com/x",
      "http://%25DOMAIN:foobar@foodomain.com/"),
    url_standard = "whatwg"
  )
  expect_identical(res$user, c("u%40ser", "%25DOMAIN"))
  expect_identical(res$password, c("p%40ss", "foobar"))
})

test_that("whatwg applies the userinfo percent-encode set to user/password", {
  chars <- c("^", "\"", "<", ">", "|", "{", "}", ";")
  urls <- paste0("http://a", chars, "b@host/")
  res <- safe_parse_urls(urls, url_standard = "whatwg")
  expect_identical(
    res$user,
    c("a%5Eb", "a%22b", "a%3Cb", "a%3Eb", "a%7Cb", "a%7Bb", "a%7Db", "a%3Bb")
  )
  # A ":" inside the password is a member of the set.
  pw <- safe_parse_urls("http://u:p:q@ex.com/", url_standard = "whatwg")
  expect_identical(pw$user, "u")
  expect_identical(pw$password, "p%3Aq")
  # The set also covers every non-ASCII byte (C0-control-set inheritance), so a
  # non-ASCII userinfo gains UTF-8 escapes.
  na <- safe_parse_urls("http://\u00e9x@host/", url_standard = "whatwg")
  expect_identical(na$user, "%C3%A9x")
  # Interaction with the userinfo charset acceptance shim: a SPACE arrives here
  # already pre-encoded as %20 and must NOT be double-encoded to %2520.
  sp <- safe_parse_urls("http://a b@host/", url_standard = "whatwg")
  expect_identical(sp$user, "a%20b")
})

test_that("rfc3986 keeps the raw userinfo spelling", {
  rfc <- safe_parse_urls(
    c("http://u:p:q@ex.com/", "http://a;b@ex.com/", "file://u;v@h/p"),
    url_standard = "rfc3986"
  )
  expect_identical(rfc$user, c("u", "a;b", "u;v"))
  expect_identical(rfc$password, c("p:q", NA_character_, NA_character_))
  # The default is whatwg (ADR 0020), whose userinfo encode set is pinned
  # above.
  def <- safe_parse_urls(c("http://u:p:q@ex.com/", "http://a^b@host/"))
  expect_identical(def$user, c("u", "a%5Eb"))
  expect_identical(def$password, c("p%3Aq", NA_character_))
})

test_that("clean URL equivalence follows the encoding contract", {
  eq <- function(a, b, ...) {
    identical(get_clean_url(a, ...), get_clean_url(b, ...))
  }
  # %2f and %2F are RFC 3986-equivalent (section 6.2.2.1), so rfc3986 gives
  # them one clean URL; the default whatwg keeps each triplet's hex case (path
  # state), so it does not.
  expect_true(eq("http://ex.com/a%2fb", "http://ex.com/a%2Fb",
                 url_standard = "rfc3986"))
  expect_false(eq("http://ex.com/a%2fb", "http://ex.com/a%2Fb"))
  # %2F and its double-encoding are distinct -> different clean URLs.
  expect_false(eq("http://ex.com/a%2Fb", "http://ex.com/a%252Fb"))
  # The default whatwg resolves dot segments, the encoded `%2e` spelling
  # included (WHATWG path state, single-dot and double-dot path segments).
  expect_true(eq("http://ex.com/a/../b", "http://ex.com/b"))
  expect_true(eq("http://ex.com/a/%2e%2e/b", "http://ex.com/a/../b"))
})

# Input-side locale invariance (RURL-pqrutnio). The host chokepoint declares the
# parsed host UTF-8, but non-host values reach locale-sensitive operations by
# other routes. Each case below diverged under `LC_ALL=C` before the fix; the
# `Encoding<-` calls reproduce, IN ANY session, the "unknown"/native mark those
# values carry in a non-UTF-8 session.
test_that("path percent-encoding reads UTF-8 octets in any locale", {
  # `.whatwg_component_percent_encode()` used `enc2utf8()`, which re-decodes
  # native-marked bytes in the session locale: under LC_ALL=C `/école` came out
  # as `/%3Cc3%3E%3Ca9%3Ecole`.
  p <- "/école"
  Encoding(p) <- "unknown"
  expect_identical(rurl:::.whatwg_path_percent_encode(p), "/%C3%A9cole")

  u <- "http://ex.com/école"
  Encoding(u) <- "unknown"
  expect_identical(
    get_path(u, url_standard = "whatwg", path_encoding = "encode"),
    "/%C3%A9cole"
  )
})

test_that("a percent-decoded file: host is read as UTF-8 in any locale", {
  # `utils::URLdecode()` hands back native-marked octets, so under LC_ALL=C the
  # soft hyphen in `a%C2%ADb` missed its UTS-46 mapping and the row was
  # rejected. Percent-encoded and literal spellings must agree.
  expect_identical(
    get_host("file://a%C2%ADb/p", url_standard = "whatwg"),
    get_host("file://a\u00adb/p", url_standard = "whatwg")
  )
  expect_identical(get_host("file://a%C2%ADb/p", url_standard = "whatwg"), "ab")
  expect_identical(
    get_parse_status("file://a%C2%ADb/p", url_standard = "whatwg"), "ok"
  )
})

test_that("a host that percent-decodes to invalid UTF-8 is rejected", {
  # The historical engine decoded the host unconditionally, and its R binding
  # then threw in a UTF-8 session but returned raw bytes
  # under LC_ALL=C -- where those bytes went on to break `pslr`'s regex ops.
  #
  # The profiles that DECODE the host still reject it, which is what keeps those
  # bytes away from `pslr`. `rfc3986` no longer does (RURL-crrgaiel: `%80` is a
  # well-formed `pct-encoded` and S3.2.2 admits it), and it reaches the same
  # locale-determinism guarantee by a different route -- see the next test.
  for (std in list(NULL, "whatwg")) {
    expect_identical(
      get_parse_status("http://example.com%80/", url_standard = std), "error"
    )
    expect_true(
      is.na(get_host("ftp://example.com%80/", url_standard = std))
    )
  }
  # Only the host is affected: an invalid-UTF-8 octet in the path is kept.
  expect_identical(get_path("http://ex.com/%80"), "/%80")
})

test_that("rfc3986 keeps an invalid-UTF-8 host triplet encoded, unannotated", {
  # The guarantee the test above protects is that `pslr` never sees raw
  # invalid-UTF-8 bytes and that the answer does not depend on the locale.
  # Accepting the row does not weaken it, because two things hold at once:
  #
  #  1. the IDENTITY host is never decoded -- it stays the ASCII text "%80", so
  #     there are no non-UTF-8 bytes in the host to begin with; and
  #  2. `.psl_annotation_host_vec()` decodes only for the ANNOTATION and returns
  #     NA when that decode is not valid UTF-8, so domain/TLD DECLINE rather
  #     than querying `pslr` with bad bytes.
  #
  # Verified byte-identical under LC_ALL=C and en_US.UTF-8.
  u <- c("http://example.com%80/", "ftp://example.com%80/",
         "http://ho%C0%AFst.com/")
  expect_identical(get_host(u, url_standard = "rfc3986"),
    c("example.com%80", "example.com%80", "ho%C0%AFst.com"))
  # ASCII throughout -- no declared-UTF-8 string holding invalid octets.
  expect_true(all(vapply(
    get_host(u, url_standard = "rfc3986"), validUTF8, logical(1)
  )))
  expect_true(all(is.na(get_domain(u, url_standard = "rfc3986"))))
  expect_true(all(is.na(get_tld(u, url_standard = "rfc3986"))))

  # A triplet that DOES decode to valid UTF-8 still annotates, through the same
  # seam, so the decline above is about validity and not about percent-encoding.
  expect_identical(
    get_domain("http://a%C2%ADb.com/", url_standard = "rfc3986"), "ab.com"
  )
})
