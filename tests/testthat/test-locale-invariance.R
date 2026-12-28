skip_on_cran()

# Locale invariance of rurl's output (RURL-izzuenjx).
#
# The contract these tests lock in, stated plainly:
#
#   1. rurl's output does not depend on `LC_CTYPE`. The same input yields the
#      same VALUES and the same `Encoding()` marks under `LC_ALL=C` and under a
#      UTF-8 locale. The cross-locale half of that is a second run under a
#      genuinely non-UTF-8 LC_CTYPE: the merge gate runs this file and the
#      others on .fleet-ci.yml's `gate_locale_tests` under LC_ALL=C, and the
#      weekly t2-locale job the whole suite. What THIS file asserts is the
#      in-process half -- the marks and the bytes -- which is what makes the
#      two runs agree.
#   2. Every returned character component carries `Encoding() == "UTF-8"` when
#      it holds non-ASCII. R never marks a pure-ASCII string, so an ASCII
#      component correctly reports "unknown"; that is asserted too, so a future
#      reader does not "fix" it into a bug.
#   3. `enc2utf8()` and `iconv()`-from-native must not reappear in the parse
#      path. Both transcode FROM THE SESSION LOCALE, which is precisely the
#      defect the marks replaced (`Encoding<-` declares, it never converts).
#
# Every assertion here would fail if one of the six fixes that established the
# contract were reverted (e9defab, c6a0457, b26a334, 62a24a9, d7181a1, 0a339ce).
#
# All non-ASCII literals below are written as \u escapes on purpose: an escape
# parses to a UTF-8-marked string in ANY locale, so these tests cannot
# themselves become the locale-dependent thing they are testing.

# http://<Cyrillic "primer">.<Cyrillic "rf">/<Cyrillic "p"> -- a wholly
# non-ASCII URL whose registrable domain AND public suffix are both IDN, so
# host / domain / tld / *_unicode / path all carry non-ASCII at once.
idn_url <- "http://\u043f\u0440\u0438\u043c\u0435\u0440.\u0440\u0444/\u043f"
ascii_url <- "http://example.com/p"

# Components that can carry non-ASCII, and the ones that are ASCII by
# construction (percent-encoded or a fixed vocabulary). The host, domain and
# tld carry non-ASCII under host_encoding = "unicode"; the default "keep" is
# the ASCII host the WHATWG host parser records (RUL-034), so the tests that
# need them non-ASCII ask for "unicode". Likewise the WHATWG path state
# escapes UTF-8 (#4), so exercise non-ASCII paths with explicit "decode".
utf8_components <- c(
  "original_url", "host", "path", "domain", "tld", "domain_unicode",
  "tld_unicode", "clean_url"
)
ascii_components <- c("scheme", "domain_ascii", "tld_ascii", "parse_status")


# --- 1. Encoding() marks on the scalar parser --------------------------------

test_that("an IDN URL's non-ASCII components are declared UTF-8", {
  res <- safe_parse_url(idn_url, host_encoding = "unicode",
                        path_encoding = "decode")
  for (nm in utf8_components) {
    expect_identical(Encoding(res[[nm]]), "UTF-8", label = nm)
  }
})

test_that("ASCII-by-construction components are correctly unmarked", {
  # NOT a gap: R refuses to attach an encoding mark to a pure-ASCII string, so
  # "unknown" IS the correct answer for these and `.mark_result_utf8()` is a
  # deliberate no-op on them. Do not "fix" this into an expectation of "UTF-8"
  # -- it is unreachable.
  res <- safe_parse_url(idn_url)
  for (nm in c(ascii_components, "path")) {
    expect_identical(Encoding(res[[nm]]), "unknown", label = nm)
  }

  # A fully ASCII URL: every character component stays unmarked.
  ascii <- safe_parse_url(ascii_url)
  chr <- vapply(ascii, is.character, logical(1))
  expect_identical(
    unique(Encoding(unlist(ascii[chr], use.names = FALSE))), "unknown"
  )
})


# --- 2. Encoding() marks on the vector parser and the accessors --------------

test_that("safe_parse_urls() marks columns the same as safe_parse_url()", {
  # The Stage-B assembly chokepoint (c6a0457) is a different code path from the
  # scalar one; both must land on the same contract.
  df <- safe_parse_urls(c(idn_url, ascii_url), host_encoding = "unicode",
                        path_encoding = "decode")
  for (nm in utf8_components) {
    expect_identical(Encoding(df[[nm]][1]), "UTF-8", label = nm)
    expect_identical(Encoding(df[[nm]][2]), "unknown", label = nm)
  }
  for (nm in ascii_components) {
    expect_identical(Encoding(df[[nm]]), c("unknown", "unknown"), label = nm)
  }
})

test_that("accessors return UTF-8-marked values for an IDN URL", {
  expect_identical(Encoding(get_host(idn_url, host_encoding = "unicode")),
                   "UTF-8")
  expect_identical(Encoding(get_domain(idn_url, host_encoding = "unicode")),
                   "UTF-8")
  expect_identical(Encoding(get_tld(idn_url, host_encoding = "unicode")),
                   "UTF-8")
  expect_identical(Encoding(get_clean_url(idn_url)), "UTF-8")
  # ...and the unmarked-ASCII counterpart, for the same reason as above.
  expect_identical(Encoding(get_host(ascii_url)), "unknown")
  expect_identical(Encoding(get_domain(ascii_url)), "unknown")
})


# --- 3. Byte-level equality --------------------------------------------------

test_that("non-ASCII output is byte-identical to its UTF-8 encoding", {
  # A mark is not enough: a transcoding regression would change the BYTES.
  # These are the literal UTF-8 octets, spelled out rather than eyeballed from
  # a printed string.
  res <- safe_parse_url("http://m\u00fcnchen.de/\u00e9cole",
                        host_encoding = "unicode")

  expect_identical(
    charToRaw(res$host),
    as.raw(c(0x6d, 0xc3, 0xbc, 0x6e, 0x63, 0x68, 0x65, 0x6e, 0x2e, 0x64, 0x65))
  )
  expect_identical(charToRaw(res$path), charToRaw("/%C3%A9cole"))
  # domain / domain_unicode carry the same octets as the host they came from,
  # even though they are round-tripped through pslr and punycoder.
  expect_identical(charToRaw(res$domain), charToRaw(res$host))
  expect_identical(charToRaw(res$domain_unicode), charToRaw(res$host))

  # The IDN public suffix, likewise: Cyrillic "rf" is U+0440 U+0444.
  idn <- safe_parse_url(idn_url, host_encoding = "unicode")
  expect_identical(charToRaw(idn$tld), as.raw(c(0xd1, 0x80, 0xd1, 0x84)))
  expect_identical(charToRaw(idn$tld_unicode), charToRaw(idn$tld))
  expect_identical(charToRaw(idn$path), charToRaw("/%D0%BF"))
  expect_identical(charToRaw(get_path(idn_url, path_encoding = "decode")),
                   as.raw(c(0x2f, 0xd0, 0xbf)))
})


# --- 4. The specific regressions the determinism epic fixed ------------------

test_that("domain is not NA for an IDN host", {
  # Pre-e9defab, the host reached pslr as unmarked native bytes; under a
  # non-UTF-8 LC_CTYPE pslr re-decoded them in the session locale and returned
  # NA, so domain / tld / *_ascii / *_unicode were ALL NA in a C locale and
  # populated in a UTF-8 one.
  for (u in c(idn_url, "http://xn--e1afmkfd.xn--p1ai/")) {
    res <- safe_parse_url(u)
    expect_false(is.na(res$domain))
    expect_false(is.na(res$tld))
    expect_identical(res$domain_ascii, "xn--e1afmkfd.xn--p1ai")
    expect_identical(res$tld_ascii, "xn--p1ai")
  }
})

test_that("a non-ASCII path percent-encodes to the UTF-8 octets", {
  # Pre-d7181a1 the path encoder read `charToRaw(enc2utf8(x))`. Under LC_ALL=C
  # `enc2utf8()` RE-DECODED the already-UTF-8 octets as native, so the encoder
  # saw the literal text "<c3><a9>" and emitted `/%3Cc3%3E%3Ca9%3Ecole`.
  encoded <- get_clean_url("http://ex.com/\u00e9cole", path_encoding = "encode")
  expect_identical(encoded, "http://ex.com/%C3%A9cole")
  expect_false(grepl("%3C", encoded, fixed = TRUE))
})

test_that("a U+FFFF mailto local part does not error", {
  # Base `toupper()` routes through `utf8towcs()`, which ERRORS on the U+FFFF
  # noncharacter; 62a24a9 pinned the site to `.ascii_toupper()`. Primary
  # coverage lives in test-email-diagnostics.R; repeated here because it is one
  # of the named cases this locale-invariance gate exists to hold.
  expect_no_error(
    out <- get_mailto_recipients(
      "mailto:a\uffffb@example.com", scheme_acceptance = "general"
    )
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$mailto_local_part_form, "invalid")
})

test_that("a non-ASCII quoted SMTPUTF8 local part classifies stably", {
  # `.email_valid_quoted_content()` reads the percent-decoded local part as
  # code points with `utf8ToInt()` (RURL-iwtrwayz, RURL-mxsyzrho). Before it
  # read UTF-8, its split ran byte-wise under LC_ALL=C, so a multi-byte
  # scalar leaked into the qtext check and the SMTPUTF8 verdict flipped by
  # locale. `mailto:"<U+00E9>"@example.com`, percent-encoded, must project to
  # `smtputf8` in every locale.
  out <- get_mailto_recipients(
    "mailto:%22%C3%A9%22@example.com",
    scheme_acceptance = "general", smtp_wire = TRUE
  )
  expect_identical(out$smtp_envelope_wire_mode, "smtputf8")
  expect_true(out$smtp_envelope_address_requires_smtputf8)
})


# --- 4b. The rfc3986 authority: no throw, no mark-dependent verdict ----------
#
# RURL-kmpnbvdl, two symptoms of one cause. Under `url_standard = "rfc3986"`
# an authority carrying a raw high byte used to (a) THROW `invalid multibyte
# string` out of the whole vectorized call, and (b) where it did not throw,
# decide accept-vs-reject differently depending on `LC_CTYPE`.
#
# Every input here is built from RAW OCTETS with `rawToChar()`, never from a
# source literal, and is therefore mark-"unknown" -- which is the shape that
# made the verdict locale-dependent, and the shape real user input has.

# "http://<80>/p": a lone continuation byte, so NOT valid UTF-8.
bad_authority <- rawToChar(as.raw(
  c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x2f, 0x70)
))
# "ftp://<C3><A9>:<C3><A9>@example.com/p": VALID UTF-8 (U+00E9) in userinfo.
eacute_userinfo <- rawToChar(as.raw(
  c(0x66, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0xC3, 0xA9, 0x3a, 0xC3, 0xA9, 0x40,
    0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2e, 0x63, 0x6f, 0x6d,
    0x2f, 0x70)
))

test_that("an undecodable rfc3986 authority rejects instead of throwing", {
  expect_no_error(h <- get_host(bad_authority, url_standard = "rfc3986"))
  expect_identical(h, NA_character_)
  expect_no_error(
    st <- get_parse_status(bad_authority, url_standard = "rfc3986")
  )
  expect_identical(st, "error")
  expect_no_error(
    s <- serialize_url(bad_authority, url_standard = "rfc3986")
  )
  expect_identical(s, NA_character_)
})

test_that("one undecodable row does not poison the rest of the batch", {
  # The headline severity: `substring()` aborted the CALL, not the row, so
  # every good URL in the same vector was lost. `safe_parse_urls()` is named
  # for the promise that broke.
  batch <- c("http://a.example.com/", bad_authority, "http://b.example.com/")
  expect_identical(
    get_host(batch, url_standard = "rfc3986"),
    c("a.example.com", NA, "b.example.com")
  )
  expect_identical(
    get_parse_status(batch, url_standard = "rfc3986"),
    c("ok", "error", "ok")
  )
})

# --- 4c. The same defect where the mask is a CONJUNCTION ---------------------
#
# The first pass at RURL-kmpnbvdl closed the authority `@` split and stopped
# there, because the corpus that found the defect varied ONE octet at a time.
# Every mask past that split is a conjunction: reaching it needs the bad octet
# AND a second character that makes the row eligible -- a sub-delim, a
# percent-triplet, a repeated "@". A one-octet-at-a-time corpus cannot build a
# pair, so it scored the partial fix as complete. These are the shapes that
# still threw afterwards, one per surviving site:
#
#   the host-charset shim's reassembly            -- stri_length() on the
#     authority, reached only on a `restore` row (bad octet + charset mask).
#     That shim was `.shim_whatwg_host_charset_vec()`; RURL-ezhzpkhg deletion 1
#     moved literal host acceptance into the parser (`host_charset`, ADR 0013),
#     which judges the raw byte vector and so has no reassembly to mis-slice.
#     The row below still pins the conjunction, for the same reason as the
#     repeated-"@" one: the site moved, the input class did not.
#   `.pct_hex_upper()`                            -- gsub(perl = TRUE).
#   the repeated-"@" repair                       -- gsub(fixed = TRUE). That
#     repair was `.encode_excess_authority_at_vec()` when this was written;
#     RURL-ezhzpkhg deletion 3 moved the last-"@" split into the parser
#     (`.web_encode_at()`), which works on the byte vector and so cannot
#     reach a locale-sensitive `gsub` at all. The row below still pins the
#     conjunction, and must: the site moved, the input class did not.
#
# Note `<C3><28>` needs no added sub-delim: "(" IS one, so the invalid pair is
# its own conjunction. That is why it threw where a lone `<80>` did not.

# "http://<80>!/p" -- undecodable octet AND a sub-delim in the same host.
bad_host_subdelim <- rawToChar(as.raw(
  c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x21, 0x2f, 0x70)
))
# "http://<C3>(/p" -- a truncated 2-byte sequence whose trailing octet is "(".
bad_host_pair <- rawToChar(as.raw(
  c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0xC3, 0x28, 0x2f, 0x70)
))
# "http://<80>%7f/p" -- undecodable octet AND a lowercase percent-triplet, the
# pair that reaches `.pct_hex_upper()`.
bad_host_triplet <- rawToChar(as.raw(
  c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x25, 0x37, 0x66,
    0x2f, 0x70)
))
# "http://<80>@!@e.com/p" -- undecodable octet AND a repeated "@", the pair
# that reaches the excess-"@" repair.
bad_userinfo_at2 <- rawToChar(as.raw(
  c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x40, 0x21, 0x40,
    0x65, 0x2e, 0x63, 0x6f, 0x6d, 0x2f, 0x70)
))

test_that("an undecodable HOST rejects even when a mask also fires", {
  in_host <- c(bad_host_subdelim, bad_host_pair, bad_host_triplet)
  for (std in c("whatwg", "rfc3986")) {
    for (u in in_host) {
      expect_no_error(st <- get_parse_status(u, url_standard = std))
      expect_identical(st, "error")
      expect_no_error(h <- get_host(u, url_standard = std))
      expect_identical(h, NA_character_)
      expect_no_error(s <- serialize_url(u, url_standard = std))
      expect_identical(s, NA_character_)
    }
  }
})

test_that("an undecodable USERINFO follows each profile's own rule", {
  # Not a rejection under WHATWG, and that is correct rather than tolerated:
  # WHATWG parses a scalar-value string, so the undecodable octet becomes
  # U+FFFD and percent-encodes as %EF%BF%BD in the userinfo, leaving a valid
  # host. rfc3986 has no such substitution rule and rejects. Both answers are
  # byte-identical to what this input produced before RURL-kmpnbvdl -- the
  # totality fix repaired THROWS, it did not move an accepted row.
  expect_no_error(
    st <- get_parse_status(bad_userinfo_at2, url_standard = "whatwg")
  )
  expect_identical(st, "ok")
  expect_identical(
    get_host(bad_userinfo_at2, url_standard = "whatwg"), "e.com"
  )
  expect_identical(
    serialize_url(bad_userinfo_at2, url_standard = "whatwg"),
    "http://%EF%BF%BD%40!@e.com/p"
  )

  expect_no_error(
    st <- get_parse_status(bad_userinfo_at2, url_standard = "rfc3986")
  )
  expect_identical(st, "error")
  expect_identical(
    get_host(bad_userinfo_at2, url_standard = "rfc3986"), NA_character_
  )
})

test_that("a masked undecodable row does not poison the batch either", {
  for (u in c(bad_host_subdelim, bad_host_pair, bad_host_triplet,
              bad_userinfo_at2)) {
    batch <- c("http://a.example.com/", u, "http://b.example.com/")
    expect_identical(
      get_parse_status(batch, url_standard = "rfc3986"),
      c("ok", "error", "ok")
    )
    expect_identical(
      get_host(batch, url_standard = "rfc3986"),
      c("a.example.com", NA, "b.example.com")
    )
  }
})

test_that("the decodable-guarded helpers leave undecodable input alone", {
  # `.gsub_decodable()` returns an undecodable element BYTE-IDENTICAL rather
  # than substituting on it, so a rejected row is never rewritten on its way
  # out. Decodable elements substitute normally.
  undecodable <- rawToChar(as.raw(c(0x61, 0x80, 0x25, 0x37, 0x66)))
  x <- c("%7f", undecodable, NA)
  out <- .gsub_decodable("%([0-9a-f]{2})", "%\\U\\1", x, perl = TRUE)
  expect_identical(out[[1L]], "%7F")
  expect_identical(
    as.integer(charToRaw(out[[2L]])),
    as.integer(charToRaw(undecodable))
  )
  expect_true(is.na(out[[3L]]))
})

test_that("the undecodable short-circuit is exactly as severe as the walk", {
  # `.rfc3986_generic_uri_ok()` rejects an undecodable element WITHOUT walking
  # the grammar, justified by: the walk classifies every byte, every production
  # is ASCII apart from the `-\U0010FFFF` scalar-value tolerance, and an
  # invalid octet sequence denotes no scalar value. The way that argument could
  # fail is if the walk's decoder were MORE PERMISSIVE than `validUTF8()` --
  # repairing an overlong or surrogate form into a character the grammar likes,
  # so the walk would have accepted where the short-circuit rejects.
  #
  # It is not: ICU maps every one of these to U+FFFD, never back to the ASCII
  # they overlong-encode. `C0 AF` is the classic overlong "/" and must not
  # become a path separator.
  invalid <- list(
    c(0xC0, 0xAF), c(0xC1, 0xA1), c(0xE0, 0x81, 0xA1), c(0xC0, 0x80),
    c(0xED, 0xA0, 0x80), c(0xED, 0xB0, 0x80), c(0xF8, 0x88, 0x80, 0x80, 0x80),
    c(0xF5, 0x90, 0x80, 0x80), c(0xE2, 0x82), 0x80
  )
  for (seq in invalid) {
    u <- rawToChar(as.raw(c(
      0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x61, seq, 0x62, 0x2f, 0x70
    )))
    expect_false(validUTF8(u))
    expect_false(.rfc3986_generic_uri_ok(u)$ok)
    # the decisive half: ICU does not repair it into bare ASCII
    decoded <- suppressWarnings(
      stringi::stri_encode(rawToChar(as.raw(seq)), "UTF-8", "UTF-8")
    )
    expect_true(grepl("[^\001-\177]", decoded, useBytes = TRUE))
  }

  # The symmetric risk: a VALID sequence must never be short-circuited. These
  # are the tolerance's own endpoints and its awkward interior members. The
  # strict gate rejects each as raw non-ASCII (RFC 3986 sections 2, 2.5;
  # RUL-030, RURL-pntbujzc) and names that reason, which an undecodable row
  # never gets; the component walk alone (`.rfc3986_generic_uri_ok_walk()`,
  # which judges only the ASCII grammar) still admits each one.
  valid <- list(
    c(0xC2, 0x80), c(0xC3, 0xA9), c(0xE2, 0x82, 0xAC),
    c(0xF4, 0x8F, 0xBF, 0xBF), c(0xEF, 0xBF, 0xBF), c(0xEF, 0xBF, 0xBD)
  )
  for (seq in valid) {
    u <- rawToChar(as.raw(c(
      0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x61, seq, 0x62, 0x2f, 0x70
    )))
    expect_true(validUTF8(u))
    expect_true(.rfc3986_generic_uri_ok_walk(u))
    strict <- .rfc3986_generic_uri_ok(u)
    expect_false(strict$ok)
    expect_identical(strict$diagnostic, "unicode-outside-rfc3986-uri")
  }
})

test_that(".byte_length() counts octets and is total", {
  # It exists so a length feeding a `.bytes_cut()` offset is measured in
  # the SAME unit as the cut, and because `stringi::stri_length()` throws on
  # exactly the input this seam must survive.
  declared <- rawToChar(as.raw(c(0x61, 0x80)))
  Encoding(declared) <- "UTF-8"
  expect_identical(
    .byte_length(c("abc", declared, NA, "")),
    c(3L, 2L, NA_integer_, 0L)
  )
})

test_that(".bytes_cut() matches substring() including NA indices", {
  # The cut clamps "as substring() does". On pure ASCII the two MUST agree,
  # byte and character indices being the same there -- so this is a real
  # oracle, not a restatement of the implementation. The old
  # `.byte_substring()` took `last = NA` as "to the end"; `.bytes_cut()` does
  # not (ADR 0019 decision 5), so NA is asserted on both bounds here.
  idx <- c(NA, -3L, -1L, 0L, 1L, 2L, 5L, 6L, 7L, 100L)
  for (s in c("abcdef", "a", "")) {
    for (first in idx) {
      for (last in idx) {
        expect_identical(
          .bytes_cut(s, first, last), substring(s, first, last),
          info = paste("s=", s, "first=", first, "last=", last)
        )
      }
    }
  }
})

test_that("the rfc3986 verdict does not depend on the encoding mark", {
  # In-process half of locale invariance (see this file's header): under
  # `LC_ALL=C` an "unknown"-marked string is read as native, under a UTF-8
  # locale as UTF-8. Asserting that BOTH marks give the same answer is the
  # same statement, testable in one session.
  #
  # The mechanism, for whoever reads this next: the grammar walk mixes
  # `stri_locate_*()` (code-point indices) with `substring()` (native-character
  # indices). On an unmarked multi-byte string those units diverge under
  # `LC_ALL=C`, the authority is sliced at the wrong offset, and `ok-ftp`
  # became `error`.
  marked <- eacute_userinfo
  Encoding(marked) <- "UTF-8"
  for (fn in list(get_host, get_parse_status, get_user)) {
    expect_identical(
      fn(eacute_userinfo, url_standard = "rfc3986"),
      fn(marked, url_standard = "rfc3986")
    )
  }
  expect_identical(
    serialize_url(eacute_userinfo, url_standard = "rfc3986"),
    serialize_url(marked, url_standard = "rfc3986")
  )
  # ...and the answer both marks agree on is the rejecting one: U+00E9 is
  # raw non-ASCII, which RFC 3986 admits only percent-encoded (sections 2,
  # 2.5; RUL-030, RURL-pntbujzc). The byte walk itself still slices the
  # authority the same way under both marks: the component walk accepts both.
  expect_identical(
    get_parse_status(eacute_userinfo, url_standard = "rfc3986"), "error"
  )
  expect_identical(
    get_host(eacute_userinfo, url_standard = "rfc3986"), NA_character_
  )
  expect_identical(
    .rfc3986_generic_uri_ok_walk(c(eacute_userinfo, marked)),
    c(TRUE, TRUE)
  )
  # The byte-offset coverage of a parsed row: the default whatwg parses it.
  expect_identical(get_host(eacute_userinfo), get_host(marked))
  expect_identical(get_host(eacute_userinfo), "example.com")
})

test_that("undecodable bytes reject on every rfc3986-gated surface", {
  # The trigger class, all shapes: lone continuation byte, truncated 2- and
  # 3-byte starts, an overlong encoding and a UTF-16 surrogate. None denotes a
  # scalar value, so none can match an RFC 3986 production.
  octets <- list(
    "lone-80" = 0x80, "lone-C3" = 0xC3, "trunc-E4BD" = c(0xE4, 0xBD),
    "overlong" = c(0xC0, 0xAF), "surrogate" = c(0xED, 0xA0, 0x80)
  )
  prefix <- c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f)  # "http://"
  for (nm in names(octets)) {
    u <- rawToChar(as.raw(c(prefix, octets[[nm]], 0x2f, 0x70)))
    expect_no_error(st <- get_parse_status(u, url_standard = "rfc3986"))
    expect_identical(st, "error", info = nm)
    # ...and in the userinfo, which is the other half of the authority.
    v <- rawToChar(as.raw(c(
      prefix, 0x75, octets[[nm]], 0x40, 0x68, 0x2e, 0x63, 0x6f, 0x6d, 0x2f
    )))
    expect_no_error(st2 <- get_parse_status(v, url_standard = "rfc3986"))
    expect_identical(st2, "error", info = nm)
  }
})

test_that("the byte-slice helpers cut positions, not characters", {
  # `.bytes_cut()` / `.bytes_locate()` / `.last_byte_index()` are the shared
  # seam helpers (the old `.byte_substring*()` and `.first_byte_index*()`
  # were folded into the first two, ADR 0019 decision 5). They must survive a
  # DECLARED-UTF-8 string holding invalid octets, which is what a byte-mode
  # capture is.
  s <- rawToChar(as.raw(c(0x61, 0x80, 0x40, 0x68, 0x2e, 0x63)))  # "a<80>@h.c"
  Encoding(s) <- "UTF-8"
  max <- .Machine$integer.max
  expect_identical(rurl:::.last_byte_index(s, "@"), 3L)
  expect_identical(
    rurl:::.bytes_locate(s, "@", fixed = TRUE)[[1L, "start"]], 3L
  )
  expect_no_error(tail <- rurl:::.bytes_cut(s, 4L, max))
  expect_identical(charToRaw(tail), as.raw(c(0x68, 0x2e, 0x63)))
  expect_no_error(head_part <- rurl:::.bytes_cut(s, 1L, 2L))
  expect_identical(charToRaw(head_part), as.raw(c(0x61, 0x80)))
  # The cut is declared UTF-8 whatever it holds; an ASCII cut stays unknown.
  expect_identical(Encoding(head_part), "UTF-8")
  expect_identical(Encoding(tail), "unknown")
  # Absent needle (0L from the last-byte scan, NA from the locate), and
  # out-of-range indices clamping to "" as substring() does.
  expect_identical(rurl:::.last_byte_index(s, "?"), 0L)
  expect_identical(
    rurl:::.bytes_locate(s, "?", fixed = TRUE)[[1L, "start"]], NA_integer_
  )
  expect_identical(rurl:::.bytes_cut(s, 99L, max), "")
  # A multi-byte scalar is cut by BYTE, so the helper never re-indexes by
  # locale: "é" is 2 bytes whatever LC_CTYPE says.
  e <- rawToChar(as.raw(c(0xC3, 0xA9, 0x40, 0x78)))
  expect_identical(rurl:::.last_byte_index(e, "@"), 3L)
  expect_identical(
    charToRaw(rurl:::.bytes_cut(e, 1L, 2L)), as.raw(c(0xC3, 0xA9))
  )
})

test_that("the byte cut and locate keep values; marks, NA and empty pinned", {
  max <- .Machine$integer.max
  # An unknown-marked non-ASCII string is cut to the same bytes and declared
  # UTF-8; the old `.byte_substring()` kept "unknown". Every converted call
  # site sees UTF-8 or ASCII input, so no output moved (ADR 0019 decision 5).
  native <- rawToChar(as.raw(c(0xC3, 0xA9, 0x23, 0x78)))
  cut <- rurl:::.bytes_cut(native, 1L, 2L)
  expect_identical(charToRaw(cut), as.raw(c(0xC3, 0xA9)))
  expect_identical(Encoding(cut), "UTF-8")
  expect_identical(
    rurl:::.bytes_locate(native, "#", fixed = TRUE)[[1L, "start"]], 3L
  )
  # NA in, NA out; no match is NA, not 0L; zero length gives zero length.
  expect_identical(rurl:::.bytes_cut(NA_character_, 1L, max), NA_character_)
  expect_identical(
    rurl:::.bytes_locate(c("a#b", NA, "ab"), "#", fixed = TRUE)[, "start"],
    c(2L, NA, NA)
  )
  expect_identical(rurl:::.bytes_cut(character(0), 1L, max), character(0))
  expect_identical(
    nrow(rurl:::.bytes_locate(character(0), "#", fixed = TRUE)), 0L
  )
  expect_identical(rurl:::.bytes_cut("", 1L, max), "")
  # A latin1-marked string stops: the input boundary spells it in UTF-8
  # first, so no call site receives one.
  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"
  expect_error(rurl:::.bytes_cut(latin1, 1L, 2L), "latin1")
  expect_error(rurl:::.bytes_locate(latin1, "#", fixed = TRUE), "latin1")
})


# --- 4d. A "bytes" MARK, where 4b/4c were about undecodable OCTETS -----------
#
# RURL-jttoigtc. Third instance of the same broken promise, and the one the
# kmpnbvdl guards structurally cannot catch: those scope on `validUTF8()` and on
# `Encoding()` being "UTF-8"/"latin1", and a "bytes" mark is neither. stringi
# refuses a bytes-marked string WHOLESALE -- it is not a question of which
# octets it holds -- so the throw arrived from the stringi escape that the
# CACHE KEY used then, before the parser had looked at the input at all. The
# key is now built in base R from the octets (RURL-yyeohqah, ADR 0019), but
# the pins below still guard every entry point against the throw.
#
# `error` is the right verdict and is not in dispute: `Encoding(x) <- "bytes"`
# is the caller declaring the value is not text, and rurl already treats that
# declaration as authoritative (`.rfc3986_declare_native_utf8()` leaves it
# alone on purpose). Only the THROW is the defect.

# Same octets as `bad_authority` above -- "http://<80>/p" -- so the MARK is the
# only variable between them.
bytes_marked <- local({
  s <- rawToChar(as.raw(
    c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x2f, 0x70)
  ))
  Encoding(s) <- "bytes"
  s
})

test_that("a bytes-marked row is refused without costing the batch", {
  batch <- c("http://a.example.com/", bytes_marked, "http://b.example.com/")
  for (std in c("whatwg", "rfc3986")) {
    expect_no_error(h <- get_host(batch, url_standard = std))
    expect_identical(h, c("a.example.com", NA, "b.example.com"), info = std)
    expect_no_error(st <- get_parse_status(batch, url_standard = std))
    expect_identical(st, c("ok", "error", "ok"), info = std)
  }
})

test_that("every encoding mark survives a batch, not just the tolerated ones", {
  # The cross-product the ticket asks for: all four marks on the SAME octets,
  # each one placed between two healthy rows. Before the fix three of these
  # passed and "bytes" threw -- which is exactly why the mark has to be the
  # varied axis. A corpus that varies only the octets cannot reach this row.
  for (enc in c("unknown", "UTF-8", "latin1", "bytes")) {
    u <- rawToChar(as.raw(
      c(0x68, 0x74, 0x74, 0x70, 0x3a, 0x2f, 0x2f, 0x80, 0x2f, 0x70)
    ))
    Encoding(u) <- enc
    expect_no_error(
      st <- get_parse_status(c("http://a.example.com/", u, "http://b.com/"))
    )
    # A latin1 mark makes the octet the character U+0080, so that row parses
    # as its UTF-8 twin "http://\u0080/p" (RURL-buemdwcq); the other marks
    # leave a lone 0x80 that is no character at all. The twin's own status is
    # not pinned here: this test is about the mark, not about which hosts
    # each arm admits.
    middle <- if (enc == "latin1") {
      get_parse_status("http://\u0080/p")
    } else {
      "error"
    }
    expect_identical(st, c("ok", middle, "ok"), info = enc)
  }
})

test_that("a mailto row beside a bytes row parses, a conjunction", {
  # A `mailto:` row AND a bytes row under scheme_acceptance = "general" once
  # threw out of safe_parse_urls() through a parse-table mask that read the
  # input vector beside the funnel. RURL-ezzhzoyf removed that mask, but the
  # batch stays pinned on both surfaces: a sibling reader that skips the input
  # boundary would throw here again.
  batch <- c("mailto:a@b.com", bytes_marked, "mailto://ex.com:8080/p")
  expect_no_error(
    df <- safe_parse_urls(batch, scheme_acceptance = "general",
      url_standard = "whatwg")
  )
  expect_identical(df$parse_status, c("ok", "error", "ok"))
  expect_no_error(
    h <- get_host(batch, scheme_acceptance = "general",
      url_standard = "whatwg")
  )
  # The opaque mailto has no host (RURL-ezzhzoyf); the `//` one keeps its own.
  expect_identical(h, c(NA, NA, "ex.com"))
})

test_that("the bytes echo comes back untouched in original_url", {
  # Neutralization is an INPUT-side refusal, not a rewrite of what the caller
  # sent: the row reports `error`, and original_url still hands back the exact
  # bytes so the caller can see which element was refused.
  df <- safe_parse_urls(c("http://a.example.com/", bytes_marked))
  expect_identical(Encoding(df$original_url[2]), "bytes")
  expect_identical(charToRaw(df$original_url[2]), charToRaw(bytes_marked))
})


# --- 4e. The one warning the LC_ALL=C cell tolerated (RURL-aajradge) ---------
#
# `strings not representable in native encoding will be translated to UTF-8`,
# reported against whichever test first touches pslr in a full run
# (test-accessor-helper.R:6). The emitter is UPSTREAM and it is not a
# function: it is R's lazy-load of pslr's `R/sysdata.rdb`. Released pslr
# 1.1.1 serialized the bundled index's IDN suffixes with a native mark from a
# UTF-8 build session, so a C-locale reader translates them on first fetch and
# warns once per session. Forcing `pslr:::pslr_bundled` with no pslr code
# running reproduces it; no rurl frame is involved at all. pslr 1.1.1.9000
# stores those strings UTF-8-marked and is silent (PSLR-jzdhhugc).
#
# Two measurement facts that shape the assertion:
#
#   - It is not a Linux-only defect. Released pslr 1.1.1 warns on macOS under
#     `LC_ALL=C` too; a local run is silent only because the local library
#     holds the dev pslr. The axis is the pslr version, not the OS.
#   - The promise is forced ONCE per session, so no in-process call can reach
#     the emitter after the first test file has touched pslr -- a fresh
#     `pslr::psl_engine()` is silent on released pslr too. The probe therefore
#     runs in a fresh session, and forces the C charset itself, which also
#     makes it live on a UTF-8 developer machine rather than only in the
#     `LC_ALL=C` cell.
#
# Guarded on the DEV version, not the next release: that way it asserts on
# every dev checkout and every later release, and skips -- rather than fails --
# on the released pslr the DESCRIPTION floor still admits, which is the pslr
# the CI cell's "warnings tolerated" note is about.

test_that("pslr's bundled index loads silently in a C locale", {
  skip_if_not(
    utils::packageVersion("pslr") >= "1.1.1.9000",
    "released pslr warns on its sysdata load (PSLR-jzdhhugc)"
  )
  # system2(env =) is Unix-only, and LC_ALL does not set R's charset there.
  skip_on_os("windows")
  rscript <- file.path(R.home("bin"), "Rscript")
  skip_if_not(file.exists(rscript), "no Rscript binary")

  # Bare pslr, on purpose: the emitter is its sysdata, and loading THIS tree
  # into a subprocess would mean pkgload under check or an installed rurl of
  # unknown vintage under load_all(). R_LIBS pins the subprocess to the same
  # pslr the version guard above just inspected.
  code <- paste(
    "writeLines(paste0('utf8=', l10n_info()[['UTF-8']]))",
    "writeLines(paste0('domain=', pslr::registrable_domain('example.com')))",
    sep = "; "
  )
  libs <- paste(.libPaths(), collapse = .Platform$path.sep)
  out <- system2(
    rscript, c("--vanilla", "-e", shQuote(code)),
    stdout = TRUE, stderr = TRUE,
    env = c("LC_ALL=C", "LANG=C", paste0("R_LIBS=", shQuote(libs)))
  )
  # A probe that ran in a UTF-8 charset cannot see the seam, and its silence
  # would be the "unobservable" that prints like "absent". Skip loudly instead.
  skip_if_not(
    "utf8=FALSE" %in% out, "the C locale did not reach the probe session"
  )
  expect_true("domain=example.com" %in% out)
  expect_false(
    any(grepl("not representable in native encoding", out, fixed = TRUE))
  )
})

test_that("the selector plays no part on the accessor path", {
  # The in-process half: the accessor path that reports the warning in a full
  # run is byte-identical across the three url_standard arms, marks included
  # (identical() distinguishes encoding marks on strings), through a
  # caller-supplied engine as well as the default one.
  urls <- c(
    "http://example.com/p", "https://sub.example.org",
    "http://www.blog.example.co.uk/x", idn_url
  )
  arms <- list(whatwg = "whatwg", rfc3986 = "rfc3986", none = NULL)
  pull <- function(std, engine) {
    list(
      host = get_host(urls, url_standard = std),
      domain = get_domain(urls, url_standard = std, engine = engine),
      subdomain = get_subdomain(urls, url_standard = std, engine = engine)
    )
  }
  fresh <- lapply(arms, pull, engine = pslr::psl_engine())
  default <- lapply(arms, pull, engine = NULL)
  # The IDN row writes its host in raw Cyrillic, a parse error under rfc3986
  # (RFC 3986 sections 2, 3.2.2: a reg-name is ASCII, non-ASCII only
  # percent-encoded; RUL-030, RURL-pntbujzc), so that arm matches the others
  # on the ASCII rows and is NA on the IDN row.
  expect_identical(lapply(fresh$whatwg, `[`, 1:3),
                   lapply(fresh$rfc3986, `[`, 1:3))
  expect_identical(
    lapply(fresh$rfc3986, `[`, 4L),
    list(host = NA_character_, domain = NA_character_,
         subdomain = NA_character_)
  )
  expect_identical(fresh$whatwg, fresh$none)
  expect_identical(fresh, default)
  expect_identical(
    fresh$none$domain,
    c("example.com", "example.org", "example.co.uk",
      "xn--e1afmkfd.xn--p1ai")
  )
})


# --- 4f. The WHATWG step-1 strip flag in a C locale (RURL-bnorcgbv) ----------
#
# `.strip_whatwg_control_chars_vec()` set `leading_trailing_stripped` with
# `trimmed != url`: stringi's UTF-8-marked copy against the caller's native
# ("unknown") input. Under a UTF-8 LC_CTYPE R reads both as UTF-8 and they
# compare equal. Under LC_ALL=C R translates the native side through the C
# charset first, so a non-ASCII row compared UNEQUAL to its own untouched copy
# and `get_url_diagnostics()` reported a strip that never happened. The parse
# values never moved; only the diagnostic did.
#
# Two departures from the rest of this file, both forced by the mechanism:
#   - The inputs are built from raw octets, never \u escapes. rawToChar() leaves
#     the "unknown" mark that a C-locale caller's string carries; an escape is
#     UTF-8-marked and compares equal in any locale, so it cannot show this.
#   - The mark alone is not enough (contrast 4b): R's string equality reads
#     LC_CTYPE, so the locale itself is switched, in-process. The parse cache
#     key does not carry the locale, so caches are cleared on both sides.
nat_ue <- rawToChar(as.raw(c(0xC3, 0xBC)))  # "u-umlaut", native mark
nothing_to_strip <- c(
  query = paste0("http://h/?", nat_ue),
  path = paste0("http://h/", nat_ue),
  fragment = paste0("http://h/#", nat_ue)
)
real_strip <- c(
  leading_space = " http://h/",
  trailing_c0 = "http://h/\x01",
  leading_space_non_ascii = paste0(" http://h/?", nat_ue)
)

with_ctype <- function(locale, utf8, code) {
  active <- suppressWarnings(
    withr::with_locale(c(LC_CTYPE = locale), Sys.getlocale("LC_CTYPE"))
  )
  skip_if_not(identical(active, locale), paste(locale, "is not available"))
  rurl_clear_caches()
  on.exit(rurl_clear_caches(), add = TRUE)
  withr::with_locale(c(LC_CTYPE = locale), {
    # A switch that did not reach R's charset would test nothing.
    skip_if_not(
      identical(l10n_info()[["UTF-8"]], utf8),
      paste("LC_CTYPE", locale, "did not set the charset")
    )
    force(code)
  })
}
ctypes <- list(C = FALSE, `en_US.UTF-8` = TRUE)
has_lt_token <- function(urls, std = "whatwg") {
  diag <- get_url_diagnostics(urls, url_standard = std)
  if (!is.list(diag)) {
    diag <- list(diag)  # a length-1 input returns the bare token vector
  }
  vapply(
    diag, function(d) "leading-trailing-stripped" %in% d, logical(1),
    USE.NAMES = FALSE
  )
}

for (loc in names(ctypes)) {
  test_that(paste("a real leading/trailing strip is flagged under", loc), {
    with_ctype(loc, ctypes[[loc]], {
      expect_identical(has_lt_token(real_strip), rep(TRUE, 3))
      expect_identical(
        rurl:::.strip_whatwg_control_chars_vec(
          unname(real_strip), "whatwg"
        )$leading_trailing_stripped,
        c(TRUE, TRUE, TRUE)
      )
    })
  })

  test_that(paste("a non-ASCII row with nothing to strip, under", loc), {
    with_ctype(loc, ctypes[[loc]], {
      expect_identical(has_lt_token(nothing_to_strip), rep(FALSE, 3))
      # The seam itself, plus a native row led by U+FEFF: a BOM is not a C0
      # control, so it is never stripped (the row then fails the scheme gate,
      # so only the seam can show its flag).
      bom_led <- paste0(rawToChar(as.raw(c(0xEF, 0xBB, 0xBF))), "http://h/")
      expect_identical(
        rurl:::.strip_whatwg_control_chars_vec(
          c(unname(nothing_to_strip), bom_led), "whatwg"
        )$leading_trailing_stripped,
        rep(FALSE, 4)
      )
    })
  })

  test_that(paste("an undecodable octet is not a strip, under", loc), {
    with_ctype(loc, ctypes[[loc]], {
      # Not a locale effect: stringi hands back U+FFFD for the lone 0x80, so
      # the copy differs from the input in EVERY locale, and the WHATWG parse
      # must see that copy. The strip fact must not ride on it.
      u <- paste0("http://h/", rawToChar(as.raw(0x80)))
      expect_false(has_lt_token(u))
      expect_identical(
        serialize_url(u, url_standard = "whatwg"), "http://h/%EF%BF%BD"
      )
      # ...while a real leading space on the same row is still a strip.
      expect_true(has_lt_token(paste0(" ", u)))
    })
  })

  test_that(paste("the strip rows parse to the same values under", loc), {
    with_ctype(loc, ctypes[[loc]], {
      urls <- c(unname(nothing_to_strip), unname(real_strip))
      expect_identical(
        serialize_url(urls, url_standard = "whatwg"),
        c("http://h/?%C3%BC", "http://h/%C3%BC", "http://h/#%C3%BC",
          "http://h/", "http://h/", "http://h/?%C3%BC")
      )
      expect_identical(
        get_parse_status(urls, url_standard = "whatwg"),
        rep("warning-no-tld", 6)
      )
      # What flows on from the seam is the same text in both locales.
      expect_identical(
        lapply(
          rurl:::.strip_whatwg_control_chars_vec(urls, "whatwg")$url,
          charToRaw
        ),
        lapply(
          c(unname(nothing_to_strip), "http://h/", "http://h/",
            paste0("http://h/?", nat_ue)),
          charToRaw
        )
      )
    })
  })

  test_that(paste("rfc3986 shares the seam but never flags, under", loc), {
    with_ctype(loc, ctypes[[loc]], {
      urls <- c(unname(nothing_to_strip), unname(real_strip))
      # The seam is a byte-for-byte no-op off the WHATWG arm.
      for (std in list("rfc3986")) {
        cc <- rurl:::.strip_whatwg_control_chars_vec(urls, std)
        expect_identical(lapply(cc$url, charToRaw), lapply(urls, charToRaw))
        expect_identical(cc$leading_trailing_stripped, rep(FALSE, 6))
        expect_identical(cc$control_char_stripped, rep(FALSE, 6))
      }
      expect_identical(has_lt_token(urls, "rfc3986"), rep(FALSE, 6))
      # NULL reads as whatwg (ADR 0020, which supersedes ADR 0015's error).
      expect_identical(
        get_url_diagnostics(urls, url_standard = NULL),
        get_url_diagnostics(urls, url_standard = "whatwg")
      )
    })
  })
}


# --- 4g. A session whose encoding is neither UTF-8 nor one byte (#133) -------

# R checks an unmarked string against the encoding of the session where a call
# doesn't say `useBytes = TRUE`. A host reaches the IPv4 reader as unmarked
# UTF-8, which is invalid in EUC-JP.
test_that("a non-ASCII host raises no warning in an EUC-JP or EUC-KR session", {
  url <- c("https://\u65e5\u672c.example/\u65e5?\u672c=1", "http://1.\ud55c.3/",
           "mailto:\u65e5@\u672c.example", "http://1.2.3/")
  results <- function() {
    rurl_clear_caches()
    lapply(c(whatwg = "whatwg", rfc3986 = "rfc3986"), function(std) {
      list(
        serialize_url(url, url_standard = std),
        safe_parse_urls(url, url_standard = std),
        suppressMessages(tidy_url(url, url_standard = std)),
        format_url(url),
        check_hosts(url, url_standard = std),
        get_host_type(url, url_standard = std),
        get_url_diagnostics(url, url_standard = std),
        resolve_url(url, url[[1L]], url_standard = std),
        as.character(get_url_key(url, url_key_policy(std)))
      )
    })
  }
  want <- results()
  # Linux, macOS and Windows spell the names differently.
  sessions <- c("ja_JP.EUC-JP", "ja_JP.eucJP", "Japanese_Japan.20932",
                "ko_KR.EUC-KR", "ko_KR.eucKR", "Korean_Korea.51949")
  withr::local_locale(LC_CTYPE = Sys.getlocale("LC_CTYPE"))
  withr::defer(rurl_clear_caches())
  has <- Filter(function(name) {
    nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", name)))
  }, sessions)
  skip_if(length(has) == 0L, "no EUC-JP or EUC-KR locale here")
  for (name in has) {
    # Windows warns about every code page but UTF-8.
    suppressWarnings(Sys.setlocale("LC_CTYPE", name))
    expect_no_warning(got <- results())
    expect_identical(got, want, label = name)
  }
})

test_that("the IPv4 reader takes any bytes without a warning", {
  # The same check of R's, in every session: these bytes are no UTF-8 either.
  for (host in c("1.\xff", "\xe6\x97.2.3", "\xff")) {
    for (ipv4 in c("whatwg", "narrow")) {
      expect_no_warning(got <- rurl:::.web_ipv4_normalize(host, ipv4))
      expect_identical(charToRaw(got), charToRaw(host))
    }
  }
  expect_identical(rurl:::.web_ipv4_normalize("1.2.3", "narrow"), "1.2.0.3")
})


# --- 5. Meta-guard: no transcoding-from-native in the package ----------------

# Which namespace functions reference `fn`, and how many times. Reads the
# parsed BODY (`all.names()`), not the file text, so comments -- including the
# several that discuss `enc2utf8()` by name -- cannot produce a false hit, and
# the guard works whether or not package sources ship with the tests.
ns_callers <- function(fn) {
  ns <- asNamespace("rurl")
  nms <- ls(ns, all.names = TRUE)
  counts <- vapply(nms, function(nm) {
    obj <- get(nm, envir = ns)
    if (!is.function(obj)) {
      return(0L)
    }
    sum(all.names(body(obj)) == fn)
  }, integer(1))
  counts[counts > 0L]
}

test_that("enc2utf8() is gone from the whole namespace", {
  # `enc2utf8()` transcodes FROM the session locale. It must not appear
  # anywhere in the parse path.
  #
  # The last two calls lived in `.email_valid_quoted_content()`
  # (R/email-diagnostics.R) and were removed by RURL-iwtrwayz: the function now
  # reads its percent-decoded input with `utf8ToInt()`, which reads UTF-8
  # whatever the mark and the locale (RURL-mxsyzrho). Any new
  # caller of `enc2utf8()` is a regression until proven otherwise.
  expect_identical(
    ns_callers("enc2utf8"), setNames(integer(0), character(0))
  )
})

test_that("iconv() is confined to the two UTF-8-to-UTF-8 sanitizers", {
  # The surviving `iconv()` calls are `from = "UTF-8", to = "UTF-8", sub = ""`
  # in R/domain.R -- an invalid-sequence scrubber, NOT a from-native
  # transcode, so they carry no locale dependency. Any new caller is a
  # regression until proven otherwise.
  expect_identical(
    ns_callers("iconv"),
    c(.decode_host_labels = 1L, .punycode_to_unicode = 1L)
  )
})
