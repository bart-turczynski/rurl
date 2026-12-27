# Tests for get_mailto_recipients() (ADR 0012 D7, RURL-zyoahfpv).

test_that("a single simple recipient classifies across all three grammars", {
  r <- get_mailto_recipients("mailto:jane@example.com",
    scheme_acceptance = "general")
  expect_s3_class(r, "data.frame")
  expect_identical(nrow(r), 1L)
  expect_identical(r$recipient_index, 1L)
  expect_identical(r$mailto_local_part_form, "dot-atom-text")
  expect_identical(r$mailto_domain_form, "ascii-dot-atom-text")
  expect_identical(r$smtp_mailbox_rhs_syntax_form, "domain")
  expect_true(r$public_suffix_known)
})

test_that("the positional list splits into one row per recipient", {
  r <- get_mailto_recipients("mailto:a@example.com,b@example.org",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 2L)
  expect_identical(r$recipient_index, c(1L, 2L))
  expect_identical(r$url, rep("mailto:a@example.com,b@example.org", 2L))
})

test_that("a raw comma inside a quoted-string does NOT split recipients", {
  r <- get_mailto_recipients("mailto:a@example.com,\"b,c\"@example.org",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 2L)
  expect_identical(
    r$mailto_local_part_form,
    c("dot-atom-text", "quoted-string")
  )
})

test_that("an ENCODED quote (%22) still protects an inner comma", {
  # mailto:%22a,b%22@example.org -- one recipient, quoted-string local-part.
  r <- get_mailto_recipients("mailto:%22a,b%22@example.org",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  expect_identical(r$mailto_local_part_form, "quoted-string")
})

test_that("an ENCODED bracket (%5B/%5D) protects a comma and yields a mailto
           bracketed-domain that is NOT a valid SMTP address-literal", {
  r <- get_mailto_recipients("mailto:user@%5Ba,b%5D",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  expect_identical(r$mailto_domain_form, "bracketed-domain")
  expect_identical(r$smtp_mailbox_rhs_syntax_form, "invalid")
  expect_true(is.na(r$public_suffix_known))
})

test_that("%2C is data, never a separator", {
  r <- get_mailto_recipients("mailto:a%2Cb@example.com",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  # decoded local-part "a,b" is not a valid dot-atom (comma is not atext).
  expect_identical(r$mailto_local_part_form, "invalid")
})

test_that("%40 is data, never the addr-spec separator", {
  # No structural '@' -> malformed addr-spec, all invalid.
  r <- get_mailto_recipients("mailto:user%40example.com",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  expect_identical(r$mailto_local_part_form, "invalid")
  expect_identical(r$mailto_domain_form, "invalid")
  expect_true(is.na(r$public_suffix_known))
})

test_that("mailto and SMTP domain vocabularies diverge (IDNA vs base SMTP)", {
  r <- get_mailto_recipients("mailto:a@über.de",
    scheme_acceptance = "general")
  expect_identical(r$mailto_domain_form, "idna2008-domain")
  expect_identical(r$smtp_mailbox_rhs_syntax_form, "invalid")
  expect_true(r$public_suffix_known)
})

test_that("a bracketed IPv4 literal is a valid SMTP address-literal", {
  r <- get_mailto_recipients("mailto:x@[192.168.0.1]",
    scheme_acceptance = "general")
  expect_identical(r$mailto_domain_form, "bracketed-domain")
  expect_identical(r$smtp_mailbox_rhs_syntax_form, "address-literal")
})

test_that("a dot at the end is not part of an IPv4 address literal (#115)", {
  # RFC 5321 section 4.1.3: Snum 3("." Snum), with nothing after it.
  ends <- c("", ".", "..", "...")
  expected <- c("address-literal", "invalid", "invalid", "invalid")
  for (spelled in c("mailto:a@[192.0.2.1%s]", "mailto:a@%%5B192.0.2.1%s%%5D")) {
    r <- get_mailto_recipients(sprintf(spelled, ends))
    expect_identical(r$smtp_mailbox_rhs_syntax_form, expected, info = spelled)
  }
})

test_that("an IPv6 address literal follows the grammar of RFC 5321 (#119)", {
  form <- function(address) {
    r <- get_mailto_recipients(
      sprintf("mailto:a@[%s]", address), smtp_wire = TRUE
    )
    expect_identical(
      r$smtp_domain_wire_form == "address-literal",
      r$smtp_mailbox_rhs_syntax_form == "address-literal"
    )
    r$smtp_mailbox_rhs_syntax_form
  }
  # The examples of RFC 5321 section 4.1.3 and RFC 4291 section 2.2, then the
  # rest of the grammar: any letter case, zeros before a number of the IPv4
  # part, and at most six groups beside "::".
  valid <- c(
    "IPv6:2001:db8::1", "IPv6:ABCD:EF01:2345:6789:ABCD:EF01:2345:6789",
    "IPv6:2001:DB8:0:0:8:800:200C:417A", "IPv6:2001:DB8::8:800:200C:417A",
    "IPv6:FF01::101", "IPv6:::1", "IPv6:::", "IPv6:0:0:0:0:0:0:13.1.68.3",
    "IPv6:0:0:0:0:0:FFFF:129.144.52.38", "IPv6:::13.1.68.3",
    "IPv6:::FFFF:129.144.52.38",
    "ipv6:::1", "IPv6:::192.000.002.001", "IPv6:1:2:3:4:5:6::",
    "IPv6:1:2:3::4:5:6", "IPv6:1:2:3:4::192.0.2.1"
  )
  expect_identical(form(valid), rep("address-literal", length(valid)))
  wrong <- c(
    "IPv6:::192.0.2.1.", "IPv6:::1.", "IPv6::::::::", "IPv6:", "IPv6:1",
    "IPv6:::256.0.2.1", "IPv6:::192.0.2", "IPv6:::12345", "IPv6:::g",
    "IPv6:1:2:3:4:5:6:7", "IPv6:1:2:3:4:5:6:7:8:9", "IPv6:1::2::3",
    "IPv6:1:2:3:4:5:6:7::", "IPv6:1:2:3:4:5::192.0.2.1", "IPv6:192.0.2.1",
    "IPv6:1:2:3:4:5:6:7:192.0.2.1", "IPv5:::1", "::1"
  )
  expect_identical(form(wrong), rep("invalid", length(wrong)))
})

test_that("a recipient with no structural @ is invalid, not indeterminate", {
  r <- get_mailto_recipients("mailto:noatsign", scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  expect_identical(r$mailto_local_part_form, "invalid")
})

test_that("public-suffix-known is non-validating and domain-form only", {
  # dotless dot-atom is a valid mailto domain form but not PSL-known.
  r <- get_mailto_recipients("mailto:a@localhost",
    scheme_acceptance = "general")
  expect_identical(r$mailto_domain_form, "ascii-dot-atom-text")
  expect_false(r$public_suffix_known)
})

test_that("empty positional to yields zero rows", {
  expect_identical(
    nrow(get_mailto_recipients("mailto:?subject=x",
      scheme_acceptance = "general")),
    0L
  )
  expect_identical(
    nrow(get_mailto_recipients("mailto:", scheme_acceptance = "general")),
    0L
  )
})

test_that("non-mailto URLs contribute no rows", {
  expect_identical(
    nrow(get_mailto_recipients("http://example.com/",
      scheme_acceptance = "general")),
    0L
  )
})

test_that("web acceptance never parses mailto (zero rows)", {
  expect_identical(
    nrow(get_mailto_recipients("mailto:a@b.com", scheme_acceptance = "web")),
    0L
  )
})

test_that("bare defaults parse mailto without erroring (RURL-usbeqbcb)", {
  # The `scheme_acceptance` formal here is deliberately reversed relative to
  # `.parse_options()` ("general" first, because mailto is a general-scheme
  # context). Forwarding that unresolved length-2 default aborted in
  # `match.arg()` ("'arg' must be of length 1"), so every call at bare defaults
  # errored from 2.6.0 on. Defaults must round-trip to "general".
  r <- get_mailto_recipients("mailto:jane@example.com")
  expect_s3_class(r, "data.frame")
  expect_identical(nrow(r), 1L)
  expect_identical(r$url, "mailto:jane@example.com")
  expect_identical(r$mailto_local_part_form, "dot-atom-text")
  expect_identical(r$mailto_domain_form, "ascii-dot-atom-text")
  expect_identical(
    r,
    get_mailto_recipients("mailto:jane@example.com",
      missing_scheme = "http", scheme_acceptance = "general")
  )
})

test_that("the return shape is a stable data.frame for degenerate input", {
  z <- get_mailto_recipients(character(0), scheme_acceptance = "general")
  expect_s3_class(z, "data.frame")
  expect_identical(nrow(z), 0L)
  expect_named(
    z,
    c("url", "recipient_index", "mailto_local_part_raw",
      "mailto_local_part_form", "mailto_domain_raw",
      "mailto_domain_form", "smtp_mailbox_rhs_syntax_form",
      "public_suffix_known", "smtp_domain_wire_form",
      "smtp_envelope_wire_mode", "smtp_envelope_address_requires_smtputf8",
      "smtp_local_part_length_ok", "smtp_direct_forward_path_fits",
      "parse_status", "url_diagnostics")
  )
  expect_type(z$url_diagnostics, "list")
})

test_that("mailto_local_part_raw is each local part as written", {
  # RURL-xwsyfkwh
  locals <- c("a%00zz", "a%FF", "a%20b", "jane", "caf%C3%A9")
  r <- get_mailto_recipients(paste0("mailto:", locals, "@b.com"),
    scheme_acceptance = "general")
  expect_identical(r$mailto_local_part_raw, locals)
  expect_identical(r$mailto_local_part_form[1:2], c("invalid", "invalid"))
  # get_user() gives none of them: a mailto has no authority (RURL-ezzhzoyf).
  expect_identical(
    get_user(paste0("mailto:", locals, "@b.com"),
      scheme_acceptance = "general", url_standard = "rfc3986"),
    rep(NA_character_, 5L)
  )

  # A quoted local part keeps its comma, and each recipient gets its own.
  m <- get_mailto_recipients(
    "mailto:x@a.com,%22b,c%22@b.org,d%2Ce@c.net",
    scheme_acceptance = "general"
  )
  expect_identical(m$mailto_local_part_raw, c("x", "%22b,c%22", "d%2Ce"))

  # Under "whatwg" the column is the parsed path's spelling, not the input's.
  w <- get_mailto_recipients(
    c("mailto:caf\u00e9@b.com", "mailto:j\tane@b.com", "mailto:a%00zz@b.com"),
    url_standard = "whatwg", scheme_acceptance = "general"
  )
  expect_identical(w$mailto_local_part_raw, c("caf%C3%A9", "jane", "a%00zz"))

  # No single structural @: no local part to report.
  n <- get_mailto_recipients("mailto:nobody", scheme_acceptance = "general")
  expect_identical(n$mailto_local_part_raw, NA_character_)
})

test_that("mixed vectors keep per-URL provenance and skip non-mailto rows", {
  r <- get_mailto_recipients(
    c("http://x.com/", "mailto:a@example.com,b@example.org", "mailto:?to=x"),
    scheme_acceptance = "general"
  )
  expect_identical(nrow(r), 2L)
  expect_identical(unique(r$url), "mailto:a@example.com,b@example.org")
})

test_that("non-character input is rejected", {
  expect_error(get_mailto_recipients(42), "must be a character vector")
})

# --- SMTP wire-projection tier (opt-in, RURL-nivxvldd) -----------------------

test_that("wire columns are always present but sentinel by default", {
  r <- get_mailto_recipients("mailto:a@example.com",
    scheme_acceptance = "general")
  expect_identical(ncol(r), 15L)
  expect_identical(r$smtp_domain_wire_form, "unavailable")
  expect_identical(r$smtp_envelope_wire_mode, "unavailable")
  expect_true(is.na(r$smtp_envelope_address_requires_smtputf8))
  expect_true(is.na(r$smtp_local_part_length_ok))
  expect_true(is.na(r$smtp_direct_forward_path_fits))
})

test_that("an all-ASCII address needs no SMTPUTF8", {
  r <- get_mailto_recipients("mailto:jane@example.com",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(r$smtp_domain_wire_form, "ascii-domain")
  expect_identical(r$smtp_envelope_wire_mode, "ascii")
  expect_false(r$smtp_envelope_address_requires_smtputf8)
})

test_that("a U-label domain requires SMTPUTF8; its A-label does not", {
  u <- get_mailto_recipients("mailto:a@münchen.de",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(u$smtp_domain_wire_form, "u-label-domain")
  expect_identical(u$smtp_envelope_wire_mode, "smtputf8")
  expect_true(u$smtp_envelope_address_requires_smtputf8)

  a <- get_mailto_recipients("mailto:a@xn--mnchen-3ya.de",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(a$smtp_domain_wire_form, "a-label-domain")
  expect_false(a$smtp_envelope_address_requires_smtputf8)
})

test_that("a non-ASCII local-part alone requires SMTPUTF8, independent of the
           (invalid) RFC 6068 verdict", {
  r <- get_mailto_recipients("mailto:ünïcöde@example.com",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(r$mailto_local_part_form, "invalid")
  expect_identical(r$smtp_domain_wire_form, "ascii-domain")
  expect_true(r$smtp_envelope_address_requires_smtputf8)
})

test_that("a bracketed IPv4 literal projects as an ASCII address-literal", {
  r <- get_mailto_recipients("mailto:x@[192.168.0.1]",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(r$smtp_domain_wire_form, "address-literal")
  expect_identical(r$smtp_envelope_wire_mode, "ascii")
})

test_that("the 64-octet local-part limit is measured on wire octets", {
  ok <- get_mailto_recipients(
    paste0("mailto:", strrep("a", 64L), "@example.com"),
    scheme_acceptance = "general", smtp_wire = TRUE
  )
  expect_true(ok$smtp_local_part_length_ok)
  over <- get_mailto_recipients(
    paste0("mailto:", strrep("a", 65L), "@example.com"),
    scheme_acceptance = "general", smtp_wire = TRUE
  )
  expect_false(over$smtp_local_part_length_ok)
})

test_that("an unprojectable (mailto bracketed, non-literal) RHS is unavailable
           but a valid local-part still gets its length", {
  r <- get_mailto_recipients("mailto:user@%5Ba,b%5D",
    scheme_acceptance = "general", smtp_wire = TRUE)
  expect_identical(r$smtp_domain_wire_form, "unavailable")
  expect_identical(r$smtp_envelope_wire_mode, "unavailable")
  expect_true(is.na(r$smtp_envelope_address_requires_smtputf8))
  expect_true(r$smtp_local_part_length_ok)
  expect_true(is.na(r$smtp_direct_forward_path_fits))
})

test_that("quoted spaces project to SMTP but tabs never do", {
  # RFC 6068 section 2 item 3 excludes both, even after a backslash.
  # RFC 5321 section 4.1.2 admits SP in qtextSMTP and quoted-pairSMTP.
  urls <- c(
    "mailto:%22a%20b%22@b.com", "mailto:%22%5C%20%22@b.com",
    "mailto:%22a%09b%22@b.com", "mailto:%22%5C%09%22@b.com"
  )
  for (std in c("rfc3986", "whatwg")) {
    r <- get_mailto_recipients(urls, url_standard = std, smtp_wire = TRUE)
    expect_identical(r$mailto_local_part_form, rep("invalid", 4L))
    expect_identical(r$smtp_envelope_wire_mode,
                     c("ascii", "ascii", "unavailable", "unavailable"))
    expect_identical(r$smtp_local_part_length_ok, c(TRUE, TRUE, NA, NA))
  }
})

test_that("only mailto admits an escaped NUL in a quoted local part", {
  # RURL-mxsyzrho: RFC 6068 section 2 forbids <NO-WS-CTL> (item 2) and
  # whitespace (item 3) in a local part, so of RFC 5322 section 4.1's obs-qp
  # and obs-qtext only "\" before %d0 stands. RFC 5321 section 4.1.2 has no
  # obsolete forms, so the SMTP projection refuses it too.
  q <- rurl:::.email_valid_quoted_codes
  expect_true(q(c(92L, 0L), smtp = FALSE))
  expect_false(q(c(92L, 0L), smtp = TRUE))
  # obs-qtext, an escaped control or DEL, an escaped CR or LF, a bare NUL, CR
  # or LF, a dangling escape, a bare quote.
  for (code in list(1L, 8L, 11L, 12L, 14L, 31L, 127L, c(92L, 10L),
                    c(92L, 13L), c(92L, 1L), c(92L, 127L), 0L, 10L, 13L, 92L,
                    34L)) {
    expect_false(q(code, smtp = FALSE), label = toString(code))
    expect_false(q(code, smtp = TRUE), label = toString(code))
  }
  expect_true(q(c(97L, 92L, 34L, 98L), smtp = TRUE))
  expect_true(q(233L, smtp = TRUE))
  expect_false(q(233L, smtp = FALSE))
  expect_false(q(c(92L, 233L), smtp = TRUE))
  expect_false(q(c(92L, 233L), smtp = FALSE))
  expect_identical(rurl:::.email_smtp_localpart_mode("\"\001\""),
                   "unavailable")
  expect_identical(rurl:::.email_smtp_localpart_mode("\"\177\""),
                   "unavailable")
})

test_that("smtp_wire must be a valid flag", {
  expect_error(
    get_mailto_recipients("mailto:a@b.com", scheme_acceptance = "general",
      smtp_wire = "yes")
  )
})

# --- A mailto URL has no host: the accessors give none (RURL-ezzhzoyf) -------
# WHATWG URL Standard: "A URL's host is null or a host", and a non-special
# scheme not followed by `/` goes to the opaque path state, which sets no host.
# RFC 3986 section 3: an authority exists only after `//`. These were the ADR
# 0012 D7 recipient-extraction pins; the recipient is read from
# get_mailto_recipients() instead.

test_that("the host accessors give a mailto URL no host under both standards", {
  for (std in c("whatwg", "rfc3986")) {
    ga <- list(scheme_acceptance = "general", url_standard = std)
    u <- "mailto:jane@example.com"
    expect_identical(do.call(get_host, c(list(u), ga)), NA_character_,
      label = std)
    expect_identical(do.call(get_domain, c(list(u), ga)), NA_character_,
      label = std)
    expect_identical(do.call(get_tld, c(list(u), ga)), NA_character_,
      label = std)
    expect_identical(do.call(get_user, c(list(u), ga)), NA_character_,
      label = std)
    expect_identical(do.call(get_userinfo, c(list(u), ga)), NA_character_,
      label = std)
  }
})

test_that("the ticket's calls match the parse record and the foo: control", {
  for (std in c("whatwg", "rfc3986")) {
    ga <- list(scheme_acceptance = "general", url_standard = std)
    u <- c("mailto:a@b.com", "foo:a@b.com")
    expect_identical(do.call(get_host, c(list(u), ga)), c(NA_character_, NA),
      label = std)
    expect_identical(do.call(get_user, c(list(u), ga)), c(NA_character_, NA),
      label = std)
    expect_identical(do.call(get_domain, c(list(u), ga)), c(NA_character_, NA),
      label = std)
    expect_identical(do.call(get_host_type, c(list(u), ga)),
      c("missing", "missing"), label = std)
    expect_identical(do.call(safe_parse_urls, c(list(u), ga))$host,
      c(NA_character_, NA), label = std)
  }
})

test_that("a mailto recipient gets no PSL decomposition from the accessors", {
  ga <- list(scheme_acceptance = "general", url_standard = "rfc3986")
  u <- "mailto:bob@mail.example.co.uk"
  expect_identical(do.call(get_host, c(list(u), ga)), NA_character_)
  expect_identical(do.call(get_subdomain, c(list(u), ga)), NA_character_)
  expect_identical(do.call(get_domain, c(list(u), ga)), NA_character_)
  expect_identical(do.call(get_tld, c(list(u), ga)), NA_character_)
})

test_that("a multi-recipient mailto has no host; each recipient is a row", {
  ga <- list(scheme_acceptance = "general", url_standard = "rfc3986")
  u <- "mailto:a@example.com,b@other.org"
  expect_identical(do.call(get_host, c(list(u), ga)), NA_character_)
  expect_identical(do.call(get_user, c(list(u), ga)), NA_character_)
  r <- get_mailto_recipients(u, scheme_acceptance = "general")
  expect_identical(r$mailto_local_part_raw, c("a", "b"))
  expect_identical(r$mailto_domain_raw, c("example.com", "other.org"))
})

test_that("mailto_domain_raw is each domain as written, NA with the local", {
  # Raw like mailto_local_part_raw: no percent-decoding, any RHS form.
  doms <- c("b.com", "b%C3%BCcher.de", "%5Ba,b%5D", "[192.168.0.1]",
    "evil.com%00.good.com", "mail.example.co.uk")
  r <- get_mailto_recipients(paste0("mailto:jane@", doms),
    scheme_acceptance = "general")
  expect_identical(r$mailto_domain_raw, doms)
  expect_identical(r$mailto_domain_form[c(1L, 2L, 3L, 5L)],
    c("ascii-dot-atom-text", "idna2008-domain", "bracketed-domain", "invalid"))

  # Under "whatwg" it is the parsed path's spelling, as for the local part.
  w <- get_mailto_recipients(c("mailto:a@b\u00fccher.de", "mailto:a@b\t.de"),
    url_standard = "whatwg", scheme_acceptance = "general")
  expect_identical(w$mailto_domain_raw, c("b%C3%BCcher.de", "b.de"))

  # No single structural @: NA, exactly where the local part is NA.
  n <- get_mailto_recipients(c("mailto:nobody", "mailto:user%40example.com"),
    scheme_acceptance = "general")
  expect_identical(n$mailto_domain_raw, c(NA_character_, NA))
  expect_identical(is.na(n$mailto_domain_raw), is.na(n$mailto_local_part_raw))
})

test_that("extraction is a strict no-op under the explicit web acceptance", {
  expect_true(is.na(get_host("mailto:jane@example.com",
                             scheme_acceptance = "web")))
  expect_true(is.na(get_user("mailto:jane@example.com",
                             scheme_acceptance = "web")))
  expect_true(is.na(get_domain("mailto:jane@example.com",
                             scheme_acceptance = "web")))
})

test_that("extraction never disturbs the mailto clean_url / round-trip", {
  ga <- list(scheme_acceptance = "general", url_standard = "rfc3986")
  for (u in c("mailto:jane@example.com", "mailto:a@x.com,b@y.com",
    "mailto:a@example.com?subject=hi")) {
    expect_identical(do.call(get_clean_url, c(list(u), ga)), u)
    expect_identical(do.call(get_parse_status, c(list(u), ga)), "ok")
  }
})

# --- Locale-invariance of email unit-role case mapping (RURL-hckljpwh) ------
# `.email_unit_role()` used base `toupper()` to fold a `%XX` triplet before
# comparing it to the encoded delimiters (`%22` / `%5B` / `%5D` / `%5C`). That
# is the same locale-tailored case mapping RURL-ugfpuotu removed from the URL
# syntax path, and it carried a second, portable defect: base `toupper()`
# routes through `utf8towcs()`, which REJECTS the code points the hostile-input
# corpora carry (the U+FFFF noncharacter), so a mailto containing one raised
# "invalid input in 'utf8towcs'" out of `get_mailto_recipients()`. The ASCII
# helper's `stringi` fallback survives those rows, which is exactly why it
# exists.
#
# Local twin of the same-named helper in test-parse-phases.R (testthat gives
# each test file its own environment, so a helper cannot be shared between
# them). The locale is forced through `stringi::stri_locale_set()` rather than
# the system locale so the tailoring is available everywhere, including CI.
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

test_that("a U+FFFF unit classifies as data instead of erroring", {
  expect_identical(rurl:::.email_unit_role("￿"), "other")
})

test_that("get_mailto_recipients() survives a U+FFFF local part", {
  r <- get_mailto_recipients("mailto:a￿b@example.com",
    scheme_acceptance = "general")
  expect_identical(nrow(r), 1L)
  expect_identical(r$mailto_local_part_form, "invalid")
})

test_that("unit roles are stable under a Turkish session locale", {
  .with_turkish_stri_locale({
    # Guard: the tailoring is actually armed in this session.
    expect_identical(stringi::stri_trans_tolower("WIKI"), "wıkı")

    # Encoded delimiters fold ASCII-only, in either input case.
    expect_identical(rurl:::.email_unit_role("%22"), "quote")
    expect_identical(rurl:::.email_unit_role("%5b"), "bopen")
    expect_identical(rurl:::.email_unit_role("%5d"), "bclose")
    expect_identical(rurl:::.email_unit_role("%5c"), "bslash")
    # `%2C` / `%40` stay DATA; raw delimiters keep their roles.
    expect_identical(rurl:::.email_unit_role("%2c"), "other")
    expect_identical(rurl:::.email_unit_role("%40"), "other")
    expect_identical(rurl:::.email_unit_role(","), "comma")
    expect_identical(rurl:::.email_unit_role("@"), "at")
    # The dotless/dotted i pair is data whichever way a locale maps it.
    expect_identical(rurl:::.email_unit_role("ı"), "other")
    expect_identical(rurl:::.email_unit_role("İ"), "other")

    r <- get_mailto_recipients(
      "mailto:%22a,b%22@example.com,c@example.org",
      scheme_acceptance = "general"
    )
    expect_identical(nrow(r), 2L)
  })
})
