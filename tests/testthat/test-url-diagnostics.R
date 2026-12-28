# Tests for the diagnostics + host_type infrastructure (RURL-csdrxdoj, epic
# RURL-eqzkkohm; PRD §6.2, §6.3, §7). T2 ships the plumbing and the empty
# companion-helper surface: with no emitter wired yet the helpers return the
# documented empty shapes, and url_standard = NULL adds no new output anywhere.
# The host (RURL-luwvkwhd) and path (RURL-gjltzwmp / RURL-bbmuehsx) tickets add
# the emissions and assert token presence against this same helper contract.

# --- Vocabulary: the closed set, pinned --------------------------------------
#
# This test pins `.URL_DIAGNOSTICS` as a CLOSED SET. It is deliberately NOT a
# docs-sync gate, and its former name ("matches the PRD §7 table verbatim")
# claimed that it was: the referenced table in the v1 selector PRD is a
# graduated, historical spec (ADR 0008) and had not tracked the vocabulary for
# many releases -- it was missing `control-char-stripped`,
# `host-charset-shimmed`, `leading-trailing-stripped` and every Layer-5 token.
# Anyone adding a token trusted the name and went looking for a registry that
# did not exist.
#
# The docs-sync half now lives where it can actually hold: the "Diagnostic
# vocabulary (canonical)" section of get_url_diagnostics(), enforced against
# this registry in both directions by tools/diagnostics-doc-consistency.R
# (a CI gate, `verify` -> diagnostics-docs). Adding a token costs an edit HERE,
# in R/diagnostics.R, and in that section (RURL-vwkjtoer).

test_that("the diagnostics vocabulary is the pinned closed set", {
  # Authoritative names; these supersede the research-doc drafts. Order is not
  # semantically meaningful, so compare as sets.
  expect_setequal(
    rurl:::.URL_DIAGNOSTICS,
    c(
      "ipv4-number-form", "ipv4-non-dotted", "ipv4-short-form",
      "ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero",
      "ipv4-out-of-range", "ipv6-non-canonical", "ipv6-embedded-ipv4",
      "encoded-dot-segment", "encoded-reserved-path-byte",
      "scheme-inferred",
      "explicit-default-port", "non-default-port",
      "port-out-of-integer-range", "invalid-reverse-solidus",
      "host-depends-on-parser",
      "control-char-stripped", "leading-trailing-stripped",
      "host-charset-shimmed",
      "domain-label-too-long", "domain-name-too-long", "domain-empty-label",
      "domain-hyphen-violation", "domain-std3-violation",
      "domain-invalid-ace-label",
      # Layer 5 SELECTED diagnostics (ADR 0012 D5, RURL-izsouyxs).
      "invalid-URL-unit", "invalid-credentials",
      "unicode-outside-rfc3986-uri", "transform-skipped-ineligible-scheme",
      "ws-fragment-forbidden", "ws-userinfo-forbidden",
      "mailto-fragment-discouraged", "tel-missing-phone-context",
      "data-missing-comma", "file-non-absolute-path",
      "file-userinfo-extension", "file-component-outside-rfc8089"
    )
  )
  # No duplicates, no stray whitespace.
  expect_identical(anyDuplicated(rurl:::.URL_DIAGNOSTICS), 0L)
  expect_false(any(grepl("\\s", rurl:::.URL_DIAGNOSTICS)))
  # The superseded research-doc drafts must NOT leak into the vocabulary.
  expect_false(any(
    c("non-decimal-ipv4", "ambiguous-octet", "decoded-reserved") %in%
      rurl:::.URL_DIAGNOSTICS
  ))
})

test_that("the host_type vocabulary matches PRD §6.3", {
  expect_setequal(
    rurl:::.HOST_TYPES,
    c("domain", "ipv4", "ipv6", "ipvfuture", "reg-name", "missing")
  )
})

# --- Accumulator ------------------------------------------------------------

test_that(".diag_new builds a length-n list of empty character vectors", {
  expect_identical(rurl:::.diag_new(0L), list())
  acc <- rurl:::.diag_new(3L)
  expect_length(acc, 3L)
  expect_true(all(vapply(acc, identical, logical(1), character(0))))
})

test_that(".diag_add appends a token to the masked rows only", {
  acc <- rurl:::.diag_new(3L)
  acc <- rurl:::.diag_add(acc, c(TRUE, FALSE, TRUE), "ipv4-octal")
  expect_identical(acc[[1L]], "ipv4-octal")
  expect_identical(acc[[2L]], character(0))
  expect_identical(acc[[3L]], "ipv4-octal")
  # A second token accumulates (a URL can carry several).
  acc <- rurl:::.diag_add(acc, c(TRUE, FALSE, FALSE), "ipv4-leading-zero")
  expect_identical(acc[[1L]], c("ipv4-octal", "ipv4-leading-zero"))
  # NA mask positions are treated as FALSE, not appended.
  acc <- rurl:::.diag_add(acc, c(NA, NA, NA), "ipv4-non-dotted")
  expect_identical(acc[[3L]], "ipv4-octal")
})

test_that(".diag_add rejects tokens outside the vocabulary", {
  acc <- rurl:::.diag_new(1L)
  expect_error(
    rurl:::.diag_add(acc, TRUE, "not-a-real-token"),
    "diagnostic token must be one of"
  )
  expect_error(
    rurl:::.diag_add(acc, TRUE, c("ipv4-octal", "ipv4-non-dotted")),
    "diagnostic token must be one of"
  )
})

# --- get_host_type() defaults to whatwg (ADR 0020 D4) -----------------------

test_that("ipv4 tokens keep their per-row order in a mixed vector (#50)", {
  add <- rurl:::.ipv4_host_diagnostics
  host <- c(
    "0x7f.1", "example.com", "010.0.0.1", "1.2.3.4", "0177.256.1", NA,
    "0x7f.1", "2130706433", "08"
  )
  got <- add(rurl:::.diag_new(length(host)), host, rep(TRUE, length(host)))
  one <- lapply(host, function(x) add(list(character()), x, TRUE)[[1L]])
  expect_identical(got, one)
  octal <- c("ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero")
  short_hex <- c("ipv4-short-form", "ipv4-non-decimal")
  expect_identical(got, list(
    short_hex, character(), octal, character(),
    c("ipv4-short-form", octal, "ipv4-out-of-range"), character(),
    short_hex, c("ipv4-number-form", "ipv4-non-dotted"),
    c("ipv4-number-form", octal)
  ))
  # A row outside the mask gets nothing, and the row's earlier tokens stay.
  earlier <- rep(list("encoded-dot-segment"), 2L)
  expect_identical(add(earlier, host[1:2], c(FALSE, TRUE)), earlier)
  expect_identical(
    add(earlier, host[1:2], c(TRUE, NA))[[1L]],
    c("encoded-dot-segment", short_hex)
  )
})

test_that("a numeric host is told behind a dot, fullwidth or escaped (#63)", {
  number <- c("ipv4-number-form", "ipv4-non-dotted")
  hex <- "ipv4-non-decimal"
  octal <- c("ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero")
  wide <- "\uff11\uff13\uff14\uff17\uff14\uff14\uff10\uff17\uff12"
  want <- list(
    "134744072" = number, "134744072." = number,
    "0x08.8.8.8" = hex, "0x08.8.8.8." = hex, "%30x08.8.8.8" = hex,
    "010.0.0.1" = octal, "010.0.0.1." = octal,
    # Escaped digits, an escaped root dot, escaped fullwidth digits, and an
    # escaped soft hyphen, which UTS #46 drops.
    "%31%33%34744072" = number, "134744072%2E" = number,
    "134744072%E3%80%82" = number, "%EF%BC%91.1" = "ipv4-short-form",
    "13%C2%AD4744072" = number,
    # A canonical address keeps none, and no other name gains one.
    "8.8.8.8" = character(), "8.8.8.8." = character(),
    "%38.8.8.8" = character(), "%62.com" = character(),
    "a.134744072.example." = character(),
    "b%C3%BCcher.example" = character()
  )
  urls <- paste0("http://", names(want), "/")
  for (std in c("whatwg", "rfc3986")) {
    for (acceptance in c("web", "general")) {
      got <- get_url_diagnostics(urls, url_standard = std,
                                 scheme_acceptance = acceptance)
      got <- lapply(got, function(x) grep("^ipv4-", x, value = TRUE))
      expect_identical(got, unname(want), label = paste(std, acceptance))
    }
  }
  # RFC 3986 has no raw non-ASCII, so these fail there and have no host.
  raw <- c(wide, paste0(wide, "\u3002"), paste0(wide, "."))
  raw <- paste0("http://", raw, "/")
  expect_identical(get_url_diagnostics(raw, url_standard = "whatwg"),
                   rep(list(number), 3L))
  expect_identical(get_host(raw, url_standard = "whatwg"), rep("8.8.8.8", 3L))
  expect_identical(get_host_type(raw, url_standard = "rfc3986"),
                   rep(NA_character_, 3L))
  told <- unlist(get_url_diagnostics(raw, url_standard = "rfc3986"))
  expect_false(any(startsWith(told, "ipv4-")))
  # The policy helpers read the same facts.
  expect_identical(
    check_hosts(urls[2L], url_standard = "whatwg")$reasons[[1L]],
    check_hosts(urls[1L], url_standard = "whatwg")$reasons[[1L]]
  )
})

test_that("a raw line terminator beside the host hides no number (#63)", {
  # WHATWG percent-encodes these in a path and in the userinfo, and neither is
  # the host.
  number <- c("ipv4-number-form", "ipv4-non-dotted")
  for (raw in c("\u2028", "\u2029", "\u0085", "\x0b", "\x0c")) {
    urls <- paste0(
      c("http://134744072", "http://134744072.", "http://u:p@%31:80",
        "http://example.com", "foo://example.com"),
      "/a@%31:x", raw, "b"
    )
    expect_identical(
      lapply(get_url_diagnostics(urls, url_standard = "whatwg"), grep,
             pattern = "^ipv4-",
             value = TRUE),
      list(number, number, number, character(), character()),
      label = encodeString(raw)
    )
  }
  told <- get_url_diagnostics(
    c("http://%31:p\u2028q@example.com/", "http://x\u2028@%31/",
      "http://%32@x\u2028@y@%31:81/@%33\u2028"), url_standard = "whatwg"
  )
  expect_identical(told, list("invalid-credentials",
                              c(number, "invalid-credentials"),
                              c(number, "non-default-port",
                                "invalid-credentials")))
  expect_identical(check_hosts(c("http://example.com/a@%31:x\u2028b",
                                 "http://%31:p\u2028q@example.com/"))$seo,
                   c(TRUE, TRUE))
})

test_that("a name of very many numbers costs no reading of them (#63)", {
  local_mocked_bindings(
    .parse_ipv4_part_value = function(part) stop("a part was read")
  )
  facts <- .ipv4_shape_facts(c("1.2.3.4.5", "7", paste(1:500, collapse = ".")))
  expect_identical(which(facts$`ipv4-number-form`), 2L)
  expect_false(any(facts$`ipv4-out-of-range`))
})

test_that("get_host_type reads a missing or NULL url_standard as whatwg", {
  u <- c("http://example.com/", "http://2130706433/", "not-a-url")
  # ADR 0020 D4 supersedes ADR 0015: omitted and explicitly NULL are both
  # the whatwg answer, not an error.
  want <- get_host_type(u, url_standard = "whatwg")
  expect_identical(want, c("domain", "ipv4", NA))
  expect_identical(get_host_type(u), want)
  expect_identical(get_host_type(u, url_standard = NULL), want)
})

test_that("get_host_type classifies per selector (host model, RURL-luwvkwhd)", {
  # The host model fills the T2 surface: host_type is an (host, url_standard)
  # function. Full table coverage lives in test-url-standard-host.R; this pins
  # the helper wiring returns one token per URL, not NA, under a selector.
  u <- c("http://example.com/", "http://2130706433/")
  expect_identical(
    get_host_type(u, url_standard = "rfc3986"), c("domain", "reg-name")
  )
  expect_identical(
    get_host_type(u, url_standard = "whatwg"), c("domain", "ipv4")
  )
})

test_that("get_host_type validates input and length-0", {
  expect_identical(
    get_host_type(character(0), url_standard = "whatwg"), character(0)
  )
  expect_error(get_host_type(123), "must be a character vector")
  # url_standard is the last (2nd positional) argument.
  expect_error(get_host_type("http://ex.com/", url_standard = "bogus"),
               "url_standard must be")
})

# --- get_url_diagnostics() empty surface (T2) -------------------------------

test_that("get_url_diagnostics returns a bare vector for a length-1 url", {
  res <- get_url_diagnostics("http://example.com/", url_standard = "rfc3986")
  expect_type(res, "character")
  expect_identical(res, character(0))
})

test_that("get_url_diagnostics returns a length-n list for a vector url", {
  u <- c("http://example.com/", "http://2130706433/", "not-a-url")
  res <- get_url_diagnostics(u, url_standard = "whatwg")
  expect_type(res, "list")
  expect_length(res, length(u))
  # A clean host and an unparseable input carry no tokens; the numeric host
  # does (full token tables live in test-url-standard-host.R).
  expect_identical(res[[1L]], character(0))
  expect_setequal(res[[2L]], c("ipv4-number-form", "ipv4-non-dotted"))
  expect_identical(res[[3L]], character(0))
})

test_that("get_url_diagnostics handles length-0 and validates input", {
  expect_identical(get_url_diagnostics(character(0)), list())
  expect_identical(
    get_url_diagnostics(character(0), url_standard = "rfc3986"), list()
  )
  expect_error(get_url_diagnostics(list("x")), "must be a character vector")
  expect_error(
    get_url_diagnostics("http://ex.com/", url_standard = "bogus"),
    "url_standard must be"
  )
})

# --- No new output shape anywhere (AC #1 corollary) -------------------------

test_that("the helpers add no columns/fields to the parse result", {
  # Exercising the companion helpers must not perturb the parse result shape:
  # metadata lives ONLY on the helpers, never on safe_parse_urls()/
  # safe_parse_url() (PRD §6.3). Guards against a future emitter leaking a
  # column back into the engine.
  cols_before <- names(safe_parse_urls("http://ex.com/"))
  invisible(get_host_type("http://ex.com/", url_standard = "whatwg"))
  invisible(get_url_diagnostics("http://ex.com/", url_standard = "whatwg"))
  cols_after <- names(safe_parse_urls("http://ex.com/"))
  expect_identical(cols_after, cols_before)

  fields <- names(safe_parse_url("http://ex.com/", url_standard = "whatwg"))
  expect_false(any(c("host_type", "diagnostics") %in% fields))
})

# --- Layer 5 SELECTED diagnostics (ADR 0012 D5, RURL-izsouyxs) --------------
# SELECTED facts, never a conformance oracle: absence of a token never implies
# conformance. Two of them -- invalid-credentials and invalid-URL-unit -- are
# WHATWG-GENERIC and gate on the interpreting standard (url_standard =
# "whatwg"), not the acceptance axis, so they also fire on the `web` accept path
# (RURL-sgjzbqzk). Every OTHER L5 fact stays general-only. The true DEFAULT
# (url_standard = NULL) stays silent for ALL of them -- that is the D4
# byte-identity / CRAN lock.

gd <- function(u, standard = "whatwg") {
  get_url_diagnostics(u, url_standard = standard, scheme_acceptance = "general")
}

# The general-only L5 facts (everything except the two WHATWG-generic ones
# and `unicode-outside-rfc3986-uri`, which RUL-030 made the rfc3986 rejection
# reason on both acceptance routes).
l5_rfc_reason <- "unicode-outside-rfc3986-uri"
l5_general_only <- c(
  "transform-skipped-ineligible-scheme",
  "ws-fragment-forbidden", "ws-userinfo-forbidden",
  "mailto-fragment-discouraged", "tel-missing-phone-context",
  "data-missing-comma", "file-non-absolute-path",
  "file-userinfo-extension", "file-component-outside-rfc8089"
)
l5_whatwg_generic <- c("invalid-credentials", "invalid-URL-unit")

test_that("the general-only L5 facts stay dormant under web acceptance", {
  # An input that fires several under `general` fires none of the general-only
  # facts under explicit `web` admission, even with url_standard = "whatwg".
  web <- get_url_diagnostics("mailto:a@b.com#f",
                             scheme_acceptance = "web")
  expect_length(intersect(web, l5_general_only), 0L)
  web2 <- get_url_diagnostics("http://user@ex.com/%zz",
                             scheme_acceptance = "web")
  expect_length(intersect(web2, l5_general_only), 0L)
})

test_that("WHATWG-generic L5 facts fire under web + whatwg (RURL-sgjzbqzk)", {
  # invalid-credentials / invalid-URL-unit gate on the interpreting standard,
  # not acceptance -- so they fire on the pre-existing web route under
  # url_standard = "whatwg" (no scheme_acceptance = "general" needed).
  web2 <- get_url_diagnostics("http://user@ex.com/%zz", url_standard = "whatwg",
                              scheme_acceptance = "web")
  expect_true("invalid-credentials" %in% web2)
  expect_true("invalid-URL-unit" %in% web2)
  # A clean web+whatwg URL fires neither.
  clean <- get_url_diagnostics("http://ex.com/clean", url_standard = "whatwg")
  expect_length(intersect(clean, l5_whatwg_generic), 0L)
})

test_that("the default (and NULL) fires the whatwg-generic L5 facts", {
  # ADR 0020 D4: the default parse is whatwg, so the frozen profile's silence
  # is retired; the default reports what whatwg reports.
  u <- "http://user@ex.com/%zz"
  want <- get_url_diagnostics(u, url_standard = "whatwg")
  expect_true(all(c("invalid-credentials", "invalid-URL-unit") %in% want))
  expect_identical(get_url_diagnostics(u), want)
  expect_identical(get_url_diagnostics(u, url_standard = NULL), want)
})

test_that("transform-skipped-ineligible-scheme fires on non-HTTP(S) rows", {
  # Non-HTTP(S) schemes are ineligible for the SEO/semantic transforms (D2).
  expect_true(
    "transform-skipped-ineligible-scheme" %in% gd("ftp://ex.com/x")
  )
  expect_true(
    "transform-skipped-ineligible-scheme" %in% gd("mailto:a@b.com")
  )
  # ...and never on an eligible HTTP(S) row.
  expect_false(
    "transform-skipped-ineligible-scheme" %in% gd("http://ex.com/clean")
  )
  expect_false(
    "transform-skipped-ineligible-scheme" %in% gd("https://ex.com/clean")
  )
})

test_that("invalid-credentials fires for ANY userinfo under whatwg general", {
  expect_true("invalid-credentials" %in% gd("http://user@ex.com/"))
  expect_true("invalid-credentials" %in% gd("http://u:p@ex.com/"))
  expect_false("invalid-credentials" %in% gd("http://ex.com/"))
  # rfc3986 posture routes raw `@` to its own generic-grammar gate; the WHATWG
  # credentials fact does not fire there.
  expect_false("invalid-credentials" %in% gd("http://user@ex.com/", "rfc3986"))
})

test_that("invalid-URL-unit fires on malformed %-escapes and non-URL cps", {
  expect_true("invalid-URL-unit" %in% gd("http://ex.com/%zz"))
  expect_true("invalid-URL-unit" %in% gd("http://ex.com/a%2Gb"))
  expect_true("invalid-URL-unit" %in% gd("http://ex.com/a b"))
  expect_true("invalid-URL-unit" %in% gd("http://ex.com/a<b>c"))
  # A well-formed percent triplet and a clean path do NOT fire it.
  expect_false("invalid-URL-unit" %in% gd("http://ex.com/a%20b"))
  expect_false("invalid-URL-unit" %in% gd("http://ex.com/clean"))
  # A backslash is `invalid-reverse-solidus`, not `invalid-URL-unit`.
  expect_false("invalid-URL-unit" %in% gd("http://ex.com/a\\b"))
})

test_that("unicode-outside-rfc3986-uri names the rfc3986 rejection", {
  # RUL-030 (RFC 3986 S2, S2.5, S3.2.2): a raw non-ASCII code point is a
  # parse error under rfc3986 and this token, alone, names why -- on both
  # acceptance routes. Every other token is suppressed on the failed row.
  for (acc in c("general", "web")) {
    expect_identical(
      get_url_diagnostics("http://ex.com/ä", url_standard = "rfc3986",
                          scheme_acceptance = acc),
      "unicode-outside-rfc3986-uri", label = acc
    )
    expect_identical(
      get_parse_status("http://ex.com/ä", url_standard = "rfc3986",
                       scheme_acceptance = acc),
      "error", label = acc
    )
    # The percent-encoded twin parses and carries no token.
    expect_false(
      "unicode-outside-rfc3986-uri" %in%
        get_url_diagnostics("http://ex.com/%C3%A4", url_standard = "rfc3986",
                            scheme_acceptance = acc),
      label = acc
    )
  }
  # A row failing for an ASCII reason only does not carry it.
  expect_identical(gd("http://a|b/", "rfc3986"), character(0))
  # ASCII-only rfc3986 input does not fire it; nor does a whatwg parse.
  expect_false(
    "unicode-outside-rfc3986-uri" %in% gd("http://ex.com/x", "rfc3986")
  )
  expect_false(
    "unicode-outside-rfc3986-uri" %in% gd("http://ex.com/ä", "whatwg")
  )
})

test_that("ws/wss fragment and userinfo are two separate facts", {
  frag_only <- gd("ws://host/#f")
  expect_true("ws-fragment-forbidden" %in% frag_only)
  expect_false("ws-userinfo-forbidden" %in% frag_only)

  user_only <- gd("wss://user@host/")
  expect_true("ws-userinfo-forbidden" %in% user_only)
  expect_false("ws-fragment-forbidden" %in% user_only)
  # WHATWG's generic credentials fact ALSO fires for the ws userinfo.
  expect_true("invalid-credentials" %in% user_only)

  both <- gd("ws://user@host/#frag")
  expect_true(all(
    c("ws-fragment-forbidden", "ws-userinfo-forbidden") %in% both
  ))
  # A clean ws URL carries neither ws fact.
  clean <- gd("wss://host/path")
  expect_false(any(
    c("ws-fragment-forbidden", "ws-userinfo-forbidden") %in% clean
  ))
})

test_that("mailto fragment is a selected fact (RFC 6068)", {
  expect_true(
    "mailto-fragment-discouraged" %in% gd("mailto:a@b.com#section")
  )
  expect_false("mailto-fragment-discouraged" %in% gd("mailto:a@b.com"))
})

test_that("data missing comma is a selected fact (RFC 2397)", {
  expect_true("data-missing-comma" %in% gd("data:text/plain"))
  expect_false("data-missing-comma" %in% gd("data:text/plain,hi"))
  expect_false("data-missing-comma" %in% gd("data:,"))
})

test_that("tel missing phone-context is a selected fact (RFC 3966)", {
  # A local number (no leading "+") without ;phone-context= fires.
  expect_true("tel-missing-phone-context" %in% gd("tel:555-1234"))
  # A global number (leading "+") is exempt.
  expect_false("tel-missing-phone-context" %in% gd("tel:+1-800-555-1234"))
  # A local number WITH ;phone-context= is exempt.
  expect_false(
    "tel-missing-phone-context" %in%
      gd("tel:555-1234;phone-context=+1-555")
  )
})

test_that("file rfc-syntax shape facts fire (RFC 8089)", {
  # Non-absolute (rootless) path.
  expect_true(
    "file-non-absolute-path" %in% gd("file:relative/path", "rfc3986")
  )
  expect_false(
    "file-non-absolute-path" %in% gd("file:/etc/hosts", "rfc3986")
  )
  # Query/fragment: RFC 8089 never mentions either, so they are inherited
  # generic RFC 3986 components -- reported as a fact, NOT rejected. For the
  # fragment, RFC 3986 S3.5 forbids scheme specs from restricting it at all
  # (RFC 8118 S3 depends on this: file:///doc.pdf#page=2).
  expect_true(
    "file-component-outside-rfc8089" %in% gd("file:/p?q=1", "rfc3986")
  )
  expect_true(
    "file-component-outside-rfc8089" %in% gd("file:/p#frag", "rfc3986")
  )
  expect_false(
    "file-component-outside-rfc8089" %in% gd("file:/ok/path", "rfc3986")
  )
  # userinfo IS admitted, by App. E.1/F's non-normative production, and is
  # surfaced as a fact rather than discarded.
  expect_true(
    "file-userinfo-extension" %in% gd("file://u@h/p", "rfc3986")
  )
  expect_false(
    "file-userinfo-extension" %in% gd("file://h/p", "rfc3986")
  )
  # A port used to be a parse FAILURE under Gate 2. RURL-uhkofhjf made it the
  # FACT that ADR 0012 D5 already listed it as, alongside the userinfo above:
  # RFC 8089's silence about a port is a scheme-specific narrowing, and under
  # the scheme-agnostic rfc3986 selector an overlay may not gate the parse. So
  # the row is `ok` and the fact is reported, grouped with query/fragment.
  expect_identical(
    safe_parse_urls(
      "file://h:8080/p",
      url_standard = "rfc3986", scheme_acceptance = "general"
    )$parse_status,
    "ok"
  )
  expect_true(
    "file-component-outside-rfc8089" %in% gd("file://h:8080/p", "rfc3986")
  )
  # The default whatwg rejects it too: a WHATWG file host takes no port.
  expect_identical(
    suppressWarnings(get_parse_status("file://h:8080/p")), "error"
  )
})

# The return contract of the three companion helpers, pinned because the
# roxygen @return sections make claims about it that nothing else would catch
# drifting (RURL-hikovisr, then RURL-kbpyivuk / ADR 0015, ADR 0020).
#
# Before ADR 0015 these pinned an AMBIGUITY: NA and character(0) each meant
# both "no selector" and a real finding. ADR 0015 made url_standard required;
# ADR 0020 D4 gives it the default "whatwg", which names a standard, so the
# overload stays gone: what is pinned now is that a missing selector answers
# exactly as whatwg does.
test_that("all three helpers read a missing selector as whatwg identically", {
  # ADR 0020 D4 supersedes ADR 0015: the default names a standard, so NA and
  # character(0) still mean only a finding, never "no selector".
  u <- c("http://example.com/", "http://2130706433/", "not a url")
  for (fn in list(get_host_type, get_url_diagnostics, get_scheme_class)) {
    want <- fn(u, url_standard = "whatwg")
    expect_identical(fn(u), want)
    expect_identical(fn(u, url_standard = NULL), want)
  }
})

test_that("get_host_type(): NA now means unclassifiable, and nothing else", {
  # The overload the docs used to warn about: the left side is unclassifiable
  # input under a selector, the right side USED to be the same all-NA answer
  # for well-formed input with no selector. The right side no longer exists.
  expect_identical(
    get_host_type(c("/relative/path", ""), url_standard = "rfc3986"),
    rep("missing", 2L)
  )
  expect_false(anyNA(
    get_host_type(
      c("http://example.com/", "http://2130706433/", "http://[::1]/"),
      url_standard = "whatwg"
    )
  ))
})

test_that("get_scheme_class(): never NA, under either profile", {
  # With a selector nothing falls through to NA, and there is no longer a
  # selector-less arm that could produce one -- so NA is unreachable.
  awkward <- c(
    "http://example.com/", "/relative", "://bad", "", NA_character_,
    "http://x|y/", "mailto:a@b.c", "not a url", "http://[::1]/", "ftp://h/"
  )
  for (std in c("rfc3986", "whatwg")) {
    got <- get_scheme_class(awkward, url_standard = std)
    expect_false(anyNA(got), info = std)
    expect_true(
      all(got %in% c("special", "non-special", "missing-or-error")),
      info = std
    )
  }
})

test_that("get_url_diagnostics(): empty IS a clean verdict now", {
  dirty <- "http://2130706433/"
  clean <- "http://example.com/"
  # Under a selector this URL raises tokens and the clean one does not ...
  expect_gt(length(get_url_diagnostics(dirty, url_standard = "whatwg")), 0L)
  expect_identical(
    get_url_diagnostics(clean, url_standard = "whatwg"), character(0)
  )
  # ... and the default call is the whatwg one, so it cannot make the dirty
  # URL look like the clean one.
  expect_identical(get_url_diagnostics(dirty),
                   get_url_diagnostics(dirty, url_standard = "whatwg"))
})
