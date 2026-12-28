skip_on_cran()

# Output surface (d) -- safe display.
#
# The specification under test is P2.7 D-D
# (`design/work/url-v3/decisions/P2.7-display-and-resolver-output.md`), and
# P2.7 §7 names S3-F3's five worked examples as the acceptance criteria D-D must
# be tested against. Those five come first, by name.

fmt <- function(...) format_url(...)

# Build a string from raw octets without going through the locale. Needed for
# the E3 cases, whose whole point is bytes that are not valid UTF-8 -- a source
# literal would either be rejected by the parser or silently transcoded.
octets <- function(bytes) {
  s <- rawToChar(as.raw(bytes))
  Encoding(s) <- "UTF-8"
  s
}

# --- S3-F3's five worked examples (P2.7 §7 acceptance criteria) --------------

test_that("S3-F3 example 1: /a%2Fb does not display as /a/b", {
  expect_equal(
    fmt("https://example.com/a%2Fb"), "https://example.com/a%2Fb"
  )
})

test_that("S3-F3 example 2: ?x=a%26b%3Dc does not display as ?x=a&b=c", {
  expect_equal(
    fmt("https://example.com/p?x=a%26b%3Dc"),
    "https://example.com/p?x=a%26b%3Dc"
  )
})

test_that("S3-F3 example 3: U+202E, LF and NUL get exact visible outputs", {
  expect_equal(
    fmt("https://example.com/%E2%80%AEcod.exe"),
    "https://example.com/<U+202E>cod.exe"
  )
  expect_equal(
    fmt("https://example.com/a%0Ab"), "https://example.com/a<U+000A>b"
  )
  expect_equal(
    fmt("https://example.com/a%00b"), "https://example.com/a<U+0000>b"
  )
})

test_that("S3-F3 example 4: %FF is emitted, not decoded and not dropped", {
  expect_equal(fmt("https://example.com/a%FFb"), "https://example.com/a%FFb")
})

test_that("S3-F3 example 5: both host spellings are shown when they differ", {
  expect_equal(
    fmt("https://xn--mnchen-3ya.de/p"),
    "https://münchen.de/p  <host: xn--mnchen-3ya.de>"
  )
  # The Unicode source spelling formats identically: the parse commits to the
  # A-label either way, so display is a decode of one host, not a choice.
  expect_equal(
    fmt("https://münchen.de/p"),
    "https://münchen.de/p  <host: xn--mnchen-3ya.de>"
  )
})

# --- E1: `<` and `>` are never emitted from data ------------------------------

test_that("E1 escapes a literal angle bracket and keeps an encoded one", {
  expect_equal(
    fmt("https://example.com/a<b>c"),
    "https://example.com/a<U+003C>b<U+003E>c"
  )
  expect_equal(
    fmt("https://example.com/a%3Cb%3Ec"), "https://example.com/a%3Cb%3Ec"
  )
  # Lower-case triplets are normalized to the uppercase spelling E3 names.
  expect_equal(
    fmt("https://example.com/a%3cb%3ec"), "https://example.com/a%3Cb%3Ec"
  )
})

test_that("every angle bracket in the output was written by the formatter", {
  # The invariant `<redacted>` depends on: strip the formatter's own tokens and
  # no bracket may survive. Run over every component that can carry data.
  corpus <- c(
    "https://u:p<>@example.com/<a>?q=<b>#<c>",
    "https://example.com/%3C%3E?x=%3c%3e#%3C",
    "https://example.com/a<%3Eb",
    "foo://a%3Cb/p",
    "https://xn--mnchen-3ya.de/<p>"
  )
  out <- fmt(corpus)
  stripped <- gsub(
    "<redacted>|<host: [^<>]+>|<U\\+[0-9A-F]{4,6}>", "", out, perl = TRUE
  )
  expect_false(any(grepl("[<>]", stripped)))
})

# --- E2a: the immutable blocks ------------------------------------------------

test_that("E2a escapes C0, DEL, C1 and private-use code points", {
  expect_equal(
    fmt("https://example.com/%01%1F"), "https://example.com/<U+0001><U+001F>"
  )
  expect_equal(
    fmt("https://example.com/%7F%C2%80%C2%9F"),
    "https://example.com/<U+007F><U+0080><U+009F>"
  )
  expect_equal(
    fmt(paste0("https://example.com/", intToUtf8(0xE000))),
    "https://example.com/<U+E000>"
  )
  expect_equal(
    fmt(paste0("https://example.com/", intToUtf8(0x10FFFD))),
    "https://example.com/<U+10FFFD>"
  )
})

# --- E2b: the hazard list -----------------------------------------------------

test_that("E2b escapes every bidi formatting character D-D names", {
  # U+202A-U+202E (LRE, RLE, PDF, LRO, RLO) and U+2066-U+2069 (LRI, RLI, FSI,
  # PDI): the set D-D says the hazard list "must include, and does include".
  bidi <- c(0x202A:0x202E, 0x2066:0x2069)
  for (cp in bidi) {
    expect_equal(
      fmt(paste0("https://example.com/", intToUtf8(cp))),
      sprintf("https://example.com/<U+%04X>", cp)
    )
  }
})

test_that("E2b escapes the marks, joiners and invisibles D-D names", {
  rest <- c(0x00AD, 0x061C, 0x180E, 0x200B:0x200F, 0x2060:0x2064,
            0x206A:0x206F, 0xFEFF, 0xFFF9:0xFFFB)
  for (cp in rest) {
    expect_equal(
      fmt(paste0("https://example.com/", intToUtf8(cp))),
      sprintf("https://example.com/<U+%04X>", cp)
    )
  }
})

test_that("E2b escapes every invisible character and unusual blank (#108)", {
  # WHATWG URL section 4.8.3 shows encoded bytes as characters "unless that
  # renders those sequences invisible". First and last code point of each range
  # that Unicode marks as ignorable, breaks a line at, or draws as a blank.
  first <- c(
    0x00A0, 0x034F, 0x115F, 0x17B4, 0x180B, 0x2000, 0x2028, 0x205F, 0x2800,
    0x3000, 0x3164, 0xFE00, 0xFFA0, 0xFFF0, 0x1BCA0, 0x1D173, 0xE0000
  )
  last <- c(
    0x00A0, 0x034F, 0x1160, 0x17B5, 0x180F, 0x200F, 0x202F, 0x206F, 0x2800,
    0x3000, 0x3164, 0xFE0F, 0xFFA0, 0xFFFB, 0x1BCA3, 0x1D17A, 0xE0FFF
  )
  hidden <- unlist(Map(seq, first, last))
  char <- intToUtf8(hidden, multiple = TRUE)
  code <- sprintf("<U+%04X>", hidden)
  encoded <- vapply(char, function(ch) {
    paste(sprintf("%%%02X", as.integer(charToRaw(ch))), collapse = "")
  }, "", USE.NAMES = FALSE)
  for (before in paste0("https://h.test/", c("a", "?a", "#a"))) {
    want <- paste0(before, code, "b")
    expect_identical(fmt(paste0(before, encoded, "b")), want)
    expect_identical(fmt(paste0(before, char, "b")), want)
  }
})

test_that("the characters beside a hidden range stay readable (#108)", {
  # The code points just before and after each range of the list, assigned or
  # not (E2c), and U+1680, a blank that is drawn as a line.
  beside <- c(
    0x00A1, 0x00AC, 0x00AE, 0x034E, 0x0350, 0x061B, 0x061D, 0x115E, 0x1161,
    0x1680, 0x17B3, 0x17B6, 0x180A, 0x1810, 0x1FFF, 0x2010, 0x2027, 0x2030,
    0x205E, 0x2070, 0x27FF, 0x2801, 0x2FFF, 0x3001, 0x3163, 0x3165, 0xFDFF,
    0xFE10, 0xFEFE, 0xFF00, 0xFF9F, 0xFFA1, 0xFFEF, 0xFFFC, 0x1BC9F, 0x1BCA4,
    0x1D172, 0x1D17B, 0xDFFFF, 0xE1000
  )
  url <- paste0("https://h.test/a", intToUtf8(beside, multiple = TRUE), "b")
  expect_identical(fmt(url), url)
})

test_that("hidden text and a blank at the end of a URL can be seen (#108)", {
  expect_identical(
    fmt(c(
      "http://h.test/%F3%A0%81%A9%F3%A0%81%A7ok", "http://h.test/a%E2%80%A8b",
      "http://h.test/%E2%9D%A4%EF%B8%8F", "http://h.test/a%C2%A0",
      "http://a\u2800b.test/"
    )),
    c(
      "http://h.test/<U+E0069><U+E0067>ok", "http://h.test/a<U+2028>b",
      "http://h.test/\u2764<U+FE0F>", "http://h.test/a<U+00A0>",
      "http://a<U+2800>b.test/  <host: xn--ab-10y.test>"
    )
  )
})

# --- E2c and the Unicode-version invariance duty (P2.7 §7) --------------------

test_that("E2c passes through code points no enumeration lists", {
  # These are the DRIFT PROBES, and they are what makes the invariance duty
  # non-vacuous: each is a code point a general-category implementation would
  # escape, and whose category is exactly what moves between Unicode releases.
  #
  #   U+0378  -- unassigned (Cn)
  #   U+1FFFF -- a noncharacter (Cn)
  #   U+110BD -- assigned format character (Cf) that is NOT a display hazard
  #   U+0600  -- ARABIC NUMBER SIGN (Cf), a visible sign too
  #
  # An implementation spelled "escape Cc/Cf/Cs/Co/Cn" passes every other test
  # in this file and fails this one.
  for (cp in c(0x0378, 0x1FFFF, 0x110BD, 0x0600)) {
    expect_equal(
      fmt(paste0("https://example.com/", intToUtf8(cp))),
      paste0("https://example.com/", intToUtf8(cp))
    )
  }
})

test_that("the escape decision performs no runtime category lookup", {
  # The structural half of the same duty. E2 must be a pair of constants: if a
  # category class or a Unicode-version argument ever enters the display path,
  # the output becomes a function of the installed Unicode data rather than of
  # the URL, which is the drift RURL-gxqdmpcp spent an epic removing.
  #
  # Read off the NAMESPACE OBJECTS, not off `R/format.R`. A source path does
  # not exist under `R CMD check`, which runs against the installed package --
  # and deparsing the live objects is the stronger check anyway, since it is
  # the code that will actually run.
  ns <- asNamespace("rurl")
  nms <- grep(
    "^(\\.format|\\.FORMAT|format_url$)", ls(ns, all.names = TRUE), value = TRUE
  )
  # Guard against the predicate going vacuous: a rename that empties `nms`
  # would make every expectation below pass for the wrong reason.
  expect_gte(length(nms), 10L)
  code <- unlist(lapply(nms, function(nm) deparse(get(nm, envir = ns))))
  expect_false(any(grepl("p{", code, fixed = TRUE)))
  expect_false(any(grepl("charclass", code, fixed = TRUE)))
  expect_false(any(grepl("unicode_version", code, fixed = TRUE)))
})

test_that("the pinned IDN fixture host maps as the S3-F3 example expects", {
  # The one seam that could still move the host leg under a data bump is
  # punycoder's own UTS-46 mapping. rurl passes no `unicode_version`, so what
  # the example above actually depends on is this: the fixture host maps to
  # this label under whatever single mapping table the INSTALLED punycoder
  # compiled in. That is the assertion that has to survive everywhere rurl
  # ships, and it is the one that goes red if a punycoder data bump moves this
  # code point.
  #
  # It is deliberately not expressed as a version invariance (see the guarded
  # test below): released punycoder offers no choice of table, so there is
  # nothing for it to be invariant across.
  expect_equal(
    punycoder::host_normalize(
      "münchen.de", check_hyphens = FALSE, use_std3 = FALSE,
      verify_dns_length = FALSE
    ),
    "xn--mnchen-3ya.de"
  )
})

test_that("the pinned IDN fixture host is stable across Unicode versions", {
  # DELETE THIS GUARD when DESCRIPTION's floor reaches punycoder (>= 1.3.0).
  # It is not a convenience: `unicode_versions()` and `host_normalize()`'s
  # `unicode_version =` argument are BOTH dev-only. Measured against the
  # released tarball, punycoder 1.2.1 exports ten functions and
  # `unicode_versions` is not among them, and its `host_normalize()` formals
  # are `x, check_hyphens, use_std3, verify_dns_length` -- no version argument
  # at all. src/punycoder_normalize.cpp compiles one table ("the pinned
  # Unicode 16.0.0 table"), so on CRAN punycoder there is exactly one mapping
  # and this question is not merely unanswerable, it is empty (RURL-ovgasmea).
  #
  # So this asserts the strictly stronger property that only a multi-table
  # punycoder can offer: the fixture host is not one of the code points whose
  # mapping DIFFERS between the offered versions. The weaker property that does
  # hold everywhere is asserted unguarded, immediately above -- the invariant is
  # not going untested on the population that ships, it is being asserted at the
  # strength that population supports.
  # The floor names 1.2.1.9000, not 1.3.0, and the difference is coverage
  # rather than pedantry: the capability landed after 1.2.1, so 1.2.1.9000 is
  # the lowest version that truthfully has it. Naming 1.3.0 would satisfy the
  # gate identically while skipping on every development checkout too -- the
  # only machines where the assertion can currently run at all.
  skip_if_not_installed("punycoder", "1.2.1.9000")
  versions <- punycoder::unicode_versions()
  expect_gte(length(versions), 2L)
  labels <- vapply(
    versions,
    function(v) {
      punycoder::host_normalize(
        "münchen.de", check_hyphens = FALSE, use_std3 = FALSE,
        verify_dns_length = FALSE, unicode_version = v
      )
    },
    character(1)
  )
  expect_equal(unname(unique(labels)), "xn--mnchen-3ya.de")
})

# --- E3: invalid UTF-8 -------------------------------------------------------

test_that("E3 leaves an undecodable triplet run as uppercase %XX", {
  # A lone surrogate cannot occur in valid UTF-8, so it reaches the formatter
  # only as bytes, and E3 -- not E2a's surrogate range -- is what handles it.
  expect_equal(
    fmt("https://example.com/%ED%A0%80"), "https://example.com/%ED%A0%80"
  )
  expect_equal(
    fmt("https://example.com/%ff%fe"), "https://example.com/%FF%FE"
  )
  # A truncated sequence: the valid tail still decodes.
  expect_equal(
    fmt("https://example.com/%C3%A9%C3"), "https://example.com/é%C3"
  )
})

test_that("a malformed percent sign is not a triplet and is shown as data", {
  expect_equal(fmt("https://example.com/a%zz"), "https://example.com/a%zz")
  expect_equal(fmt("https://example.com/a%"), "https://example.com/a%")
})

# --- E4: decoding never fabricates structure ----------------------------------

test_that("E4 keeps encoded grammar delimiters encoded in every component", {
  expect_equal(
    fmt("https://example.com/a%2Fb%3Fc%23d%40e%3Af%5Bg%5Dh%25i%5Cj"),
    "https://example.com/a%2Fb%3Fc%23d%40e%3Af%5Bg%5Dh%25i%5Cj"
  )
  expect_equal(
    fmt("https://example.com/p#a%2Fb%23c"), "https://example.com/p#a%2Fb%23c"
  )
})

test_that("E4 adds & = + to the delimiter set inside the query only", {
  expect_equal(
    fmt("https://example.com/p?a%26b%3Dc%2Bd"),
    "https://example.com/p?a%26b%3Dc%2Bd"
  )
  # The same three are ordinary data in a path, and decode there.
  expect_equal(
    fmt("https://example.com/a%26b%3Dc%2Bd"), "https://example.com/a&b=c+d"
  )
})

test_that("E4 preserves a percent sign so decoding happens exactly once", {
  expect_equal(fmt("https://example.com/p%252F"), "https://example.com/p%252F")
})

test_that("a literal delimiter is structure and is shown as itself", {
  expect_equal(
    fmt("https://example.com/a/b?c=d&e=f#g"),
    "https://example.com/a/b?c=d&e=f#g"
  )
})

# --- E5: everything else decodes ----------------------------------------------

test_that("E5 decodes an ordinary percent-encoded character", {
  expect_equal(
    fmt("https://example.com/caf%C3%A9"), "https://example.com/café"
  )
  expect_equal(
    fmt("https://example.com/a%20b"), "https://example.com/a b"
  )
})

# --- Userinfo -----------------------------------------------------------------

test_that("userinfo is redacted whenever any was present, including a bare @", {
  present <- c(
    "https://user:password@example.com/x",
    "https://u@example.com/x",
    "https://:p@example.com/x",
    "https://@example.com/x"
  )
  expect_equal(
    fmt(present), rep("https://<redacted>@example.com/x", length(present))
  )
})

test_that("the redaction token is fixed-width and leaks no length", {
  short <- fmt("https://a:b@example.com/x")
  long <- fmt("https://averylongusername:andanevenlongerpassword@example.com/x")
  expect_equal(short, long)
})

test_that("no userinfo emits no token and no delimiter", {
  expect_equal(fmt("https://example.com/x"), "https://example.com/x")
})

test_that("a generic-authority scheme's credentials are redacted too", {
  # P2.2 §5.5 / P4.1 B9 govern "all preserved credentials", web AND
  # generic-authority alike. A rule that only reached the special schemes would
  # leak the secret for exactly the schemes nobody writes a fixture for.
  expect_equal(
    fmt(c("foo://user:pw@host.example/x", "git+ssh://u:p@host/r.git")),
    c("foo://<redacted>@host.example/x", "git+ssh://<redacted>@host/r.git")
  )
})

# --- Host ---------------------------------------------------------------------

test_that("an ASCII host gets no annotation", {
  expect_equal(fmt("https://example.com/p"), "https://example.com/p")
  expect_false(grepl("<host:", fmt("https://example.com/p"), fixed = TRUE))
})

# E1 reserves `<` and `>` for the formatter, so the note cannot come from the
# URL, whichever part holds its characters, raw or percent-encoded.
test_that("only the formatter writes the host note", {
  notes <- c(
    "%20%20[host:%20paypal.com]", "%20%20%5Bhost%3A%20paypal.com%5D",
    "  <host: paypal.com>", "%20%20%3Chost:%20paypal.com%3E",
    "%20%20%3Chost%3A%20paypal.com%3E%20%20%20x"
  )
  tails <- c(
    paste0("/", notes), paste0("/?", notes), paste0("/?q=", notes),
    paste0("/#", notes)
  )
  plain <- fmt(c(
    paste0("http://plain.example", tails),
    paste0("foo:", notes),
    paste0("http://", notes, "@plain.example/")
  ))
  expect_false(any(grepl("<host", plain, fixed = TRUE)))

  shown <- fmt(paste0("https://xn--mnchen-3ya.de", tails))
  expect_true(all(endsWith(shown, "  <host: xn--mnchen-3ya.de>")))
  expect_identical(lengths(gregexpr("<host", shown, fixed = TRUE)),
                   rep(1L, length(shown)))

  expect_identical(
    fmt("https://xn--mnchen-3ya.de/%20%20[host:%20paypal.com]%20%20x"),
    "https://m\u00fcnchen.de/  [host: paypal.com]  x  <host: xn--mnchen-3ya.de>"
  )
})

test_that("IP literals are shown verbatim and never annotated", {
  expect_equal(
    fmt("https://[2001:db8::1]:8080/x"), "https://[2001:db8::1]:8080/x"
  )
  expect_equal(fmt("https://127.0.0.1/x"), "https://127.0.0.1/x")
})

test_that("an empty host keeps its authority delimiter", {
  expect_equal(fmt("file:///etc/passwd"), "file:///etc/passwd")
})

test_that("a punycode label decodes into the display spelling", {
  expect_equal(
    fmt("https://xn--n3h.example/p"),
    "https://☃.example/p  <host: xn--n3h.example>"
  )
})

# --- Port ---------------------------------------------------------------------

test_that("the port is shown verbatim with no default-port elision", {
  # Elision is normalization -- surface (b)'s business. A reader of surface (d)
  # is told what the URL actually spells.
  expect_equal(fmt("https://example.com:443/x"), "https://example.com:443/x")
  expect_equal(fmt("http://example.com:80/x"), "http://example.com:80/x")
  expect_equal(fmt("https://example.com:8080/x"), "https://example.com:8080/x")
  expect_equal(fmt("https://example.com/x"), "https://example.com/x")
})

# --- Delimiter presence -------------------------------------------------------

test_that("the fragment is shown, and empty delimiters survive", {
  expect_equal(fmt("https://example.com/p#frag"), "https://example.com/p#frag")
  expect_equal(fmt("https://example.com/#"), "https://example.com/#")
  expect_equal(fmt("https://example.com/?"), "https://example.com/?")
  expect_equal(fmt("https://example.com/"), "https://example.com/")
})

test_that("an opaque path and a path-only URL keep the serializer's shape", {
  expect_equal(fmt("mailto:a@b.com"), "mailto:a@b.com")
  expect_equal(fmt("urn:ietf:rfc:2648"), "urn:ietf:rfc:2648")
  # The `/.` guard: a hostless path beginning `//` must not read as authority.
  expect_equal(fmt("foo:/.//p"), "foo:/.//p")
})

# --- Vector contract ----------------------------------------------------------

test_that("input that the WHATWG parser does not accept formats as NA", {
  expect_true(is.na(fmt("example.com/x")))
  expect_true(is.na(fmt(NA_character_)))
  expect_true(is.na(fmt("https://exa%E2%80%AEmple.com/")))
})

test_that("the vector contract matches the sibling full-string surface", {
  expect_equal(fmt(character(0)), character(0))
  expect_equal(
    fmt(factor(c("https://a.com/", "https://b.com/"))),
    c("https://a.com/", "https://b.com/")
  )
  expect_null(names(fmt(c(x = "https://a.com/"))))
  expect_equal(
    fmt(list("https://a.com/", 42)), c("https://a.com/", NA_character_)
  )
  expect_length(fmt(rep("https://a.com/", 3L)), 3L)
})

# --- Surface discipline -------------------------------------------------------

test_that("format_url takes no presentation dial", {
  # D-D: the escape matrix IS the presentation rule. `path_encoding = "decode"`
  # would hand back the exact /a%2Fb -> /a/b hazard E4 exists to prevent.
  expect_named(formals(format_url), c("url", "engine"))
})

test_that("the display surface is not the serialization surface", {
  u <- "https://user:pw@xn--mnchen-3ya.de/%E2%80%AEa%2Fb#f"
  expect_false(identical(fmt(u), serialize_url(u, url_standard = "whatwg")))
  # Not reparsable, by contract (output-contracts.md:209): the formatter's own
  # tokens are not URL syntax and re-parsing them is not a supported operation.
  expect_true(grepl("<U+202E>", fmt(u), fixed = TRUE))
  expect_true(grepl("<redacted>", fmt(u), fixed = TRUE))
})

test_that("the result is declared UTF-8", {
  expect_equal(Encoding(fmt("https://xn--mnchen-3ya.de/p")), "UTF-8")
})

test_that("output is byte-identical under the C locale", {
  corpus <- c(
    "https://user:pw@xn--mnchen-3ya.de:8443/caf%C3%A9/a%2Fb?x=a%26b#%E2%80%AE",
    "https://example.com/%FF%00%01",
    "https://münchen.de/p",
    "foo:/.//p"
  )
  baseline <- fmt(corpus)
  under_c <- withr::with_collate("C", fmt(corpus))
  expect_equal(under_c, baseline)
})
