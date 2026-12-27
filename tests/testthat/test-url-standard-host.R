# Host IPv4/reg-name model per selector (RURL-luwvkwhd, epic RURL-eqzkkohm;
# PRD §6.2, §5.1). rurl parses numeric hosts faithfully instead of
# hard-rejecting them (the default, and NULL, is whatwg; ADR 0020): RFC 3986
# keeps them as reg-names,
# WHATWG coerces valid numeric IPv4 forms (and rejects out-of-range / >4-part
# forms as fatal). Diagnostics fire in BOTH modes keyed to host shape ("facts
# not policy"). Diagnostic-token subsets follow the "emit every applicable fact"
# rule adopted for the two octal rows of §6.2 (a leading-zero octal part is at
# once octal, leading-zero, and non-decimal).

url_of <- function(host) paste0("http://", host, "/")

# --- get_host: coercion vs reg-name preservation ----------------------------

test_that("get_host keeps RFC reg-names and coerces WHATWG IPv4", {
  # DoD anchor.
  expect_identical(get_host(url_of("2130706433"), url_standard = "rfc3986"),
    "2130706433")
  expect_identical(get_host(url_of("2130706433"), url_standard = "whatwg"),
    "127.0.0.1")

  # Whole-host numeric forms coerce under WHATWG, stay literal under RFC.
  rfc_literal <- c("0x7f000001", "017700000001", "0177.0.0.1",
    "192.168.010.1", "192.168", "0")
  for (h in rfc_literal) {
    expect_identical(get_host(url_of(h), url_standard = "rfc3986"), h,
      info = h)
  }
  expect_identical(get_host(url_of("0x7f000001"), url_standard = "whatwg"),
    "127.0.0.1")
  expect_identical(get_host(url_of("017700000001"), url_standard = "whatwg"),
    "127.0.0.1")
  expect_identical(get_host(url_of("0177.0.0.1"), url_standard = "whatwg"),
    "127.0.0.1")
  expect_identical(get_host(url_of("192.168.010.1"), url_standard = "whatwg"),
    "192.168.8.1")
  expect_identical(get_host(url_of("0"), url_standard = "whatwg"), "0.0.0.0")
})

test_that("WHATWG accepts empty-hex zero IPv4 parts", {
  cases <- c(
    "https://0x.0x.0" = "0.0.0.0",
    "https://0x.0x.0x.0x" = "0.0.0.0"
  )

  for (u in names(cases)) {
    expected <- unname(cases[[u]])
    expect_identical(get_parse_status(u, url_standard = "whatwg"), "ok",
      info = u)
    expect_identical(get_host(u, url_standard = "whatwg"), expected,
      info = u)
    expect_identical(get_host_type(u, url_standard = "whatwg"), "ipv4",
      info = u)
    expect_identical(get_clean_url(u, url_standard = "whatwg"),
      paste0("https://", expected, "/"), info = u)
  }

  expect_identical(get_host("https://0x.0x.0", url_standard = "rfc3986"),
    "0x.0x.0")
  expect_identical(get_host_type("https://0x.0x.0",
    url_standard = "rfc3986"), "reg-name")
})

test_that("WHATWG host presentation applies UTS-46 ignored mappings", {
  u <- "https://a%C2%ADb/"

  # RUL-002: UTS-46 is part of the WHATWG host parser, not a feature of the
  # `idna` dial, so the DEFAULT presentation renders the mapped host too.
  expect_identical(get_host(u, url_standard = "whatwg"), "ab")
  expect_identical(
    get_host(u, url_standard = "whatwg", host_encoding = "unicode"), "ab"
  )
  expect_identical(
    get_host(u, url_standard = "whatwg", host_encoding = "idna"), "ab"
  )
  expect_identical(
    get_clean_url(u, url_standard = "whatwg", host_encoding = "idna"),
    "https://ab/"
  )

  # `rfc3986` keeps the name as written until an encoding is asked for, and
  # that maps it too (UTS #46 section 4). The default (and NULL) is whatwg.
  expect_identical(
    get_host(u, url_standard = "rfc3986", host_encoding = "idna"), "ab"
  )
  expect_identical(get_host(u, url_standard = "rfc3986"), "a%C2%ADb")
  expect_identical(get_host(u), "ab")
})

# RUL-002. WHATWG URL Standard, host parser: "domain to ASCII" is UTS-46
# ToASCII with Transitional_Processing false (CheckHyphens, UseSTD3ASCIIRules
# and VerifyDnsLength false), and the URL record stores that ASCII host;
# "domain to Unicode" is UTS-46 ToUnicode of it (UTS #46 section 4 Processing,
# 4.2 ToASCII, 4.3 ToUnicode). Under `url_standard = "whatwg"`
# `host_encoding = "unicode"` therefore renders ToUnicode(ToASCII(host)), and
# the default ("keep") returns ToASCII(host), the host as parsed (RUL-034,
# superseding RUL-002's keep clause): the mapping is the host parser's, not
# the `idna` dial's. The `rfc3986` arm rejects these raw non-ASCII hosts
# (RUL-030); the default (and NULL) is whatwg (ADR 0020).
test_that("WHATWG default and unicode presentations map the host", {
  # Two plain vectors, not one named vector: a `c(name = value)` tag is a
  # symbol, and under `LC_ALL=C` a non-ASCII symbol cannot be represented, so
  # the URLs would silently become `<U+00DC>` spellings.
  urls <- c(
    "https://B\u00dcCHER.example/p", # uppercase U-umlaut
    "https://\ufb01le.com/p",        # U+FB01 ligature
    "https://a\u200bb.com/p",        # U+200B ignored
    "https://\uff45xample.com/p"     # fullwidth e
  )
  mapped <- c("b\u00fccher.example", "file.com", "ab.com", "example.com")
  ascii <- c("xn--bcher-kva.example", "file.com", "ab.com", "example.com")

  expect_identical(get_host(urls, url_standard = "whatwg"), ascii)
  expect_identical(
    get_host(urls, url_standard = "whatwg", host_encoding = "unicode"), mapped
  )
  expect_identical(
    get_clean_url(urls, url_standard = "whatwg", host_encoding = "unicode"),
    paste0("https://", mapped, "/p")
  )
  expect_identical(
    safe_parse_urls(urls, profile = "whatwg")$host, ascii
  )

  # unicode(source) == unicode(idna(source)): the Unicode presentation of the
  # source spelling equals the Unicode presentation of its A-label spelling.
  idna <- get_host(urls, url_standard = "whatwg", host_encoding = "idna")
  expect_identical(
    get_host(paste0("https://", idna, "/p"), url_standard = "whatwg",
      host_encoding = "unicode"),
    get_host(urls, url_standard = "whatwg", host_encoding = "unicode")
  )
  expect_identical(
    get_host(paste0("https://", mapped, "/p"), url_standard = "whatwg",
      host_encoding = "unicode"),
    mapped
  )

  # The URL record stores the ASCII host, so the serializer and the key do not
  # move: source, mapped-Unicode and A-label spellings serialize and key alike.
  expect_identical(idna, c("xn--bcher-kva.example", "file.com", "ab.com",
    "example.com"))
  for (spelling in list(urls, paste0("https://", mapped, "/p"),
    paste0("https://", idna, "/p"))) {
    expect_identical(
      serialize_url(spelling, url_standard = "whatwg"),
      paste0("https://", idna, "/p")
    )
    expect_identical(
      as.character(get_url_key(spelling, url_key_policy("whatwg"))),
      as.character(get_url_key(urls, url_key_policy("whatwg")))
    )
  }

  # The default (and NULL) maps exactly as whatwg does (ADR 0020 D4).
  for (enc in c("keep", "unicode", "idna")) {
    expect_identical(
      get_host(urls, url_standard = NULL, host_encoding = enc),
      get_host(urls, url_standard = "whatwg", host_encoding = enc),
      info = enc
    )
  }
  # rfc3986 no longer parses these at all: every host is raw non-ASCII,
  # which reg-name does not admit (RFC 3986 sections 2, 2.5, 3.2.2; RUL-030,
  # owner ruling 2026-10-12, RURL-pntbujzc), so it does not map.
  for (enc in c("keep", "unicode", "idna")) {
    expect_identical(
      get_host(urls, url_standard = "rfc3986", host_encoding = enc),
      rep(NA_character_, 4L), info = enc
    )
  }
})

test_that("WHATWG default presentation keeps an ACE spelling as ACE", {
  # "keep" and `idna` return the mapped ASCII form, the host as parsed
  # (RUL-034); `unicode` decodes it. All three agree on the record.
  u <- "https://xn--bcher-kva.example/p"
  expect_identical(get_host(u, url_standard = "whatwg"),
    "xn--bcher-kva.example")
  expect_identical(
    get_host(u, url_standard = "whatwg", host_encoding = "unicode"),
    "b\u00fccher.example"
  )
  expect_identical(
    get_host(u, url_standard = "whatwg", host_encoding = "idna"),
    "xn--bcher-kva.example"
  )
  expect_identical(serialize_url(u, url_standard = "whatwg"), u)
})

# RURL-ofortppo (RUL-034). WHATWG URL Standard, host parser: "Let asciiDomain
# be the result of running domain to ASCII with domain and false" ... "Return
# asciiDomain." The parsed host is that ASCII domain, so `host_encoding =
# "keep"` ("leave the host as parsed") returns it whatever spelling the input
# used, as `"idna"` and the serializer do. Only `"unicode"`, the documented
# display form (ADR 0020 D5), renders the U-label.
test_that("WHATWG keep returns the ASCII host the host parser records", {
  expect_identical(
    get_host("http://bücher.de/", url_standard = "whatwg"),
    "xn--bcher-kva.de"
  )
  expect_identical(
    safe_parse_urls("http://b%C3%BCcher.de/", profile = "whatwg")$host,
    "xn--bcher-kva.de"
  )
  urls <- c(
    "http://bücher.de/",        # U-label
    "http://b%C3%BCcher.de/",        # percent-encoded U-label
    "http://xn--bcher-kva.de/",      # A-label (control)
    "http://BÜCHER.example/",   # uppercase U-label
    "http://bücher.de./",       # root dot
    "http://Example.COM/",           # ASCII (control)
    "http://127.0.0.1/",             # IPv4: ineligible, untouched
    "http://[::1]/",                 # IPv6: ineligible, untouched
    "http://xn--a.com/"              # domain to ASCII fails: source kept
  )
  ascii <- c(
    "xn--bcher-kva.de", "xn--bcher-kva.de", "xn--bcher-kva.de",
    "xn--bcher-kva.example", "xn--bcher-kva.de.", "example.com",
    "127.0.0.1", "[::1]", "xn--a.com"
  )
  keep <- get_host(urls, url_standard = "whatwg")
  expect_identical(keep, ascii)
  expect_identical(
    get_host(urls, url_standard = "whatwg", host_encoding = "idna"), keep
  )
  expect_identical(safe_parse_urls(urls, url_standard = "whatwg")$host, keep)
  # The host the serializer writes is the same host.
  expect_identical(
    serialize_url(urls, url_standard = "whatwg"),
    paste0("http://", ascii, "/")
  )
  # clean_url carries it too (ADR 0017 D2 row 7 licenses Unicode only under
  # "unicode").
  expect_identical(
    get_clean_url(urls, url_standard = "whatwg"),
    paste0("http://", ascii, "/")
  )
  # get_domain() and get_tld() follow the host on the same row.
  expect_identical(
    get_domain(urls[1:3], url_standard = "whatwg"),
    rep("xn--bcher-kva.de", 3L)
  )
  rec <- safe_parse_urls(urls[1:3], url_standard = "whatwg")
  expect_identical(rec$domain, rep("xn--bcher-kva.de", 3L))
  expect_identical(rec$tld, rep("de", 3L))
  expect_identical(rec$domain_unicode, rep("bücher.de", 3L))
  # NA and a hostless input stay NA.
  expect_identical(
    get_host(c(NA_character_, "http://"), url_standard = "whatwg"),
    c(NA_character_, NA_character_)
  )
  # "unicode" is still the display form.
  expect_identical(
    get_host(urls[1:3], url_standard = "whatwg", host_encoding = "unicode"),
    rep("bücher.de", 3L)
  )
})

test_that("WHATWG IDNA presentation applies UTS-46 compatibility mappings", {
  urls <- c(
    "https://①.com/",
    "https://ﬃ.com/",
    "https://Ａ.com/",
    paste0(
      "https://loC",
      "\U0001D400\U0001D40B\U0001D407\U0001D428\U0001D42C\U0001D42D",
      "/"
    )
  )
  expected <- c(
    "1.com",
    "ffi.com",
    "a.com",
    "localhost"
  )

  for (i in seq_along(urls)) {
    expect_identical(
      get_host(urls[i], url_standard = "whatwg", host_encoding = "idna"),
      expected[i],
      info = urls[i]
    )
  }

  expect_identical(
    get_clean_url(
      paste0(
        "https://loC",
        "\U0001D400\U0001D40B\U0001D407\U0001D428\U0001D42C\U0001D42D",
        "/"
      ),
      url_standard = "whatwg",
      host_encoding = "idna"
    ),
    "https://localhost/"
  )
})

test_that("WHATWG rejects UTS-46 join controls that cannot normalize", {
  urls <- c("https://\u200D.com/", "https://\u200C.com/")

  expect_identical(
    get_parse_status(urls, url_standard = "whatwg"),
    c("error", "error")
  )
  expect_true(all(is.na(get_host(urls, url_standard = "whatwg"))))
})

test_that("RFC IDNA presentation decodes only what reads back", {
  # The raw spellings are parse errors under rfc3986: reg-name admits no raw
  # non-ASCII (RFC 3986 sections 2, 2.5, 3.2.2; RUL-030, owner ruling
  # 2026-10-12, RURL-pntbujzc). `idna` keeps the A-label as written. `unicode`
  # decodes a valid one. These two decode to code points that UTS #46 maps, so
  # the decoded name is another host (`1.com`, `ffi.com`), and they stay (#83).
  raw <- c("https://①.com/", "https://ﬃ.com/")
  expect_identical(
    get_host(raw, url_standard = "rfc3986", host_encoding = "idna"),
    c(NA_character_, NA_character_)
  )
  ace <- c("https://xn--orh.com/", "https://xn--lm6c.com/")
  expect_identical(
    get_host(ace, url_standard = "rfc3986", host_encoding = "idna"),
    c("xn--orh.com", "xn--lm6c.com")
  )
  expect_identical(
    get_host(ace, url_standard = "rfc3986", host_encoding = "unicode"),
    c("xn--orh.com", "xn--lm6c.com")
  )
  expect_identical(
    get_host("https://xn--bcher-kva.com/", url_standard = "rfc3986",
             host_encoding = "unicode"),
    "bücher.com"
  )
})

test_that("a canonical dotted-quad is IPv4 in both modes", {
  expect_identical(get_host(url_of("127.0.0.1"), url_standard = "rfc3986"),
    "127.0.0.1")
  expect_identical(get_host(url_of("127.0.0.1"), url_standard = "whatwg"),
    "127.0.0.1")
  expect_identical(get_host_type(url_of("127.0.0.1"), url_standard = "rfc3986"),
    "ipv4")
  expect_identical(get_host_type(url_of("127.0.0.1"), url_standard = "whatwg"),
    "ipv4")
})

test_that("out-of-range and over-arity are RFC reg-names but WHATWG-fatal", {
  # 256.1.1.1: RFC reg-name + ipv4-out-of-range; WHATWG fatal.
  expect_identical(get_host(url_of("256.1.1.1"), url_standard = "rfc3986"),
    "256.1.1.1")
  expect_true(is.na(get_host(url_of("256.1.1.1"), url_standard = "whatwg")))
  expect_identical(
    get_parse_status(url_of("256.1.1.1"), url_standard = "whatwg"), "error"
  )

  # >4 numeric parts: RFC reg-name, WHATWG fatal.
  expect_identical(get_host(url_of("1.2.3.4.5"), url_standard = "rfc3986"),
    "1.2.3.4.5")
  expect_true(is.na(get_host(url_of("1.2.3.4.5"), url_standard = "whatwg")))
})

# --- host_type ---------------------------------------------------------------

test_that("host_type is an (host, url_standard) function", {
  numeric_hosts <- c("2130706433", "0x7f000001", "017700000001", "0177.0.0.1",
    "192.168.010.1", "192.168", "0")
  for (h in numeric_hosts) {
    expect_identical(get_host_type(url_of(h), url_standard = "rfc3986"),
      "reg-name", info = h)
    expect_identical(get_host_type(url_of(h), url_standard = "whatwg"),
      "ipv4", info = h)
  }

  # Ordinary registrable domain, IPv6 literal, and no-host cases.
  expect_identical(get_host_type(url_of("example.com"),
    url_standard = "rfc3986"), "domain")
  expect_identical(get_host_type("http://[::1]/", url_standard = "whatwg"),
    "ipv6")

  # WHATWG-fatal numeric host has no host_type (it did not parse).
  expect_true(
    is.na(get_host_type(url_of("256.1.1.1"), url_standard = "whatwg"))
  )
  # RFC keeps it as a reg-name.
  expect_identical(get_host_type(url_of("256.1.1.1"),
    url_standard = "rfc3986"), "reg-name")
})

test_that("WHATWG serializes embedded-IPv4 IPv6 literals", {
  cases <- c(
    "http://[::127.0.0.1]/" = "[::7f00:1]",
    "http://[::ffff:127.0.0.1]/" = "[::ffff:7f00:1]",
    "http://[0:0:0:0:0:0:0:1]/" = "[::1]"
  )

  for (u in names(cases)) {
    expected_host <- unname(cases[[u]])
    expect_identical(get_host(u, url_standard = "whatwg"), expected_host,
      info = u)
    expect_identical(get_clean_url(u, url_standard = "whatwg"),
      paste0("http://", expected_host, "/"), info = u)
    expect_identical(get_host_type(u, url_standard = "whatwg"), "ipv6",
      info = u)
  }
})

test_that("WHATWG serializes an IPv6 literal that ends in `::`", {
  # RURL-sqmhtldq. strsplit() dropped the empty side after a trailing "::", so
  # the serializer gave up and returned the literal as written. The URL
  # Standard compresses only a run of two or more 0 pieces, so a single
  # trailing zero piece is written out.
  cases <- c(
    "http://[1:2:3:4:5:6:7::]/" = "[1:2:3:4:5:6:7:0]",
    "foo://[2001:DB8::]/" = "[2001:db8::]",
    "foo://[1:0::]/" = "[1::]",
    "foo://[0::]/" = "[::]"
  )
  for (u in names(cases)) {
    expect_identical(
      get_host(u, url_standard = "whatwg", scheme_acceptance = "general"),
      unname(cases[[u]]),
      info = u
    )
  }
  expect_identical(
    get_host("http://[1:2:3:4:5:6:7::]/", url_standard = "whatwg"),
    "[1:2:3:4:5:6:7:0]"
  )
  # rfc3986 never runs the WHATWG serializer, and does not move. The default
  # (and NULL) is whatwg (ADR 0020).
  expect_identical(
    get_host("http://[1:2:3:4:5:6:7::]/", url_standard = "rfc3986"),
    "[1:2:3:4:5:6:7::]"
  )
  expect_identical(get_host("http://[1:2:3:4:5:6:7::]/"), "[1:2:3:4:5:6:7:0]")
  expect_identical(
    get_host("http://[1:2:3:4:5:6:7::]/"),
    get_host("http://[1:2:3:4:5:6:7::]/", url_standard = NULL)
  )
  # The serialized URL and the match key follow the host.
  expect_identical(
    serialize_url("http://[1:2:3:4:5:6:7::]/a", url_standard = "whatwg"),
    "http://[1:2:3:4:5:6:7:0]/a"
  )
  expect_identical(
    get_url_key("http://[1:2:3:4:5:6:7::]/a"),
    get_url_key("http://[1:2:3:4:5:6:7:0]/a")
  )
})

test_that("the WHATWG IPv6 serializer returns an invalid literal as written", {
  # An empty field from a stray ":" or a second "::" must fail, not be repaired
  # into a valid-looking literal; the host model rejects these upstream.
  bad <- c(
    "[1::2::]", "[1:::]", "[:::]", "[1:2:3:4:5:6:7:8::]",
    "[1:2:3:4:5:6:7:8:]", "[1::2:]", "[:1::2]"
  )
  expect_identical(rurl:::.serialize_whatwg_ipv6_hosts_vec(bad), bad)
})

test_that("RFC 3986 keeps embedded-IPv4 IPv6 literal spelling", {
  for (u in c("http://[::127.0.0.1]/", "http://[::ffff:127.0.0.1]/")) {
    original_host <- sub("^http://(\\[[^]]+\\])/$", "\\1", u)
    expect_identical(get_host(u, url_standard = "rfc3986"), original_host,
      info = u)
    expect_identical(get_clean_url(u, url_standard = "rfc3986"), u,
      info = u)
  }
})

# --- Diagnostics: fire in BOTH modes keyed to shape -------------------------

test_that("get_url_diagnostics matches the shape table in both modes", {
  expected <- list(
    "2130706433"    = c("ipv4-number-form", "ipv4-non-dotted"),
    "0x7f000001"    = c("ipv4-number-form", "ipv4-non-decimal"),
    "017700000001"  = c("ipv4-number-form", "ipv4-non-decimal", "ipv4-octal",
      "ipv4-leading-zero"),
    "0177.0.0.1"    = c("ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero"),
    "192.168.010.1" = c("ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero"),
    "192.168"       = "ipv4-short-form",
    "0"             = c("ipv4-number-form", "ipv4-non-dotted")
  )
  # These hosts parse under both standards, so their diagnostics are identical
  # in RFC and WHATWG mode (facts keyed to shape, not coercion outcome).
  for (h in names(expected)) {
    for (std in c("rfc3986", "whatwg")) {
      expect_setequal(
        get_url_diagnostics(url_of(h), url_standard = std), expected[[h]]
      )
    }
  }
})

test_that("out-of-range fires under RFC, suppressed by WHATWG-fatal", {
  expect_setequal(
    get_url_diagnostics(url_of("256.1.1.1"), url_standard = "rfc3986"),
    "ipv4-out-of-range"
  )
  # WHATWG: fatal parse => error row => no diagnostics.
  expect_identical(
    get_url_diagnostics(url_of("256.1.1.1"), url_standard = "whatwg"),
    character(0)
  )
})

test_that("clean hosts and unparseable input carry no host diagnostics", {
  expect_identical(
    get_url_diagnostics(url_of("example.com"), url_standard = "whatwg"),
    character(0)
  )
  expect_identical(
    get_url_diagnostics(url_of("127.0.0.1"), url_standard = "rfc3986"),
    character(0)
  )
  expect_identical(
    get_url_diagnostics("not a url", url_standard = "rfc3986"), character(0)
  )
})

# --- AC #9: Stage-A cache is keyed on url_standard --------------------------

test_that("switching url_standard does not return a stale cached host", {
  rurl_clear_caches()
  u <- url_of("2130706433")
  # Parse under each standard, interleaved, to force cache reuse attempts.
  expect_identical(get_host(u, url_standard = "rfc3986"), "2130706433")
  expect_identical(get_host(u, url_standard = "whatwg"), "127.0.0.1")
  expect_identical(get_host(u, url_standard = "rfc3986"), "2130706433")
  expect_identical(get_host(u), "127.0.0.1") # the default is whatwg
  expect_identical(get_host(u, url_standard = "whatwg"), "127.0.0.1")
})

# --- the default reads numeric hosts as whatwg (ADR 0020 D4) ----------------

test_that("without a selector numeric hosts read as whatwg", {
  # The frozen NULL profile's hard reject is retired: the default (and NULL)
  # coerces the valid numeric forms and fails the WHATWG-fatal ones.
  ok <- c("2130706433" = "127.0.0.1", "0x7f000001" = "127.0.0.1",
          "192.168.010.1" = "192.168.8.1")
  for (h in names(ok)) {
    expect_identical(get_host(url_of(h)), unname(ok[[h]]), info = h)
    expect_identical(get_parse_status(url_of(h)), "ok", info = h)
    expect_identical(get_host(url_of(h), url_standard = NULL),
                     unname(ok[[h]]), info = h)
  }
  for (h in c("256.1.1.1", "1.2.3.4.5")) {
    expect_true(is.na(get_host(url_of(h))), info = h)
    expect_identical(get_parse_status(url_of(h)), "error", info = h)
  }
  expect_identical(get_host(url_of("127.0.0.1")), "127.0.0.1")
})

# --- RURL-crrgaiel: `pct-encoded` in a reg-name is unrestricted -------------

# RFC 3986 S3.2.2: `reg-name = *( unreserved / pct-encoded / sub-delims )` with
# `pct-encoded = "%" HEXDIG HEXDIG`. The production restricts WHICH LITERAL
# bytes a reg-name may hold; it places no restriction whatever on what a
# well-formed triplet DECODES to. S2.2 is the point of the escape: a reserved
# octet is percent-encoded precisely so it can be carried as DATA rather than as
# a delimiter. So `ho%2Fst` is a valid reg-name whose second-to-last character
# is a slash-as-data, and S6.2.2.2 forbids decoding it (only `unreserved` may be
# decoded), which `host_pct = "keep"` already renders correctly.
#
# rurl used to judge the DECODED octet against the literal set, so `%2F`, `%25`,
# `%40` and the C0 range rejected "whichever way they were written". That is the
# WHATWG host parser's rule -- decode first, then check forbidden host code
# points -- not RFC 3986's, and it scored 48 of the sweep's grammar-valid
# rejections.
test_that("rfc3986 admits any well-formed host triplet, kept encoded", {
  hosts <- c(
    sprintf("%%%02X", 0:31),                      # the C0 controls
    "%20", "%23", "%25", "%2F", "%3A", "%3C", "%3E", "%3F", "%40",
    "%5B", "%5C", "%5D"
  )
  urls <- paste0("http://ho", hosts, "st/")

  # The PARSE succeeds -- that is the conformance fact, read off the identity
  # record rather than off `parse_status`, which is a projection that also folds
  # in the L3 PSL annotation (R/verdicts.R).
  r <- rurl:::.fsss_record_vec(urls, "rfc3986", NULL)
  expect_identical(r$ok, rep(TRUE, length(urls)))
  # Kept ENCODED -- never decoded, since S6.2.2.2 permits decoding `unreserved`
  # only.
  expect_identical(r$host, paste0("ho", hosts, "st"))
  # Surface (b) round-trips the source spelling.
  expect_identical(
    serialize_url(urls, url_standard = "rfc3986", form = "source"),
    paste0("http://ho", hosts, "st/")
  )

  # `parse_status` is whatever a structurally IDENTICAL host with a literal
  # character in place of the triplet reports -- i.e. the percent-encoding is
  # not itself the reason for the verdict. `ho...st` is a single label, so every
  # one of these is the ordinary no-TLD annotation.
  expect_identical(
    get_parse_status(urls, url_standard = "rfc3986"),
    rep(get_parse_status("http://hoXst/", url_standard = "rfc3986"),
      length(urls))
  )

  # The two S6.2.2 normalizations are applied by the SERIALIZER under
  # `form = "normalized"`, never during the parse -- the same parse/normalize
  # line RURL-epoinamh drew for the empty path. So the identity record keeps the
  # source spelling and only `normalized` uppercases the hex (S6.2.2.1) and
  # decodes an `unreserved` triplet (S6.2.2.2), while a non-unreserved octet
  # stays encoded in BOTH forms.
  mixed <- c("http://ho%2fst/", "http://ho%6fst/", "http://ho%00st/")
  expect_identical(
    rurl:::.fsss_record_vec(mixed, "rfc3986", NULL)$host,
    c("ho%2fst", "ho%6fst", "ho%00st")
  )
  expect_identical(
    serialize_url(mixed, url_standard = "rfc3986", form = "source"), mixed
  )
  expect_identical(
    serialize_url(mixed, url_standard = "rfc3986", form = "normalized"),
    c("http://ho%2Fst/", "http://hoost/", "http://ho%00st/")
  )
  # S6.2.2.1 has a SECOND sentence -- the host is case-insensitive and
  # normalizes to lowercase -- so an `unreserved` triplet decoding to uppercase
  # normalizes twice: "%41" -> "A" -> "a". Both still leave `source` untouched.
  expect_identical(
    serialize_url("http://ho%41st/", url_standard = "rfc3986", form = "source"),
    "http://ho%41st/"
  )
  expect_identical(
    serialize_url("http://ho%41st/", url_standard = "rfc3986",
      form = "normalized"),
    "http://hoast/"
  )

  # High bytes are `pct-encoded` too, on the schemes the sweep exercised.
  hi <- c("ftp://example.com%80/", "ftp://example.com%A0/",
          "https://example.com%80/", "https://example.com%A0/")
  expect_identical(rurl:::.fsss_record_vec(hi, "rfc3986", NULL)$ok,
    rep(TRUE, 4L))
  expect_identical(
    rurl:::.fsss_record_vec(hi, "rfc3986", NULL)$host,
    c("example.com%80", "example.com%A0", "example.com%80", "example.com%A0")
  )
  expect_identical(
    get_parse_status(hi, url_standard = "rfc3986"),
    rep(get_parse_status("https://example.comX/", url_standard = "rfc3986"), 4L)
  )

  # A malformed "%" is still a PARSE ERROR -- widening which octets a triplet
  # may denote did not stop requiring `"%" HEXDIG HEXDIG`.
  bad <- c("http://ho%st/", "http://ho%0st/", "http://ho%zzst/", "http://ho%/")
  expect_identical(get_parse_status(bad, url_standard = "rfc3986"),
    rep("error", length(bad)))
})

test_that("whatwg (the default) keeps rejecting host triplets it always did", {
  # WHATWG's forbidden host code points are judged on the DECODED host, so these
  # must keep failing there, and under the default (ADR 0020).
  urls <- paste0("http://ho", c("%00", "%1F", "%2F", "%25", "%40"), "st/")
  expect_identical(get_parse_status(urls, url_standard = "whatwg"),
    rep("error", length(urls)))
  expect_identical(get_parse_status(urls), rep("error", length(urls)))

  # A percent-encoded reg-name is not DNS-eligible, so the PSL annotation
  # declines it rather than guessing (`.psl_annotation_host_vec()`).
  expect_true(all(is.na(
    get_domain(paste0("http://ho", c("%00", "%2F"), "st/"),
      url_standard = "rfc3986")
  )))
})

# --- host_encoding = "unicode" preserves the label structure ----------------
# RURL-eikgtrqf. `unicode` is a RENDERING knob over a host identity, so it may
# change a label's SPELLING (A-label -> U-label) but never how many labels the
# host has. The decode seam used to rejoin `strsplit(host, ".", fixed = TRUE)`,
# which drops trailing empty labels (ADR 0005 documents that base-R gap), so a
# root-dot FQDN silently lost its root label and converged on the non-FQDN host
# that P3.2 (KJ-O1..O8) holds DISTINCT. The WHATWG host parser does not strip a
# root dot either, so `unicode` was also the only rendering diverging from the
# standard it sits under.

test_that("host_encoding = 'unicode' keeps a trailing root-dot label", {
  for (std in list(NULL, "whatwg", "rfc3986")) {
    expect_identical(
      unname(get_host("https://example.com./",
        url_standard = std, host_encoding = "unicode")),
      "example.com.",
      info = paste("url_standard =", if (is.null(std)) "NULL" else std)
    )
  }

  # The A-label still decodes; only the label COUNT is preserved.
  expect_identical(
    unname(get_host("https://xn--mnchen-3ya.de./", host_encoding = "unicode")),
    "münchen.de."
  )

  # And the distinction survives to the presentation surface.
  expect_false(identical(
    unname(get_host("https://example.com./", host_encoding = "unicode")),
    unname(get_host("https://example.com/", host_encoding = "unicode"))
  ))
})

test_that("the unicode decode seam is label-count preserving", {
  # Both implementations, since the scalar seam is a separate code path
  # (test doubles) that the parity oracle compares against the vector one.
  hosts <- c("example.com.", "a..b", "a..", ".", "..", "xn--p1ai.")
  expected <- c("example.com.", "a..b", "a..", ".", "..", "рф.")
  expect_identical(rurl:::.punycode_to_unicode_vec(hosts), expected)
  expect_identical(
    vapply(hosts, rurl:::.punycode_to_unicode, character(1), USE.NAMES = FALSE),
    expected
  )
})

# --- A host of only U+FEFF (RURL-iiehsbfg) -----------------------------------
#
# UTS #46 maps U+FEFF to nothing, so WHATWG domain to ASCII leaves an empty
# host and fails: the row is a parse failure, never an error for the whole
# call. The raw form used to lose the mark in the backslash rewrite (stringi
# drops a leading U+FEFF), so "http://\ufeff/p" read "p" as its host.

test_that("whatwg fails a U+FEFF host as one row", {
  expect_identical(
    unname(get_host(c("http://a.com/", "http://%EF%BB%BF/"),
      url_standard = "whatwg"
    )),
    c("a.com", NA)
  )
  raw <- c(
    "http://\ufeff/p", "http://\ufeff", "http:\ufeff/p", "http:\\\\\ufeff\\p"
  )
  for (u in raw) {
    expect_null(safe_parse_url(u, url_standard = "whatwg"), info = u)
  }
  # The mark maps to nothing inside a longer label.
  expect_identical(
    unname(get_host(c("http://\ufeffa.com/p", "http://a\ufeff.com/p"),
      url_standard = "whatwg"
    )),
    c("a.com", "a.com")
  )
})

# --- A stray "%" in a WHATWG file: host (RURL-zkirywwb) ----------------------
#
# The host parser percent-decodes the host, and a "%" not followed by two hex
# digits survives that decode as a literal "%", a forbidden domain code point,
# so the host fails (WHATWG URL Standard, host parsing). The `file:` host
# decodes in `.whatwg_file_normalize_host()`, apart from the http path.

test_that("whatwg fails a file: host that keeps a stray percent", {
  ok <- c("file://a%41/p", "file://a%C2%ADb/p", "file://localhost/p",
    "file://loc%61lhost/p")
  expect_identical(get_parse_status(ok, url_standard = "whatwg"),
    rep("ok", length(ok)))
  expect_identical(unname(get_host(ok, url_standard = "whatwg")),
    c("aa", "ab", NA, NA))

  bad <- c("file://a%/p", "file://a%4/p", "file://a%zz/p", "file://a%2541/p",
    "http://a%41%/p")
  expect_identical(get_parse_status(bad, url_standard = "whatwg"),
    rep("error", length(bad)))

  # A stray "%" next to a valid triplet decodes to "aA%", not "aA".
  stray <- c("file://a%41%/p", "file://%41%/p", "file://%%41/p",
    "file:/\\a%41%/../\\\\")
  expect_identical(get_parse_status(stray, url_standard = "whatwg"),
    rep("error", length(stray)))
  for (u in stray) {
    expect_null(safe_parse_url(u, url_standard = "whatwg"), info = u)
  }
})

# --- A file: host that maps to a forbidden code point (#72) ------------------
#
# The host parser asks for forbidden domain code points after domain-to-ASCII
# (WHATWG URL Standard section 3.5), and the mapping turns U+FF1A into ":".
# Hex digits around that ":" looked like an address to the host model.

test_that("whatwg fails a file: host that maps to a forbidden code point", {
  bad <- c(
    "file://a\uff1ab/x", "file://a%EF%BC%9Ab/x", "file://C\uff1a/x",
    "file://\uff1a/x", "file://\uff11\uff1a/x", "file://g\uff1ah/x",
    "file://a\uff0fb/x", "file://a\uff05/x"
  )
  expect_true(all(is.na(serialize_url(bad))))
  expect_identical(get_parse_status(bad), rep("error", length(bad)))
  expect_true(all(is.na(get_url_key(bad, url_key_policy("whatwg")))))
  expect_identical(
    resolve_url("//\uff1a/x", "file://base.test/a"),
    NA_character_
  )

  ok <- c("file://\uff41b/x", "file://a\u3002b/x", "file://C:/x",
    "file://\uff4cocalhost/x")
  expect_identical(
    serialize_url(ok),
    c("file://ab/x", "file://a.b/x", "file:///C:/x", "file:///x")
  )
})
