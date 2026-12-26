# Tests for the WHATWG / UTS-46 alternative full-stop mapping vertical slice
# (RURL-odsmwsxu, epic RURL-moselrwp). UTS-46 domain-to-ASCII maps three
# alternative full-stop code points to ASCII "." before a host is split into
# labels: U+3002 (ideographic), U+FF0E (fullwidth), U+FF61 (halfwidth
# ideographic). rurl hands the raw string to the web parser, which does not
# apply
# UTS-46, so under url_standard = "whatwg" rurl maps these to "." in the
# HOST pre-parse (RURL-mkbfseqs narrowed it from the whole
# authority). That lets a Unicode-dot host coerce through the IPv4
# parser (an SSRF-relevant loopback/metadata obfuscation) and normalizes IDN
# separators. RFC 3986 has no UTS-46 mapping, so rfc3986 keeps the bytes
# literal. The default (and NULL) is whatwg (ADR 0020).

U3002 <- "。" # ideographic full stop
UFF0E <- "．" # fullwidth full stop
UFF61 <- "｡" # halfwidth ideographic full stop

# --- whatwg maps the separator and coerces the IPv4 host ---------------------

test_that("whatwg maps U+3002 in an IPv4 host and coerces to dotted-quad", {
  u <- paste0("http://127", U3002, "0", U3002, "0", U3002, "1/")
  expect_identical(get_clean_url(u, url_standard = "whatwg"),
                   "http://127.0.0.1/")
  expect_identical(get_host(u, url_standard = "whatwg"), "127.0.0.1")
})

test_that("whatwg maps U+FF0E in an IPv4 host and coerces to dotted-quad", {
  u <- paste0("http://127", UFF0E, "0", UFF0E, "0", UFF0E, "1/")
  expect_identical(get_clean_url(u, url_standard = "whatwg"),
                   "http://127.0.0.1/")
})

test_that("whatwg maps U+FF61 in an IPv4 host and coerces to dotted-quad", {
  u <- paste0("http://127", UFF61, "0", UFF61, "0", UFF61, "1/")
  expect_identical(get_clean_url(u, url_standard = "whatwg"),
                   "http://127.0.0.1/")
})

test_that("whatwg maps the separator in an IDN name host", {
  # The separator maps to ASCII "." in the ASCII host the host parser
  # records, which the default host_encoding = "keep" returns (RUL-034); the
  # "unicode" display form keeps the U-label with the mapped separator.
  u <- paste0("https://例え", U3002, "jp/path")
  expect_identical(get_host(u, url_standard = "whatwg"), "xn--r8jz45g.jp")
  expect_identical(
    get_host(u, url_standard = "whatwg", host_encoding = "unicode"), "例え.jp"
  )
})

# --- host-only scope: path/query/fragment must NOT be mapped -----------------

test_that("a full-stop variant in the path is left untouched", {
  u <- paste0("http://example.com/文書", U3002, "pdf")
  cu <- get_clean_url(u, url_standard = "whatwg")
  # The path retains the literal ideographic full stop (mapping is host-only).
  expect_true(grepl(paste0("文書", U3002, "pdf"), cu, fixed = TRUE))
})

test_that("a full-stop variant in the query is not mapped to a dot", {
  u <- paste0("http://example.com/a?x=1", U3002, "2")
  q <- safe_parse_urls(u, url_standard = "whatwg")$query
  # The query byte is percent-encoded (UTF-8 of U+3002), never turned into ".".
  expect_false(grepl(".", q, fixed = TRUE))
})

# --- rfc3986 keeps the literal separators -------------------------------------

test_that("rfc3986 never maps the Unicode separators (no UTS-46 mapping)", {
  # A raw U+3002 is not RFC 3986 syntax (sections 2, 2.5, 3.2.2): the row is
  # a parse error rather than a mapped IPv4 host (RUL-030, owner ruling
  # 2026-10-12, RURL-pntbujzc). Its percent-encoded form stays a reg-name.
  u <- paste0("http://127", U3002, "0", U3002, "0", U3002, "1/")
  expect_identical(get_clean_url(u, url_standard = "rfc3986"), NA_character_)
  expect_identical(get_parse_status(u, url_standard = "rfc3986"), "error")
  enc <- "http://127%E3%80%820%E3%80%820%E3%80%821/"
  expect_false(get_host(enc, url_standard = "rfc3986") == "127.0.0.1")
})

test_that("no selector maps the separators as whatwg does (ADR 0020)", {
  u <- paste0("http://127", U3002, "0", U3002, "0", U3002, "1/")
  expect_identical(get_host(u), "127.0.0.1")
  expect_identical(get_host(u, url_standard = NULL),
                   get_host(u, url_standard = "whatwg"))
})

# --- no-op + vectorization ---------------------------------------------------

test_that("a separator-free URL is unchanged under whatwg", {
  u <- "http://Example.com/a/b?q=1#f"
  expect_identical(get_clean_url(u, url_standard = "whatwg"),
                   get_clean_url(u, url_standard = "rfc3986"))
})

test_that("mapping is vectorized and per-row", {
  us <- c(
    paste0("http://127", U3002, "0", U3002, "0", U3002, "1/"), # mapped
    "http://clean.com/",                                        # untouched
    paste0("http://169", UFF0E, "254", UFF0E, "169", UFF0E, "254/") # mapped
  )
  hosts <- get_host(us, url_standard = "whatwg")
  expect_identical(hosts, c("127.0.0.1", "clean.com", "169.254.169.254"))
})

# --- host-only scope: IPv6 literals and userinfo are not domains -------------
# RURL-mkbfseqs. The WHATWG host parser sends a host that starts with "[" to the
# IPv6 parser, which has no UTS-46 step and fails on any code point other than
# an ASCII hex digit, ":" or "." (IPv6-invalid-code-point,
# IPv4-in-IPv6-invalid-code-point). Userinfo never reaches domain to ASCII
# either: it is percent-encoded with the userinfo percent-encode set.

test_that("whatwg rejects a full-stop variant inside an IPv6 literal", {
  us <- c(
    paste0("http://[::ffff:127", U3002, "0", U3002, "0", U3002, "1]/"),
    paste0("http://[::1", UFF0E, "2.3.4]/"),
    paste0("http://[::1.2", UFF61, "3.4]/")
  )
  expect_identical(get_parse_status(us, url_standard = "whatwg"),
                   rep("error", 3L))
  expect_identical(get_host(us, url_standard = "whatwg"),
                   rep(NA_character_, 3L))
})

test_that("an IPv6 literal with a full-stop variant fails under every arm", {
  # rfc3986 and whatwg (also NULL, ADR 0020) reject it.
  u <- paste0("http://[::ffff:127", U3002, "0", U3002, "0", U3002, "1]/")
  for (std in list(NULL, "rfc3986", "whatwg")) {
    expect_identical(get_parse_status(u, url_standard = std), "error")
  }
})

test_that("whatwg percent-encodes a full-stop variant in userinfo", {
  u <- paste0("http://a", U3002, "b:p", UFF0E, "w@example.com/")
  expect_identical(get_user(u, url_standard = "whatwg"), "a%E3%80%82b")
  expect_identical(get_password(u, url_standard = "whatwg"), "p%EF%BC%8Ew")
  expect_identical(get_host(u, url_standard = "whatwg"), "example.com")
})

test_that("whatwg still maps the host after userinfo", {
  u <- paste0("http://u", U3002, "x@127", U3002, "0", U3002, "0", U3002, "1/")
  expect_identical(get_host(u, url_standard = "whatwg"), "127.0.0.1")
  expect_identical(get_user(u, url_standard = "whatwg"), "u%E3%80%82x")
})

test_that("a line terminator in userinfo does not unsplit the host", {
  # ICU `.` stops at U+000C; the split must still find the last "@", so the
  # host is mapped here and the parse status agrees with it.
  u <- paste0("http://a\fb@ex", UFF0E, "com/")
  expect_identical(get_host(u, url_standard = "whatwg"), "ex.com")
  expect_identical(get_parse_status(u, url_standard = "whatwg"), "ok")
})

# --- percent-encoded full stops reach domain to ASCII (RURL-esztpdhx) --------
# The host parser percent-decodes the host before domain to ASCII (host
# parsing, steps 4-5), so an encoded variant full stop is mapped to "." like a
# raw one, wherever it stands. A trailing one leaves an empty last label, which
# WHATWG keeps: `http://example.com%E3%80%82/` has host `example.com.`.

test_that("whatwg maps an encoded full-stop variant between labels", {
  us <- c(
    "http://example%E3%80%82com/",
    "http://example%EF%BC%8Ecom/",
    "http://example%EF%BD%A1com/"
  )
  expect_identical(get_host(us, url_standard = "whatwg"),
                   rep("example.com", 3L))
  expect_identical(get_parse_status(us, url_standard = "whatwg"),
                   rep("ok", 3L))
})

test_that("whatwg maps a raw trailing full-stop variant to a trailing dot", {
  us <- paste0("http://example.com", c(U3002, UFF0E, UFF61), "/")
  expect_identical(get_host(us, url_standard = "whatwg"),
                   rep("example.com.", 3L))
  expect_identical(get_parse_status(us, url_standard = "whatwg"),
                   rep("ok", 3L))
})

test_that("whatwg maps an encoded trailing full-stop variant to a dot", {
  us <- c(
    "http://example.com%E3%80%82/",
    "http://example.com%EF%BC%8E/",
    "http://example.com%EF%BD%A1/"
  )
  expect_identical(get_host(us, url_standard = "whatwg"),
                   rep("example.com.", 3L))
  expect_identical(get_clean_url(us, url_standard = "whatwg"),
                   rep("http://example.com./", 3L))
  expect_identical(get_parse_status(us, url_standard = "whatwg"),
                   rep("ok", 3L))
})

test_that("an encoded full-stop variant parses like its raw spelling", {
  raw <- paste0("http://", c("example.com", "example"), U3002,
                c("/", "com/"))
  enc <- c("http://example.com%E3%80%82/", "http://example%E3%80%82com/")
  cols <- c("host", "domain", "tld", "parse_status", "clean_url")
  expect_identical(safe_parse_urls(enc, url_standard = "whatwg")[, cols],
                   safe_parse_urls(raw, url_standard = "whatwg")[, cols])
})

test_that("an encoded full stop matches its raw twin on the file route", {
  enc <- "file://example.com%E3%80%82/p"
  cols <- c("host", "domain", "tld", "parse_status", "clean_url")
  expect_identical(
    safe_parse_urls(enc, url_standard = "whatwg")[, cols],
    safe_parse_urls(paste0("file://example.com", U3002, "/p"),
                    url_standard = "whatwg")[, cols]
  )
  expect_identical(get_host(enc, url_standard = "whatwg"), "example.com.")
  expect_identical(get_parse_status(enc, url_standard = "whatwg"), "ok")
})

test_that("an encoded full stop matches its raw twin under each encoding", {
  enc <- c("http://b%C3%BCcher.example%E3%80%82/",
           "http://b%C3%BCcher%EF%BC%8Ede/")
  raw <- c(paste0("http://bücher.example", U3002, "/"),
           paste0("http://bücher", UFF0E, "de/"))
  cols <- c("host", "domain", "tld", "parse_status", "clean_url")
  parse <- function(x, he) {
    safe_parse_urls(x, url_standard = "whatwg", host_encoding = he)[, cols]
  }
  for (he in c("idna", "unicode")) {
    expect_identical(parse(enc, he), parse(raw, he), info = he)
  }
})

test_that("an encoded full stop matches its raw twin under www stripping", {
  enc <- c("http://www%E3%80%82example.com/",
           "http://www.example.com%EF%BD%A1/")
  raw <- c(paste0("http://www", U3002, "example.com/"),
           paste0("http://www.example.com", UFF61, "/"))
  cols <- c("host", "domain", "tld", "parse_status", "clean_url")
  parse <- function(x) {
    safe_parse_urls(x, url_standard = "whatwg", www_handling = "strip")[, cols]
  }
  expect_identical(parse(enc), parse(raw))
})

test_that("whatwg reads an IPv4 host with an encoded trailing full stop", {
  u <- "http://127%E3%80%820%E3%80%820%E3%80%821%E3%80%82/"
  expect_identical(get_host(u, url_standard = "whatwg"), "127.0.0.1")
})

# --- a full stop variant makes the host non-ASCII (#84) ----------------------
#
# WHATWG URL section 3.3, domain parser: only a domain that is ASCII as given
# may fail ToASCII and pass. `a.xn--a` is one; the same host with U+3002,
# U+FF0E or U+FF61 is not, so an invalid `xn--` label fails it.

full_stops <- c("\u3002", "\uff0e", "\uff61", "%E3%80%82", "%ef%bc%8e")

test_that("an invalid xn-- label fails a host with a full stop variant", {
  invalid <- c(
    "a%sxn--a", "xn--0ug%scom", "a%sxn--a.example", "a.b%sxn--evil-",
    "xn--xn---epa%sa", # decodes to "xn--" and U+00E9 (UTS #46 criterion 4)
    "1a%sxn--4dbrk0ce" # the Bidi rule, which no label breaks alone
  )
  for (stop in full_stops) {
    host <- sub("%s", stop, invalid, fixed = TRUE)
    for (scheme in c("http", "https", "ws", "ftp", "file")) {
      url <- paste0(scheme, "://", host, "/x")
      expect_identical(
        serialize_url(url), rep(NA_character_, length(url)),
        info = paste(scheme, encodeString(stop))
      )
    }
    expect_identical(
      get_host(host, scheme_policy = "infer"), rep(NA_character_, length(host))
    )
    expect_identical(
      resolve_url(paste0("//", host, "/x"), "http://b.test/", output = "clean"),
      rep(NA_character_, length(host))
    )
  }
  # The same hosts written in ASCII parse.
  ascii <- sub("%s", ".", invalid, fixed = TRUE)
  expect_identical(get_host(paste0("http://", ascii, "/")), ascii)
})

test_that("a full stop variant beside valid labels is still a full stop", {
  valid <- c(
    "a%sb.example", "a%s", "a%s%sb", "xn--bcher-kva%sexample",
    "a%sxn--a_-wia", "1a%sa"
  )
  for (stop in full_stops) {
    host <- gsub("%s", stop, valid, fixed = TRUE)
    for (scheme in c("http", "file")) {
      expect_identical(
        serialize_url(paste0(scheme, "://", host, "/x")),
        paste0(scheme, "://", gsub("%s", ".", valid, fixed = TRUE), "/x"),
        info = paste(scheme, encodeString(stop))
      )
    }
  }
  # The domain parser verifies no DNS length (section 3.3).
  long <- strrep("a", 20000L)
  expect_identical(
    get_host(paste0("http://", long, "\u3002xn--bcher-kva/")),
    paste0(long, ".xn--bcher-kva")
  )
  # Under `rfc3986` the escaped variant is part of a reg-name, and no label is
  # decoded (RFC 3986 section 3.2.2).
  expect_identical(
    get_host("http://a%E3%80%82xn--a/", url_standard = "rfc3986"),
    "a%E3%80%82xn--a"
  )
})
