test_that("rurl_clear_caches resets memoization environments", {
  assign("k1", "v1", envir = rurl:::.rurl_cache$full_parse)
  assign("k2", "v2", envir = rurl:::.rurl_cache$puny_encode)
  assign("k3", "v3", envir = rurl:::.rurl_cache$puny_decode)

  old_envs <- list(
    full = rurl:::.rurl_cache$full_parse,
    puny_encode = rurl:::.rurl_cache$puny_encode,
    puny_decode = rurl:::.rurl_cache$puny_decode
  )

  rurl_clear_caches()

  expect_type(rurl:::.rurl_cache$full_parse, "environment")
  expect_type(rurl:::.rurl_cache$puny_encode, "environment")
  expect_type(rurl:::.rurl_cache$puny_decode, "environment")
  expect_false(identical(old_envs$full, rurl:::.rurl_cache$full_parse))
  expect_false(identical(old_envs$puny_encode, rurl:::.rurl_cache$puny_encode))
  expect_false(identical(old_envs$puny_decode, rurl:::.rurl_cache$puny_decode))
  expect_equal(ls(rurl:::.rurl_cache$full_parse), character(0))
  expect_equal(ls(rurl:::.rurl_cache$puny_encode), character(0))
  expect_equal(ls(rurl:::.rurl_cache$puny_decode), character(0))
})

test_that(".onLoad initializes the memoization caches and config", {
  assign("stale", TRUE, envir = rurl:::.rurl_cache$full_parse)
  assign("stale", TRUE, envir = rurl:::.rurl_cache$puny_encode)
  assign("stale", TRUE, envir = rurl:::.rurl_cache$puny_decode)

  ns <- asNamespace("rurl")
  was_locked <- bindingIsLocked(".rurl_cache", ns)
  if (was_locked) {
    unlockBinding(".rurl_cache", ns)
    withr::defer(lockBinding(".rurl_cache", ns), testthat::teardown_env())
  }

  withr::defer(rurl_cache_config(
    full_parse = TRUE, puny_encode = TRUE, puny_decode = TRUE,
    max_full_parse = .FULL_PARSE_MAX_DEFAULT
  ))
  rurl_cache_config(
    full_parse = FALSE, puny_encode = FALSE, puny_decode = FALSE,
    max_full_parse = 7
  )

  rurl:::.onLoad(NULL, "rurl")

  # Caches are reinitialized and empty
  expect_equal(ls(rurl:::.rurl_cache$full_parse), character(0))
  expect_equal(ls(rurl:::.rurl_cache$puny_encode), character(0))
  expect_equal(ls(rurl:::.rurl_cache$puny_decode), character(0))

  # A new session starts with every cache on, and a limit on the first.
  info <- rurl_cache_info()
  expect_equal(info$cache, c("full_parse", "puny_encode", "puny_decode"))
  expect_true(all(info$enabled))
  expect_identical(info$max_entries, c(100000, Inf, Inf))
})

# --- ASCII-safe cache keys (RURL-thwdukrr) -----------------------------------
#
# The caches are environments and the key is used as a variable name, so a
# non-ASCII key would force R to translate the name to the native encoding and
# emit "unable to translate ... to native encoding" under a non-UTF-8 LC_CTYPE.
# .cache_key_ascii() must therefore be total onto ASCII, injective, and derived
# from the declared encoding rather than the session locale.

test_that(".cache_key_ascii renders non-ASCII keys as pure ASCII", {
  hosts <- c("bücher.example", "中文.cn", "plain.example", "")
  keys <- rurl:::.cache_key_ascii(hosts)

  expect_type(keys, "character")
  expect_length(keys, length(hosts))
  expect_true(all(stringi::stri_enc_isascii(keys)))
  # ASCII-only inputs are unchanged by the escape.
  expect_identical(keys[3], "plain.example")
})

test_that(".cache_key_ascii is injective for distinct keys", {
  # Includes the adversarial pair: a literal backslash-u sequence must not
  # collide with the escape of the character it spells.
  inputs <- c(
    "bücher.example", "bucher.example", "bücher.example.",
    "a\\u00e9", "aé", "中文.cn", "中文.cn.",
    "x", "x\\", "x\\\\"
  )
  keys <- rurl:::.cache_key_ascii(inputs)
  # inputs 1 and 3 differ, 5 is the char, 4 is its literal spelling.
  expect_length(unique(keys), length(unique(inputs)))
  expect_false(keys[4] == keys[5])
  expect_true(all(stringi::stri_enc_isascii(keys)))
})

test_that(".cache_key_ascii keeps a leading byte-order mark (RURL-iiehsbfg)", {
  # stringi drops one U+FEFF at the start of a string as a byte-order mark, so
  # an unguarded escape maps "\ufeff" to "" (which exists() rejects) and
  # "\ufeffa.com" onto "a.com".
  inputs <- c("\ufeff", "\ufeffa.com", "a.com", "\ufeff\ufeffa.com", "")
  keys <- rurl:::.cache_key_ascii(inputs)
  # The base-R key (RURL-yyeohqah) escapes each non-ASCII octet, so the mark
  # is octets EF BB BF like any other code point.
  expect_identical(
    keys,
    c("\\xef\\xbb\\xbf", "\\xef\\xbb\\xbfa.com", "a.com",
      "\\xef\\xbb\\xbf\\xef\\xbb\\xbfa.com", "")
  )

  bad <- rawToChar(as.raw(c(0xef, 0xbb, 0xbf, 0x61, 0xff)))
  keys_bad <- rurl:::.cache_key_ascii(c(bad, "\ufeffa", "a"))
  expect_length(unique(keys_bad), 3L)
})

test_that("a BOM host is a cache key like any other (RURL-iiehsbfg)", {
  rurl_clear_caches()
  withr::defer(rurl_clear_caches())
  expect_no_error(rurl:::.normalize_and_punycode_vec("\ufeff"))
  rurl:::.cache_set("puny_encode", "a.com", "a.com")
  expect_identical(
    rurl:::.cache_get("puny_encode", "\ufeffa.com"),
    rurl:::.rurl_cache_sentinel
  )

  # The collision was visible: once the BOM host was cached, a plain host
  # came back with the BOM host's A-label. Each pair below caches two entries
  # that differ, so a key that dropped the mark would hand the second call
  # the first call's answer. The A-label pair: the encoder keeps the mark as a
  # code point, so the BOM host's A-label is not the plain host's.
  rurl_clear_caches()
  expect_identical(
    c(
      rurl:::.normalize_and_punycode_vec("\ufeffb\u00fccher.de"),
      rurl:::.normalize_and_punycode_vec("b\u00fccher.de")
    ),
    c("xn--bcher-kva10366b.de", "xn--bcher-kva.de")
  )
  # The parse cache, end to end: a URL led by U+FEFF has no scheme under
  # either standard (the WHATWG basic URL parser strips only C0 control or
  # space, and RFC 3986 section 3.1 needs an ALPHA first), so it fails, while
  # its plain twin parses. (A BOM inside the host no longer separates the
  # two: "whatwg" maps U+FEFF away by UTS-46, and "rfc3986" rejects it,
  # RUL-030.)
  for (std in c("whatwg", "rfc3986")) {
    rurl_clear_caches()
    first <- safe_parse_urls("\ufeffhttp://a.com/", url_standard = std)
    second <- safe_parse_urls("http://a.com/", url_standard = std)
    expect_identical(
      c(first$parse_status, second$parse_status), c("error", "ok"),
      info = std
    )
    expect_identical(second$host, "a.com", info = std)
  }
})

test_that(".cache_key_ascii depends on the declaration, not the locale", {
  utf8 <- "bücher.example"
  bytes <- rawToChar(charToRaw(utf8))
  expect_identical(Encoding(bytes), "unknown")
  # Undeclared UTF-8 bytes and the same string declared UTF-8 must agree: the
  # derivation reads the bytes as UTF-8 by declaration, never via the locale.
  expect_identical(
    rurl:::.cache_key_ascii(bytes),
    rurl:::.cache_key_ascii(utf8)
  )
  # A latin1-declared string is read through its declaration too.
  l1 <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
  Encoding(l1) <- "latin1"
  expect_true(stringi::stri_enc_isascii(rurl:::.cache_key_ascii(l1)))
  expect_identical(rurl:::.cache_key_ascii(l1), rurl:::.cache_key_ascii("café"))
})

test_that(".cache_key_ascii tolerates bytes that are not valid UTF-8", {
  bad1 <- rawToChar(as.raw(c(0x61, 0xff, 0x62)))
  bad2 <- rawToChar(as.raw(c(0x61, 0xfe, 0x62)))
  keys <- rurl:::.cache_key_ascii(c(bad1, bad2, "ok"))
  expect_true(all(stringi::stri_enc_isascii(keys)))
  expect_length(unique(keys), 3L)
})

test_that("caches store non-ASCII keys under ASCII environment names", {
  rurl_clear_caches()
  host <- "bücher.example"
  Encoding(host) <- "UTF-8"

  expect_silent(rurl:::.cache_set("puny_encode", host, "xn--bcher-kva.example"))
  names_seen <- ls(rurl:::.rurl_cache$puny_encode)
  expect_true(all(stringi::stri_enc_isascii(names_seen)))
  expect_silent(hit <- rurl:::.cache_get("puny_encode", host))
  expect_identical(hit, "xn--bcher-kva.example")

  # Undeclared bytes for the same host resolve to the same entry.
  same <- rawToChar(charToRaw(host))
  expect_identical(
    rurl:::.cache_get("puny_encode", same), "xn--bcher-kva.example"
  )

  # A different host is a miss, not a collision.
  expect_identical(
    rurl:::.cache_get("puny_encode", "bücher.example."),
    rurl:::.rurl_cache_sentinel
  )
  rurl_clear_caches()
})

test_that("batch cache accessors agree with the scalar path (non-ASCII)", {
  rurl_clear_caches()
  hosts <- c("bücher.example", "中文.cn", "plain.example")
  expect_silent(rurl:::.cache_set_many("puny_encode", hosts, as.list(1:3)))
  names_seen <- ls(rurl:::.rurl_cache$puny_encode)
  expect_true(all(stringi::stri_enc_isascii(names_seen)))
  expect_identical(
    rurl:::.cache_get_many("puny_encode", hosts),
    list(1L, 2L, 3L),
    ignore_attr = TRUE
  )
  expect_identical(rurl:::.cache_get("puny_encode", hosts[2]), 2L)
  rurl_clear_caches()
})

test_that("parsing a non-ASCII host warms the cache without warnings", {
  rurl_clear_caches()
  url <- "https://bücher.example/pfad?q=é"
  Encoding(url) <- "UTF-8"

  expect_no_warning(first <- safe_parse_url(url))
  entries <- rurl_cache_info()$entries
  expect_true(all(stringi::stri_enc_isascii(ls(rurl:::.rurl_cache$full_parse))))
  expect_gt(entries[1], 0)

  # Second identical parse is a cache HIT: no new entries, identical result.
  expect_no_warning(second <- safe_parse_url(url))
  expect_identical(second, first)
  expect_identical(rurl_cache_info()$entries, entries)
  rurl_clear_caches()
})
