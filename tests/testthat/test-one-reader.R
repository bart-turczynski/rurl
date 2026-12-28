skip_on_cran()

# One reader: only the router and the parser that owns a row read the URL's
# authority, path or scheme from its text (#44). What the parsed columns cannot
# say, they record: the `source_*` columns, `scheme_inferred`, and the port's
# spelling and the empty parts in `parse_state`. The one exception asks why a
# row failed, and is named below.
#
# The serializers, the key and the presence accessors used to split the text a
# second time under rules of their own, and the two readings disagreed (#43).

or_urls <- c(
  "HTTP://U:p@%45xample.COM:080/a/../%7e?q#", "http://h/", "http://h?",
  "http://@h:/x#f", "http://u:@h/", "https://[64:FF9B::192.0.2.33]:443/p",
  "file://H/p?", "foo://u:p:x@H:080/p#", "foo:/p", "mailto:a@b.c", "//h/p",
  "h.com:80/p", "h.com/p", "a/b", "http://h:99999/"
)

# Every surface that used to read the text, on one URL.
or_answers <- function(url) {
  keys <- lapply(c("whatwg", "rfc3986"), function(standard) {
    lapply(c("exact", "http_https"), function(equality) {
      get_url_key(url, url_key_policy(standard, scheme_equality = equality))
    })
  })
  both <- lapply(c("whatwg", "rfc3986"), function(standard) {
    list(
      serialize_url(url, url_standard = standard),
      serialize_url(url, url_standard = standard, form = "normalized"),
      get_query(url, url_standard = standard),
      get_fragment(url, url_standard = standard),
      get_userinfo(url, url_standard = standard),
      get_port(url, url_standard = standard),
      safe_parse_urls(url, url_standard = standard)[-1L]
    )
  })
  joined <- url_inner_join(
    data.frame(url = url), data.frame(row = seq_along(or_urls), url = or_urls),
    by = "url"
  )
  list(keys, both, joined$row)
}

test_that("no surface reads the text behind the parser's back", {
  # A parse that is handed another URL than the caller's: an answer can follow
  # the parsed URL only if nothing looked at the caller's text.
  parse <- ._parse_stage_a_vec
  told <- new.env()
  for (url in or_urls) {
    rurl_clear_caches()
    want <- or_answers(url)
    rurl_clear_caches()
    told$url <- url
    local_mocked_bindings(._parse_stage_a_vec = function(urls, opts) {
      urls[urls == "http://decoy.test/d?e#f"] <- told$url
      parse(urls, opts)
    })
    expect_identical(
      or_answers("http://decoy.test/d?e#f"), want, label = url
    )
  }
  rurl_clear_caches()
})

test_that("only parsers and the resolver call the functions that read text", {
  # `all.names()` sees a function handed to vapply() as well as one called.
  # `.resolve_operands()` and `.resolve_raw_vec()`, both of `resolve_url()`,
  # are readers by their job: a reference is no URL yet.
  allowed <- list(
    .route_text = ".route_urls",
    .strip_whatwg_control_chars_vec = c(
      ".route_text", ".resolve_raw_vec", ".resolve_operands"
    ),
    .rewrite_whatwg_backslashes_vec = ".route_text",
    .rewrite_bare_backslashes_vec = ".route_text",
    .at_behind_host_backslash = c(
      ".rewrite_whatwg_backslashes_vec", ".rewrite_bare_backslashes_vec"
    ),
    .map_whatwg_domain_separators_vec = ".route_text",
    .apply_browser_fixup_vec = ".route_text",
    .classify_input_host_vec = ".route_urls",
    .host_port_shape_vec = c(".rewrite_bare_backslashes_vec", ".route_scheme"),
    .encode_userinfo_charset_vec = ".route_input",
    .scheme_prefix = c(
      ".rewrite_bare_backslashes_vec", ".route_scheme", ".general_parse_vec"
    ),
    .scheme_prefix_len = c(
      ".scheme_prefix", ".parse_opaque_urls_vec",
      ".rfc3986_generic_uri_ok_walk", ".rfc3986_uri_reference_ok"
    ),
    .split_authority = c(".general_authority", ".parse_rfc_file_url_one"),
    .split_query_fragment_vec = c(
      ".general_parse_vec", ".parse_opaque_urls_vec",
      ".parse_rfc_file_urls_vec", ".parse_whatwg_file_urls_vec",
      ".rfc3986_generic_uri_ok_walk", ".split_after_scheme"
    ),
    .route_urls = ".read_components",
    # get_mailto_recipients() keeps no Stage A row; it asks for the table.
    .read_components = c("._parse_stage_a_vec", "get_mailto_recipients"),
    # A failed row is parsed again with one thing changed, to say why it failed.
    ._parse_stage_a_vec = c("._stage_a_rows_cached", ".failed_row_diagnostics")
  )
  ns <- asNamespace("rurl")
  functions <- Filter(
    function(name) is.function(get(name, envir = ns)), ls(ns, all.names = TRUE)
  )
  used <- lapply(functions, function(name) {
    all.names(body(get(name, envir = ns)))
  })
  for (reader in names(allowed)) {
    expect_true(reader %in% functions, label = reader)
    callers <- functions[vapply(used, function(u) reader %in% u, logical(1))]
    expect_setequal(callers, allowed[[reader]])
  }
})

test_that("only they hold a pattern for the front of a URL", {
  # A second reader needs a pattern for a scheme, or for where an authority
  # ends. A new name in this list is a new reader.
  ns <- asNamespace("rurl")
  front <- "a-zA-Z0-9[+]|A-Za-z0-9[+]|\\[\\^[^]]*/[^]]*\\]"
  holds <- Filter(function(name) {
    f <- get(name, envir = ns)
    is.function(f) && any(grepl(front, deparse(body(f))))
  }, ls(ns, all.names = TRUE))
  expect_setequal(holds, c(
    # The router and its rewrites.
    ".route_scheme", ".host_port_shape_vec", ".classify_input_host_vec",
    ".rfc3986_unweb_shape",
    ".rewrite_whatwg_backslashes_vec", ".map_whatwg_domain_separators_vec",
    ".encode_userinfo_charset_vec", ".at_behind_host_backslash",
    # The parsers and the RFC 3986 grammar.
    ".parse_whatwg_file_urls_vec", ".rfc3986_uri_reference_ok",
    # The resolver.
    ".split_uri_ref", ".split_after_scheme", ".merge_ref_path",
    # The clean URL, which `.without_scheme()` cuts, is no input.
    ".without_scheme",
    # Text inside a component that has been read: it hides a login there and
    # decides nothing about the URL (R/inner-login.R).
    ".inner_login_pattern",
    # The one exception: what a failed row would be with another port, to say
    # that the port is why it failed (RUL-036).
    ".port_overflow_twin", ".port_zeroed"
  ))
})

# --- What the parsers record -------------------------------------------------

or_record <- function(url, standard) {
  .fsss_record_vec(url, standard)[c(
    "ok", "source_scheme", "userinfo", "host", "source_port", "query_kind",
    "fragment_kind"
  )]
}

test_that("a row's spelling is recorded only where the parse folded it", {
  url <- c(
    "HTTP://u:@%68.com:080/p", "http://u:p@h.com:80/p", "http://h.com:/p",
    "https://[64:ff9b::192.0.2.33]/", "http://@h/"
  )
  a <- ._parse_stage_a_vec(url, .standard_parse_options("rfc3986"))
  expect_identical(a$source_scheme, c("HTTP", NA, NA, NA, NA))
  # An address is parsed as written (#88).
  expect_identical(a$source_host, c("%68.com", NA, NA, NA, NA))
  # The user and the password join to `u:p`, and none to "", but not to `u:`.
  expect_identical(a$source_userinfo, c("u:", NA, NA, NA, NA))
  state <- .unpack_parse_state(a$parse_state, a$raw_port)
  expect_identical(state$port, c("080", "80", "", NA, NA))
})

test_that("the record has the source's spelling of each part", {
  url <- c(
    "HTTP://u:@%68.com:080/p?#f", "Foo://U:p:x@H:080/p?q#",
    "http://H.com:/p", "http://@h/"
  )
  got <- or_record(url, "rfc3986")
  expect_identical(got$ok, rep(TRUE, 4L))
  expect_identical(got$source_scheme, c("HTTP", "Foo", "http", "http"))
  expect_identical(got$userinfo, c("u:", "U:p:x", NA, ""))
  expect_identical(got$host, c("%68.com", "H", "H.com", "h"))
  expect_identical(got$source_port, c("080", "080", "", NA))
  expect_identical(got$query_kind, c("empty", "present", "absent", "absent"))
  expect_identical(got$fragment_kind, c("present", "empty", "absent", "absent"))
})

test_that("a warm cache gives the record that a cold one gives", {
  for (standard in c("whatwg", "rfc3986")) {
    rurl_clear_caches()
    cold <- .fsss_record_vec(or_urls, standard)
    expect_identical(.fsss_record_vec(or_urls, standard), cold)
    # Another order, so that a spelling cannot stay with the row's position.
    turned <- .fsss_record_vec(rev(or_urls), standard)
    expect_identical(lapply(turned, rev), lapply(cold, identity))
  }
})

test_that("U+FEFF is data to the parser: it starts no scheme", {
  # Neither standard strips the mark, and a scheme starts with a letter (RFC
  # 3986 section 3.1; WHATWG URL Standard, scheme start state). Its twin is
  # U+200B, a zero-width code point that no string function skips.
  for (led in c("\ufeff", "\u200b", " \ufeff")) {
    for (standard in c("whatwg", "rfc3986")) {
      got <- or_record(paste0(led, "http://u@h:1/p?q#f"), standard)
      expect_false(got$ok)
      expect_identical(got$userinfo, NA_character_)
      expect_identical(got$host, NA_character_)
    }
  }
  # Inside the authority the mark is part of the credentials.
  got <- or_record(paste0("http://", "\ufeff", "u@h/"), "whatwg")
  expect_identical(got$userinfo, "\ufeffu")
  expect_identical(got$host, "h")
})
