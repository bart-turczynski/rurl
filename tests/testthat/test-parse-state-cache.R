# The state Stage A records for every parsed row and the full_parse cache keeps
# (`parse_state`, #32): what it says on each route, that a cache hit says the
# same, and that Stage B never parses again to find it out.

ps_reset <- function() {
  rurl_cache_config(
    full_parse = TRUE, puny_encode = TRUE, puny_decode = TRUE,
    max_full_parse = Inf
  )
  rurl_clear_caches()
}

# The recorded state of each distinct URL as Stage B received it, so a warm
# call shows what the cache kept. One row per distinct URL, in input order.
ps_seen <- function(urls, ..., fn = safe_parse_urls) {
  log <- new.env()
  stage_b <- ._parse_stage_b_vec
  local_mocked_bindings(._parse_stage_b_vec = function(a, original_url, ...) {
    log$seen <- data.frame(
      url = original_url,
      .unpack_parse_state(a$parse_state, a$raw_port)
    )
    stage_b(a, original_url, ...)
  })
  fn(urls, ...)
  log$seen
}

# How often `code` runs the general parser.
ps_general_calls <- function(code) {
  log <- new.env()
  log$calls <- 0L
  general <- .general_parse_vec
  local_mocked_bindings(.general_parse_vec = function(...) {
    log$calls <- log$calls + 1L
    general(...)
  })
  force(code)
  log$calls
}

ps_table <- function(...) {
  cells <- matrix(c(...), ncol = 7L, byrow = TRUE)
  data.frame(
    url = cells[, 1L], general_routed = cells[, 2L] == "general",
    query_kind = cells[, 3L], fragment_kind = cells[, 4L], path = cells[, 5L],
    host_kind = cells[, 6L], authority_delimiter_present = cells[, 7L] == "//"
  )
}

# Expected values, each read off the standard and not off rurl:
#   query/fragment  a delimiter with nothing behind it is the empty string and
#                   not null (WHATWG URL section 4.1; RFC 3986 section 5.3)
#   path            WHATWG section 4.1: opaque where a non-special scheme is not
#                   followed by `/`, else a list. RFC 3986 section 3.3:
#                   path-abempty behind an authority, else absolute, rootless
#                   or empty
#   host            WHATWG: null without an authority, and the empty host for a
#                   `file:` URL that names none. RFC 3986 section 3.2.2: a
#                   reg-name may be empty
#   //              WHATWG's special authority slashes state reads
#                   `http:h` and `http:\\h` as `http://h`
ps_whatwg <- ps_table(
  "http://h.com/x", "web", "absent", "absent", "list", "present", "//",
  "http://h.com/x?", "web", "empty", "absent", "list", "present", "//",
  "http://h.com/x#", "web", "absent", "empty", "list", "present", "//",
  "http://h.com?#", "web", "empty", "empty", "list", "present", "//",
  "http:h.com/?q#f", "web", "present", "present", "list", "present", "//",
  "http:\\\\h.com\\p?", "web", "empty", "absent", "list", "present", "//",
  "http://127.1/#", "web", "absent", "empty", "list", "present", "//",
  "file:///a?", "web", "empty", "absent", "list", "empty", "//",
  "file:/a#", "web", "absent", "empty", "list", "empty", "",
  "file:a?#", "web", "empty", "empty", "list", "empty", "",
  "file://h/a?q#f", "web", "present", "present", "list", "present", "//",
  "ftps://h.com?", "general", "empty", "absent", "list", "present", "//",
  "foo:", "general", "absent", "absent", "opaque", "absent", "",
  "foo:a?", "general", "empty", "absent", "opaque", "absent", "",
  "foo:/a#", "general", "absent", "empty", "list", "absent", "",
  "foo:///a", "general", "absent", "absent", "list", "empty", "//",
  "foo://h/a?#", "general", "empty", "empty", "list", "present", "//",
  "mailto:a@b.com?s#", "general", "present", "empty", "opaque", "absent", ""
)
ps_rfc3986 <- ps_table(
  "http://h.com/x", "web", "absent", "absent", "abempty", "present", "//",
  "http://h.com/x?", "web", "empty", "absent", "abempty", "present", "//",
  "http://h.com/x#", "web", "absent", "empty", "abempty", "present", "//",
  "http://h.com?#", "web", "empty", "empty", "abempty", "present", "//",
  "http://[v1.a]/?q#f", "web", "present", "present", "abempty", "present", "//",
  "ftps://h.com?", "web", "empty", "absent", "abempty", "present", "//",
  "//h.com/p?", "web", "empty", "absent", "abempty", "present", "//",
  "http:h.com/?q#f", "general", "present", "present", "rootless", "absent", "",
  "http://", "general", "absent", "absent", "abempty", "empty", "//",
  "file:///a?", "general", "empty", "absent", "abempty", "empty", "//",
  "file:/a#", "general", "absent", "empty", "absolute", "absent", "",
  "foo:", "general", "absent", "absent", "empty", "absent", "",
  "foo:a?", "general", "empty", "absent", "rootless", "absent", "",
  "foo://h/a?#", "general", "empty", "empty", "abempty", "present", "//",
  "///p#", "general", "absent", "empty", "abempty", "empty", "//",
  "a/b?", "general", "empty", "absent", "rootless", "absent", "",
  "/a#", "general", "absent", "empty", "absolute", "absent", "",
  "?", "general", "empty", "absent", "empty", "absent", "",
  "", "general", "absent", "absent", "empty", "absent", ""
)

for (std in c("whatwg", "rfc3986")) {
  want <- list(whatwg = ps_whatwg, rfc3986 = ps_rfc3986)[[std]]
  test_that(paste("every route records the standard's facts:", std), {
    withr::defer(ps_reset())
    ps_reset()
    cold <- ps_seen(want$url, url_standard = std)
    warm <- ps_seen(want$url, url_standard = std)
    expect_identical(warm, cold)

    own <- if (std == "whatwg") "path_kind" else "rfc_path_form"
    other <- if (std == "whatwg") "rfc_path_form" else "path_kind"
    same <- setdiff(names(want), "path")
    expect_identical(warm[same], want[same])
    expect_identical(warm[[own]], want$path)
    expect_true(all(is.na(warm[[other]])))
  })

  test_that(paste("general rows record the general parser's answer:", std), {
    withr::defer(ps_reset())
    ps_reset()
    urls <- c(want$url, "foo://h:80/", "foo://h:080/", "foo://h:/",
              "foo://u@h:0?", "foo://[::1]:00000", "foo:a:080", "foo://h h/",
              "foo://h:99999/", "foo://h:x/", "foo:%zz", "//", "  foo:a?")
    opts <- .parse_options(url_standard = std)
    gen <- .general_parse_vec(
      .general_route_input_vec(urls, opts), std, opts$scheme_acceptance,
      opts$scheme_policy
    )
    owned <- gen$general_parsed & gen$ok
    safe_parse_urls(urls, url_standard = std)
    warm <- ps_seen(urls, url_standard = std)
    expect_identical(warm$general_routed, owned)
    facts <- c("query_kind", "fragment_kind", "path_kind", "rfc_path_form",
               "host_kind", "authority_delimiter_present", "port")
    for (fact in facts) {
      expect_identical(warm[[fact]][owned], gen[[fact]][owned], info = fact)
    }
  })
}

test_that("a row that did not parse has no state, on any route", {
  opts <- .parse_options(url_standard = "whatwg")
  urls <- c(NA, "", "a/b?", "http://?#", "foo://h h/?", "file://[1:]/?",
            "mailto:a@b.com?")
  row <- ._parse_stage_a_vec(urls, opts)
  expect_identical(is.na(row$parse_state), c(rep(TRUE, 6L), FALSE))
  expect_identical(is.na(row$parse_state), attr(row, "null_row"))
  state <- .unpack_parse_state(row$parse_state, row$raw_port)
  expect_identical(state$general_routed, c(rep(FALSE, 6L), TRUE))
  facts <- setdiff(names(state), "general_routed")
  expect_true(all(vapply(state[facts], function(x) all(is.na(x[1:6])), NA)))
})

test_that("a rootless ws: path has a state only where its scheme is admitted", {
  # Web acceptance refuses `ws:` whatever its path looks like (ADR 0012 D3,
  # #37), so there is no parse to record.
  urls <- c("ws:h.com/a?", "ws:h.com#", "wss:h.com?q#")
  web <- ps_seen(urls, url_standard = "rfc3986", scheme_acceptance = "web")
  expect_true(all(is.na(web$rfc_path_form)))
  expect_false(any(web$general_routed))
  got <- ps_seen(urls, url_standard = "rfc3986")
  expect_identical(got$rfc_path_form, rep("rootless", 3L))
  expect_true(all(got$general_routed))
  expect_false(any(got$authority_delimiter_present))
  expect_identical(got$query_kind, c("empty", "absent", "present"))
  expect_identical(got$fragment_kind, c("absent", "empty", "empty"))
})

test_that("a rurl-supplied scheme is no written authority", {
  got <- ps_seen(c("h.com?", "http://h.com?"), scheme_policy = "infer")
  expect_identical(got$authority_delimiter_present, c(FALSE, TRUE))
  expect_identical(got$query_kind, c("empty", "empty"))
})

test_that("Stage B never runs the general parser", {
  withr::defer(ps_reset())
  urls <- c("foo:a?", "foo://h:080/p?#", "http://h.com/?", "mailto:a@b.com")
  for (std in c("whatwg", "rfc3986")) {
    run <- function(...) safe_parse_urls(urls, url_standard = std, ...)
    ps_reset()
    expect_identical(ps_general_calls(run()), 1L)
    expect_identical(ps_general_calls(run()), 0L)
    # Another presentation of the same parse is a hit too.
    expect_identical(ps_general_calls(run(port_handling = "keep")), 0L)
    expect_identical(rurl_cache_info()$entries[1L], length(urls))
    # A batch with one new URL parses that URL and no other.
    urls <- c(urls, paste0("foo:", std, "?"))
    expect_identical(ps_general_calls(run()), 1L)
    rurl_cache_config(full_parse = FALSE)
    expect_identical(ps_general_calls(run()), 1L)
  }
})

test_that("presentation options share one entry per URL", {
  withr::defer(ps_reset())
  urls <- c("foo://h:080/a/../b?", "http://www.h.com/index.html?", "foo:x#")
  views <- list(
    list(), list(port_handling = "keep"), list(query_handling = "keep"),
    list(www_handling = "strip", trailing_slash_handling = "strip"),
    list(host_encoding = "unicode", path_encoding = "decode")
  )
  one <- function(v) do.call(safe_parse_urls, c(list(urls), v))
  rurl_cache_config(full_parse = FALSE)
  plain <- lapply(views, one)
  ps_reset()
  expect_identical(lapply(views, one), plain)
  expect_identical(rurl_cache_info()$entries[1L], length(urls))
})

test_that("order, repeats and a reset keep each row's state its own", {
  withr::defer(ps_reset())
  urls <- c("foo:a?", "foo:a", "foo:a#", "foo://h:080/?", "foo://h:80/?",
            "http://h.com/?", "http://h.com/", "file:///a?", "foo://h h/", NA,
            "")
  mixed <- c(rev(urls), urls[c(4, 4, 1)], urls)
  for (std in c("whatwg", "rfc3986")) {
    run <- function(x) {
      safe_parse_urls(x, url_standard = std, port_handling = "keep",
                      query_handling = "keep")
    }
    rurl_cache_config(full_parse = FALSE)
    plain <- run(mixed)
    ps_reset()
    run(urls)
    expect_identical(run(mixed), plain)
    # A bound below the batch size resets the cache while it is being stored.
    rurl_cache_config(max_full_parse = 3)
    rurl_clear_caches()
    expect_identical(run(mixed), plain)
    expect_identical(run(mixed), plain)
    ps_reset()
  }
})

test_that("a legacy NULL cache value is still a null row", {
  withr::defer(ps_reset())
  ps_reset()
  urls <- c("foo:a?", "foo:b?")
  want <- safe_parse_urls(urls)
  opts <- .parse_options()
  .cache_set_many("full_parse", .parse_cache_keys(urls[1L], opts), list(NULL))
  got <- safe_parse_urls(urls)
  expect_identical(got$parse_status[1L], "error")
  expect_identical(got[2L, ], want[2L, ])
})

test_that("cells shared between cache entries keep value and encoding", {
  latin1 <- "caf\xe9"
  Encoding(latin1) <- "latin1"
  col <- c("a", NA, enc2utf8(latin1), latin1, "a", NA)
  got <- .shared_cells(col)
  expect_identical(unlist(got), col)
  expect_identical(vapply(got, Encoding, ""), Encoding(col))
  expect_identical(.shared_cells(c(TRUE, NA, FALSE)), list(TRUE, NA, FALSE))
  expect_identical(.shared_cells(c(1L, NA)), list(1L, NA_integer_))
  expect_identical(.shared_cells(character()), list())
  expect_identical(.shared_cells(c("x", NA, "x"), ascii = TRUE),
                   list("x", NA_character_, "x"))
})

test_that("a warm row keeps the encoding marks of a cold one", {
  withr::defer(ps_reset())
  ps_reset()
  latin1 <- "foo://h/\xe9?"
  Encoding(latin1) <- "latin1"
  bytes <- "foo:\xe9?"
  Encoding(bytes) <- "bytes"
  urls <- c(latin1, bytes, "foo://b\u00fc/\u00e9?\u00e9#",
            "http://b\u00fc.de/?")
  marks <- function(x) lapply(Filter(is.character, x), Encoding)
  cold <- safe_parse_urls(urls, host_encoding = "unicode")
  warm <- safe_parse_urls(urls, host_encoding = "unicode")
  expect_identical(warm, cold)
  expect_identical(marks(warm), marks(cold))
  expect_identical(ps_seen(urls)$query_kind, c("empty", NA, "present", "empty"))
})

test_that("a place outside a vocabulary reads as NA in its own row", {
  got <- .unpack_parse_state(c("000001", "011111", NA), c(NA, 80L, NA))
  expect_identical(got$query_kind, c(NA, .PRESENCE_KIND[1L], NA))
  expect_identical(got$fragment_kind, c(NA, .PRESENCE_KIND[1L], NA))
  expect_identical(got$path_kind, c(NA, .PATH_KIND[1L], NA))
  expect_identical(got$rfc_path_form, rep(NA_character_, 3L))
  expect_identical(got$host_kind, c(NA, .HOST_KIND[1L], NA))
  expect_identical(got$general_routed, c(FALSE, FALSE, FALSE))
})
