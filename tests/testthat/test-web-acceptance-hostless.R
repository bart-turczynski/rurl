# Under `rfc3986` a URL whose authority is empty or missing has no host, and
# what follows is its path (RFC 3986 sections 3.2 and 3.3). The web host model
# used to read a number in that path as the host under web acceptance (#35).

wh_urls <- c(
  "http:////127.1/a", "file:////127.1/a", "file:////1.2.3.4/a",
  "HTTPS:////u@0x7f000001/a", "ftp:////256.1.1.1/a", "ftps:////12345",
  "ftp:u@256.1.1.1/a", "http:u:p@1.2.3.4/a", "file:u@127.1/a"
)
wh_paths <- c(
  "//127.1/a", "//127.1/a", "//1.2.3.4/a", "//u@0x7f000001/a",
  "//256.1.1.1/a", "//12345", "u@256.1.1.1/a", "u:p@1.2.3.4/a", "u@127.1/a"
)
wh_file <- startsWith(wh_urls, "file://")

wh_parse <- function(urls, acceptance = "web", ...) {
  safe_parse_urls(urls, url_standard = "rfc3986",
                  scheme_acceptance = acceptance, ...)
}

# Runs `code` in the session's locale and in the C locale, from an empty cache.
wh_each_locale <- function(code) {
  code <- substitute(code)
  env <- parent.frame()
  for (ctype in c(Sys.getlocale("LC_CTYPE"), "C")) {
    withr::with_locale(c(LC_CTYPE = ctype), {
      rurl_clear_caches()
      eval(code, env)
    })
  }
}

test_that("a number in the path of a hostless URL is not its host", {
  wh_each_locale({
    cold <- wh_parse(wh_urls)
    expect_identical(wh_parse(wh_urls), cold)
    none <- rep(NA_character_, length(wh_urls))
    expect_identical(cold$host, none)
    expect_identical(cold$domain, none)
    expect_identical(cold$tld, none)
    expect_identical(cold$is_ip_host, rep(FALSE, length(wh_urls)))
    expect_identical(cold$path, wh_paths)

    general <- wh_parse(wh_urls, "general")
    same <- c("host", "domain", "tld", "is_ip_host", "path")
    expect_identical(cold[same], general[same])
    # `file:` needs no host. Web acceptance refuses the other schemes without
    # one (RFC 9110 section 4.2.1, RUL-003), and a refused row has no clean_url.
    expect_identical(cold$parse_status, ifelse(wh_file, "ok", "error"))
    expect_identical(cold$clean_url,
                     ifelse(wh_file, general$clean_url, NA_character_))
    expect_identical(general$clean_url[wh_file], wh_urls[wh_file])
  })
})

test_that("a numeric first segment reads as any other first segment", {
  twins <- sub("127\\.1|1\\.2\\.3\\.4|0x7f000001|256\\.1\\.1\\.1|12345", "x",
               wh_urls)
  same <- c("scheme", "host", "domain", "tld", "is_ip_host", "parse_status")
  for (policy in c("require", "infer")) {
    expect_identical(wh_parse(wh_urls, scheme_policy = policy)[same],
                     wh_parse(twins, scheme_policy = policy)[same])
  }
  args <- list(url_standard = "rfc3986", scheme_acceptance = "web")
  for (fn in list(get_parse_verdicts, get_url_diagnostics, get_host_type)) {
    got <- do.call(fn, c(list(wh_urls), args))
    want <- do.call(fn, c(list(twins), args))
    if (is.data.frame(got)) {
      layers <- grep("^layer", names(got), value = TRUE)
      expect_length(layers, 3L)
      got <- got[layers]
      want <- want[layers]
    }
    expect_identical(got, want)
  }
})

test_that("the recorded state of a hostless URL agrees with its host", {
  opts <- .parse_options(url_standard = "rfc3986", scheme_acceptance = "web")
  wh_each_locale({
    for (pass in c("cold", "warm")) {
      row <- ._stage_a_rows_cached(wh_urls, opts)$columns
      state <- .unpack_parse_state(row$parse_state, row$raw_port)
      # An authority with nothing in it has the empty host; with no `//` there
      # is no authority at all (RFC 3986 sections 3 and 3.2.2).
      kind <- ifelse(grepl("//", wh_urls, fixed = TRUE), "empty", "absent")
      expect_identical(row$final_host, ifelse(kind == "empty", "", NA),
                       info = pass)
      expect_identical(state$host_kind, kind, info = pass)
      expect_identical(state$authority_delimiter_present, kind == "empty",
                       info = pass)
    }
  })
})

test_that("a written numeric host is still the host under web acceptance", {
  urls <- c("http://127.1/a", "file://127.1/a", "file://1.2.3.4/a",
            "ftp://u@256.1.1.1/a", "http://0X7F.1/a")
  got <- wh_parse(urls)
  expect_identical(
    got$host, c("127.1", "127.1", "1.2.3.4", "256.1.1.1", "0x7f.1")
  )
  expect_identical(got$is_ip_host, c(FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("a hostless URL shares no identity with the host in its path", {
  hostless <- "file:////127.1/a"
  hosted <- "file://127.1//127.1/a"
  expect_identical(serialize_url(hostless, standard = "rfc3986"), hostless)
  rfc <- url_key_policy(standard = "rfc3986")
  expect_false(get_url_key(hostless, policy = rfc) ==
                 get_url_key(hosted, policy = rfc))
  suppressWarnings(
    joined <- canonical_join(
      data.frame(u = hostless), data.frame(u = hosted), "u", "u",
      url_standard = "rfc3986", scheme_acceptance = "web"
    ),
    classes = "rurl_canonical_join_deprecated"
  )
  expect_identical(nrow(joined), 0L)
})
