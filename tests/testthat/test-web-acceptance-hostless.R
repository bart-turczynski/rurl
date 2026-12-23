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

# Web acceptance holds each scheme to its own standard (#37, RUL-039): http(s)
# needs a host (RFC 9110 sections 4.2.1 and 4.2.2), ftp(s) too (RFC 1738
# section 3.1), and `file:` without `//` needs an absolute path (RFC 8089
# section 2). What the path looks like never decides it.
wh_hosted_schemes <- c("http", "HTTPS", "ftp", "ftps")
wh_hostless_rests <- c(
  "example.com/a", "127.1/a", "x/a", "example.com:80/a", "u:p@example.com/a",
  "80", "80/x", ":80", "/p", "/example.com", "", "?q", "#f", "//", "///p",
  "//u@/p", "//:80/p", "////example.com"
)
wh_need_host <- as.vector(
  outer(wh_hosted_schemes, wh_hostless_rests, paste, sep = ":")
)
wh_file_ok <- c(
  "file:/etc/hosts", "FILE:/p", "file:/", "file:/p/", "file:/a/../b",
  "file:/..//p", "file:/c:/w", "file:/a//b", "file:/%7ea"
)
wh_file_bad <- c("file:p", "file:a.b/c", "file:80", "file:80/x", "file:",
                 "file:?q", "file:c:/w", "file:u@127.1/a", "file:../p")

test_that("web acceptance refuses a hosted scheme without a host", {
  wh_each_locale({
    for (policy in c("require", "infer")) {
      cold <- wh_parse(wh_need_host, scheme_policy = policy)
      expect_identical(wh_parse(wh_need_host, scheme_policy = policy), cold)
      expect_identical(cold$parse_status, rep("error", length(wh_need_host)))
      expect_true(all(is.na(cold$host)))
      expect_true(all(is.na(cold$clean_url)))
      verdicts <- get_parse_verdicts(
        wh_need_host, url_standard = "rfc3986", scheme_acceptance = "web",
        scheme_policy = policy
      )
      # The scheme is on the allowlist, so it is not what was refused.
      expect_identical(unique(verdicts$layer1_syntax_verdict), "fail")
      expect_identical(unique(verdicts$layer2_policy_verdict), "admitted")
      expect_identical(unique(verdicts$layer3_annotation_state),
                       "not-applicable")
    }
    general <- wh_parse(wh_need_host, "general")
    expect_identical(general$parse_status, rep("ok", length(wh_need_host)))
  })
})

test_that("web acceptance refuses a scheme off its list whatever the path", {
  urls <- c("ws:example.com/a", "ws:x/a", "wss:127.1/a", "WS:/p", "ws://h/p")
  got <- wh_parse(urls)
  expect_identical(got$parse_status, rep("error", length(urls)))
  verdicts <- get_parse_verdicts(urls, url_standard = "rfc3986",
                                 scheme_acceptance = "web")
  expect_identical(unique(verdicts$layer1_syntax_verdict), "pass")
  expect_identical(unique(verdicts$layer2_policy_verdict), "rejected-scheme")
})

test_that("web acceptance takes a file URL without an authority", {
  wh_each_locale({
    for (policy in c("require", "infer")) {
      cold <- wh_parse(wh_file_ok, scheme_policy = policy)
      expect_identical(wh_parse(wh_file_ok, scheme_policy = policy), cold)
      expect_identical(cold$parse_status, rep("ok", length(wh_file_ok)))
      expect_identical(
        cold, wh_parse(wh_file_ok, "general", scheme_policy = policy)
      )
      bad <- wh_parse(wh_file_bad, scheme_policy = policy)
      expect_identical(bad$parse_status, rep("error", length(wh_file_bad)))
      expect_true(all(is.na(bad$clean_url)))
    }
  })
  expect_identical(
    wh_parse(wh_file_ok[1:6])$clean_url,
    c("file:/etc/hosts", "file:/p", "file:/", "file:/p/", "file:/b",
      "file:/..//p")
  )
})

test_that("cleaning keeps a bare file path absolute and without a host", {
  urls <- c("file:/", "file:/index.html", "file:/a/index.html", "file:/a/",
            "file:/a?q=1", "file:/..//p")
  got <- wh_parse(urls, trailing_slash_handling = "strip",
                  index_page_handling = "strip", query_handling = "keep")
  expect_identical(got$clean_url, c("file:/", "file:/", "file:/a", "file:/a",
                                    "file:/a?q=1", "file:/..//p"))
  again <- wh_parse(got$clean_url)
  expect_identical(again$parse_status, rep("ok", length(urls)))
  expect_true(all(is.na(again$host)))
  seo <- safe_parse_urls(c("file:/p", "http:example.com/a"), profile = "seo",
                         url_standard = "rfc3986")
  expect_identical(seo$clean_url, c("file:/p", NA))
  expect_identical(seo$parse_status, c("ok", "error"))
})

test_that("diagnostics, state, keys and joins agree on a bare file path", {
  urls <- c("file:/etc/hosts", "file:///etc/hosts")
  args <- list(url_standard = "rfc3986", scheme_acceptance = "web")
  for (pass in c("cold", "warm")) {
    if (pass == "cold") rurl_clear_caches()
    verdicts <- do.call(get_parse_verdicts, c(list(urls), args))
    expect_identical(verdicts[1L, ], verdicts[2L, ], ignore_attr = "row.names")
    expect_identical(lengths(do.call(get_url_diagnostics, c(list(urls), args))),
                     c(0L, 0L), ignore_attr = "names")
    expect_identical(unname(do.call(get_clean_url, c(list(urls), args))), urls)
    row <- ._stage_a_rows_cached(urls, do.call(.parse_options, args))$columns
    state <- .unpack_parse_state(row$parse_state, row$raw_port)
    expect_identical(state$host_kind, c("absent", "empty"))
    expect_identical(state$rfc_path_form, c("absolute", "abempty"))
  }
  expect_identical(serialize_url(urls, standard = "rfc3986"), urls)
  keys <- get_url_key(urls, policy = url_key_policy(standard = "rfc3986"))
  expect_false(keys[[1L]] == keys[[2L]])
  left <- data.frame(u = c("file:/etc/hosts", "http:example.com/a"))
  suppressWarnings(
    joined <- canonical_join(left, left, "u", "u", url_standard = "rfc3986",
                             scheme_acceptance = "web"),
    classes = "rurl_canonical_join_deprecated"
  )
  expect_identical(nrow(joined), 1L)
})

test_that("the default standard still reads these spellings its own way", {
  got <- safe_parse_urls(
    c("http:example.com/a", "file:/etc/hosts", "file:p"),
    scheme_acceptance = "web"
  )
  expect_identical(got$parse_status, c("ok", "ok", "ok"))
  expect_identical(got$clean_url, c("http://example.com/a", "file:///etc/hosts",
                                    "file:///p"))
})
