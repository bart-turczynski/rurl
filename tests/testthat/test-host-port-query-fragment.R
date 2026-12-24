# Under scheme inference a "?" or "#" ends the port of a scheme-less host:port,
# as "/" and the end of the text do (RFC 3986 section 3.2; WHATWG URL,
# authority state; RUL-040, #61).

hp_pairs <- data.frame(
  bare = c("localhost:3000?x=1", "h.com:80#f", "h.com:80?", "h.com:80?q#f",
           "tel:1?x", "h.com:81?a:80/b"),
  slash = c("localhost:3000/?x=1", "h.com:80/#f", "h.com:80/?", "h.com:80/?q#f",
            "tel:1/?x", "h.com:81/?a:80/b"),
  stringsAsFactors = FALSE
)
hp_columns <- c("scheme", "host", "port", "path", "query", "fragment", "user",
                "domain", "tld", "is_ip_host", "parse_status")

test_that("inference reads host:port before ? and # as before /", {
  postures <- list(
    list(profile = "browser"),
    list(scheme_policy = "infer"),
    list(scheme_policy = "infer", scheme_acceptance = "web"),
    list(scheme_policy = "infer", scheme_acceptance = "web",
         url_standard = "rfc3986")
  )
  for (p in postures) {
    bare <- do.call(safe_parse_urls, c(list(hp_pairs$bare), p))
    slash <- do.call(safe_parse_urls, c(list(hp_pairs$slash), p))
    expect_identical(bare$host, sub(":.*", "", hp_pairs$bare))
    # An RFC 3986 path stays empty where the source has none (section 3.3).
    cols <- setdiff(hp_columns, if (!is.null(p$url_standard)) "path")
    expect_identical(bare[cols], slash[cols])
  }
})

test_that("a scheme stays a scheme where inference does not reach it", {
  scheme <- sub(":.*", "", hp_pairs$bare)
  postures <- list(
    list(), list(url_standard = "rfc3986"),
    list(url_standard = "rfc3986", scheme_policy = "infer")
  )
  for (p in postures) {
    out <- do.call(safe_parse_urls, c(list(hp_pairs$bare), p))
    expect_identical(out$scheme, scheme)
    expect_identical(out$host, rep(NA_character_, nrow(hp_pairs)))
  }
  # A colon before the port leaves no host:port shape.
  out <- safe_parse_urls(c("sc:x:80?q", "sc:x:80/q"), profile = "browser")
  expect_identical(out$scheme, c("sc", "sc"))
})

test_that("a fragment does not move the whatwg key of host:port", {
  k <- get_url_key(c("h.com:80", "h.com:80/", "h.com:80#f", "h.com:80/#f"))
  expect_identical(match(k, k), rep(1L, 4L))
  k <- get_url_key(c("h.com:80?q", "h.com:80/?q"))
  expect_identical(k[[1L]], k[[2L]])
})

test_that("without inference, ? and # after the digits change no verdict", {
  # The web admission check looks at a scheme followed by digits too. `ftps:`
  # is the one scheme where the verdict would show which rule it follows.
  got <- get_parse_verdicts(c("ftps:80?q", "ftps:80#f", "ftps:80", "ftps:80/"),
                            scheme_acceptance = "web")
  expect_identical(got$layer2_policy_verdict,
                   rep(c("rejected-scheme", "admitted"), each = 2L))
  expect_identical(got$layer1_syntax_verdict,
                   rep(c("pass", "fail"), each = 2L))
})
