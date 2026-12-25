# One element that rurl cannot read never stops the call for the others (#116).
# test-hostile-input-contracts.R holds every export to that for its classes of
# hostile rows; these are the calls of the ticket.

test_that("U+FFFE and U+FFFF in an xn-- label give NA for that URL alone", {
  bad <- c(
    "http://xn--a\uffffb.test/", "http://xn--a\ufffeb.test/",
    "http://xn--a%EF%BF%BFb.test/", "http://b.XN--A%EF%BF%BE/"
  )
  url <- c("http://ok.test/", bad, "http://xn--bcher-kva.test/")
  none <- rep(NA_character_, length(bad))
  expect_identical(
    serialize_url(url), c(url[1L], none, "http://xn--bcher-kva.test/")
  )
  expect_identical(get_host(url), c("ok.test", none, "xn--bcher-kva.test"))
  expect_identical(
    format_url(url),
    c(url[1L], none, format_url("http://xn--bcher-kva.test/"))
  )
  expect_identical(
    check_hosts(url)$url_valid, c(TRUE, rep(NA, length(bad)), TRUE)
  )
})

test_that("such a URL stops no host check under rfc3986 either", {
  url <- c("http://ok.test/", "http://xn--a\uffffb.test/", "http://b.test/")
  for (f in list(get_host_type, get_url_diagnostics, check_hosts)) {
    all <- f(url, url_standard = "rfc3986")
    good <- f(url[-2L], url_standard = "rfc3986")
    if (is.data.frame(all)) {
      all <- as.list(all)
      good <- as.list(good)
      expect_identical(lapply(all, `[`, -2L), good)
    } else {
      expect_identical(all[-2L], good)
    }
  }
})
