# A label that holds nothing but code points UTS #46 ignores is an empty label:
# section 4 maps the whole name first and only then breaks it into labels (#100;
# WHATWG URL section 3.3).

test_that("domain-empty-label is given for a label of ignored code points", {
  host <- c(
    "a..b.test", "a.\u200b.b.test", "\u2060.b.test", "a.\u00ad.b.test",
    "a.b.\u00ad\u200b.", "a.\u00adx.b.test"
  )
  expect_identical(
    rurl:::.empty_ignored_labels_vec(host),
    c("a..b.test", "a..b.test", ".b.test", "a..b.test", "a.b..", host[6L])
  )
  url <- c(paste0("https://", host[1:5], "/"), "https://a.%E2%80%8B.b.test/")
  # punycoder 1.3.0 and older refuse an empty label beside a non-ASCII one
  # (#1). Such a host does not parse, so nothing is said about its labels.
  if (!punycoder_keeps_empty_labels()) {
    url <- url[1L]
  }
  for (d in get_url_diagnostics(rep(url, 2L))) {
    expect_true("domain-empty-label" %in% d)
  }
  reasons <- check_hosts(url)$reasons
  expect_true("domain-empty-label" %in% reasons[[1L]])
  expect_identical(unique(reasons[-5L]), reasons[1L])
})

test_that("a label that keeps something, or a root dot, is not empty", {
  url <- c(
    "https://a.\u00adx.b.test/", "https://b\u00fccher.test/",
    # The ignored label is the last one: what is left is `a.b.`.
    "https://a.b.\u00ad/"
  )
  if (!punycoder_keeps_empty_labels()) {
    url <- url[1:2]
  }
  for (d in get_url_diagnostics(url)) {
    expect_false("domain-empty-label" %in% d)
  }
})
