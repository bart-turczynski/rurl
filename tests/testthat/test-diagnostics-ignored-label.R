# A label that holds nothing but code points UTS #46 ignores is an empty label:
# section 4 maps the whole name first and only then breaks it into labels (#100;
# WHATWG URL section 3.3).

test_that("domain-empty-label is given for a label of ignored code points", {
  skip_if_not(
    punycoder_keeps_empty_labels(), "the host does not parse (#1)"
  )
  url <- c(
    "https://a..b.test/", "https://a.\u200b.b.test/", "https://\u2060.b.test/",
    "https://a.\u00ad.b.test/", "https://a.b.\u00ad\u200b./",
    "https://a.%E2%80%8B.b.test/"
  )
  for (d in get_url_diagnostics(url)) {
    expect_true("domain-empty-label" %in% d)
  }
  expect_identical(
    unique(check_hosts(url[1:4])$reasons),
    list(check_hosts(url[1L])$reasons[[1L]])
  )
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
