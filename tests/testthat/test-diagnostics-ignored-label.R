# A label that holds nothing but code points UTS #46 ignores is an empty label:
# section 4 maps the whole name first and only then breaks it into labels (#100;
# WHATWG URL section 3.3).

test_that("domain-empty-label is given for a label of ignored code points", {
  host <- c(
    "a..b.test", "a.\u200b.b.test", "\u2060.b.test", "a.\u00ad.b.test",
    "a.b.\u00ad\u200b.", "a.\u00adx.b.test"
  )
  expect_identical(
    rurl:::.write_mapped_labels_vec(host, empty = TRUE),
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

# UTS #46 section 4 maps the name before it judges its labels, so an `xn--`
# label gets the same tokens however it is typed (#104).
test_that("an xn-- label is judged as it maps, not as it is typed", {
  typed <- c(
    # Fullwidth "_", fullwidth "XN", a soft hyphen in the prefix.
    "xn--a\uff3f-wia.", "\uff38\uff2e--a_-wia", "x\u00adn--a_-wia",
    # Invalid, valid without a defect, and one that decodes to `xn--` again.
    "\uff38\uff2e--a.test", "\uff58n--bcher-kva.test",
    "a.\uff58n--xn---ooa.test", "xn--evil\uff0d.test"
  )
  written <- c(
    "xn--a_-wia.", "xn--a_-wia", "xn--a_-wia", "xn--a.test",
    "xn--bcher-kva.test", "a.xn--xn---ooa.test", "xn--evil-.test"
  )
  url <- function(host) paste0("http://", host, "/")
  # The parser refuses the invalid ones where they are typed beyond ASCII, so
  # the label step is asked directly for all of them.
  expect_identical(
    .punycoder_host_probe(typed), .punycoder_host_probe(written)
  )
  parsed <- !is.na(get_host(url(typed)))
  expect_identical(parsed, c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(
    get_url_diagnostics(url(typed[parsed])),
    get_url_diagnostics(url(written[parsed]))
  )
  expect_identical(
    get_url_diagnostics(url(typed[1:2])),
    rep(list("domain-std3-violation"), 2L)
  )
  # The opaque host of another scheme is not mapped.
  expect_true("domain-invalid-ace-label" %in%
                get_url_diagnostics("foo://xn--a\uff3f-wia.test/"))
  facts <- setdiff(names(check_hosts(url(typed[1L]))), "url")
  expect_identical(
    check_hosts(url(typed[parsed]))[facts],
    check_hosts(url(written[parsed]))[facts]
  )
})
