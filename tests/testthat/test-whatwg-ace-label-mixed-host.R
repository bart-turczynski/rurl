# A valid `xn--` label beside a label in Unicode (#99). WHATWG URL section 3.3
# runs UTS #46 with UseSTD3ASCIIRules false, whose section 4 step 4 decodes a
# label with RFC 3492, and that accepts any ASCII character in the basic part:
# `xn--a_-wia` is "a_" and U+00E4. punycoder's decoder refuses the "_". The
# expected URLs are Node 26.15.1's.

# Whether punycoder refuses the label depends on its version: 1.3.0 does.
# The second round refuses it whatever version is installed: `NA` for a host
# with an octet that is not ASCII and such a label, once mapped.
as_punycoder_1.3.0 <- function(normalize) {
  force(normalize)
  function(host, ...) {
    out <- normalize(host, ...)
    mapped <- gsub("\u00ad", "", host, fixed = TRUE)
    mapped <- chartr("\uff38\uff58\u3002", "xx.", mapped)
    out[grepl("[^ -~]", host) &
          grepl("(^|[.])[Xx][Nn]--[^.]*_[^.]*-", mapped)] <- NA_character_
    out
  }
}

test_that("whatwg keeps a valid xn-- label with '_' beside a Unicode label", {
  url <- c(
    "http://b\u00fccher.xn--a_-wia/", "http://b%C3%BCcher.xn--a_-wia/",
    "http://b\u3002xn--a_-wia/", "http://bcher.xn--a_-wia/",
    "http://b\u00fccher.XN--A_-WIA.com/p", "file://b\u00fccher.xn--a_-wia/p",
    "http://b\u00fccher.xn--a_-wia./",
    # The label itself spelled with code points that are mapped or ignored.
    "http://b\u00fccher.\uff58n--a_-wia/", "http://b\u3002x\u00adn--a_-wia/"
  )
  href <- c(
    rep("http://xn--bcher-kva.xn--a_-wia/", 2L), "http://b.xn--a_-wia/",
    "http://bcher.xn--a_-wia/", "http://xn--bcher-kva.xn--a_-wia.com/p",
    "file://xn--bcher-kva.xn--a_-wia/p", "http://xn--bcher-kva.xn--a_-wia./",
    "http://xn--bcher-kva.xn--a_-wia/", "http://b.xn--a_-wia/"
  )
  expect_node <- function() {
    rurl_clear_caches()
    expect_identical(serialize_url(url), href)
    expect_identical(get_host(url), sub("^[a-z]+://([^/]*)/.*$", "\\1", href))
    expect_identical(get_url_key(url), get_url_key(href))
    expect_identical(
      get_host(url[1L], host_encoding = "unicode"), "b\u00fccher.a_\u00e4"
    )
  }
  expect_node()
  refusing <- as_punycoder_1.3.0(rurl:::.normalize_without_dns_length)
  expect_identical(refusing("b\u00fccher.xn--a_-wia"), NA_character_)
  local_mocked_bindings(
    .normalize_without_dns_length = refusing, .package = "rurl"
  )
  expect_node()
  rurl_clear_caches()
})

test_that("an invalid label or a Bidi fault still fails such a host", {
  url <- c(
    "http://b\u00fccher.xn--a_-wia.xn--a/", "http://b\u00fccher.xn--a_-/",
    # "1a" breaks the Bidi rule beside the Hebrew label (section 4.1).
    "http://\u05d0\u05d1.1a.xn--a_-wia/"
  )
  fails <- function() {
    rurl_clear_caches()
    expect_identical(serialize_url(url), rep(NA_character_, 3L))
  }
  fails()
  refusing <- as_punycoder_1.3.0(rurl:::.normalize_without_dns_length)
  local_mocked_bindings(
    .normalize_without_dns_length = refusing, .package = "rurl"
  )
  fails()
  # `xn--xn---ooa` decodes to another `xn--` label (section 4.1).
  nested <- "http://\u00df.xn--xn---ooa.xn--a_-wia/"
  expect_identical(serialize_url(nested), NA_character_)
  rurl_clear_caches()
})

test_that("a host that is no UTF-8 fails without a warning", {
  url <- c("file://a%FF.test/p", "http://a%FF.xn--a_-wia/")
  expect_no_warning(out <- serialize_url(url))
  expect_identical(out, rep(NA_character_, 2L))
})
