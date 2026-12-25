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

test_that("an xn-- label that decodes to another fails such a host (#103)", {
  # UTS #46 section 4.1 lets no decoded label start with "xn--". punycoder does
  # not ask for it, in 1.3.0 and in later builds. Node 26.15.1 refuses these.
  nested <- c("xn--xn---ooa", "XN--XN---ooa", "\uff38\uff2e--xn---ooa",
              "x\u00adn--xn---ooa")
  url <- c(
    paste0("http://", nested, ".\u00df/"),
    paste0("http://\u00df.", nested, "/"),
    paste0("ftp://a.", nested, ".b.\u05d0/"),
    paste0("ws://", nested, "\u3002de/"),
    paste0("file://", nested, ".\u00df/p"),
    "http://xn--xn---ooa.%C3%9F/", "http://a.b\u00fccher.xn--xn---ooa./"
  )
  expect_identical(serialize_url(url), rep(NA_character_, length(url)))
  expect_identical(get_parse_status(url), rep("error", length(url)))
  # An ASCII host keeps its label: the standard lets it pass.
  expect_identical(
    get_host(c("http://xn--xn---ooa.test/", "http://xn--a.test/")),
    c("xn--xn---ooa.test", "xn--a.test")
  )
  # A label that only looks like it: `xn--xn-a-ooa` is "xn-a" and a letter.
  expect_identical(
    get_host("http://xn--xn-a-ooa.\u00df/", host_encoding = "unicode"),
    "xn-a\u00e4.\u00df"
  )
  # The host of a scheme that is not special is opaque: nothing is mapped.
  expect_identical(serialize_url("foo://xn--xn---ooa.\u00df/"),
                   "foo://xn--xn---ooa.%C3%9F/")
})

test_that("punycoder's answer and the label table agree on any host (#103)", {
  # Whatever version is installed, a host beyond ASCII parses exactly when each
  # of its `xn--` labels is one that UTS #46 accepts.
  labels <- c(
    "xn--bcher-kva", "xn--a_-wia", "xn--n3h", "xn--4dbrk0ce", "xn--evil-",
    "xn--", "xn---", "xn--a", "xn--zz", "xn--xn---ooa", "xn--80ak6aa92e",
    "xn--b-eha", "xn--B-eha", "xn--ls8h", "xn--0ca", "xn--a-ecp", "xn--1ug"
  )
  bad <- .ace_label_table(as.list(labels))$invalid
  expect_true(all(c("xn--evil-", "xn--a", "xn--xn---ooa") %in% bad))
  parses <- !is.na(get_host(paste0("http://\u00df.", labels, "/")))
  # "xn--4dbrk0ce" is a Hebrew label: valid, and fine beside a Latin one.
  expect_identical(parses, !labels %in% bad)
})
