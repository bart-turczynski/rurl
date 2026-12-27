# A path must never introduce an authority, not even an empty one, in any of
# the four outputs that write a URL: `clean_url`, `serialize_url()` in each
# form, and `format_url()` (#39). Removing dot segments can leave a path that
# starts with "//". Written after `foo:`, that reads as a host (RFC 3986
# section 3.3; WHATWG URL, URL serializing, step 3).
#
# Nothing here asks the code under test what it guards. Whether an output has
# an authority is read off the string with the RFC 3986 Appendix B expression
# (helper-rfc3986-appendix-b.R), which keeps an absent authority apart from an
# empty one, and the exact spellings are written out by hand.

pnh_authority <- function(x) {
  vapply(x, function(s) {
    if (is.na(s)) NA_character_ else split_rfc3986_appendix_b(s)$authority
  }, character(1), USE.NAMES = FALSE)
}

# input, then the output of: serialize_url() whatwg, rfc3986 source, rfc3986
# normalized; clean_url whatwg, clean_url rfc3986. No input has an authority.
pnh_none <- matrix(c(
  "foo:/a/..//h/p", "foo:/.//h/p", "foo:/a/..//h/p", "foo:/a/..//h/p",
    "foo:/.//h/p", "foo:/a/..//h/p",
  "foo:/.//h/p", "foo:/.//h/p", "foo:/.//h/p", "foo:/.//h/p",
    "foo:/.//h/p", "foo:/.//h/p",
  "foo:/..//", "foo:/.//", "foo:/..//", "foo:/..//", "foo:/.//", "foo:/..//",
  "foo:/..///x", "foo:/.///x", "foo:/..///x", "foo:/..///x", "foo:/.///x",
    "foo:/..///x",
  "foo:/%2e%2E//h", "foo:/.//h", "foo:/%2e%2E//h", "foo:/..//h",
    "foo:/.//h", "foo:/%2e%2E//h",
  "non-spec:/.//", "non-spec:/.//", "non-spec:/.//", "non-spec:/.//",
    "non-spec:/.//", "non-spec:/.//",
  "foo:a/..//h/p", "foo:a/..//h/p", "foo:a/..//h/p", "foo:a/..//h/p",
    "foo:a/..//h/p", "foo:a/..//h/p",
  "foo:/a//b", "foo:/a//b", "foo:/a//b", "foo:/a//b", "foo:/a//b", "foo:/a//b",
  "foo:/h/p", "foo:/h/p", "foo:/h/p", "foo:/h/p", "foo:/h/p", "foo:/h/p"
), ncol = 6L, byrow = TRUE)

test_that("dot removal never turns a path into an authority", {
  url <- pnh_none[, 1L]
  got <- cbind(
    url, serialize_url(url),
    serialize_url(url, url_standard = "rfc3986", form = "source"),
    serialize_url(url, url_standard = "rfc3986", form = "normalized"),
    get_clean_url(url), get_clean_url(url, url_standard = "rfc3986")
  )
  expect_identical(unname(got), pnh_none)
  expect_identical(pnh_authority(got), rep(NA_character_, length(got)))
  # The display text carries the same `/.` as the serialization.
  shown <- format_url(url)
  expect_identical(shown, pnh_none[, 2L])
  expect_identical(pnh_authority(shown), rep(NA_character_, length(url)))
})

test_that("an empty authority that was written stays, and stays empty", {
  url <- c("foo://", "foo:///p", "foo:////h", "file:///p")
  for (out in list(serialize_url(url), format_url(url), get_clean_url(url),
                   serialize_url(url, url_standard = "rfc3986",
                                 form = "source"),
                   get_clean_url(url, url_standard = "rfc3986"))) {
    expect_identical(out, url)
    expect_identical(pnh_authority(out), rep("", 4L))
  }
  # Section 6.2.3 gives an empty path after an authority a "/".
  expect_identical(serialize_url(url, url_standard = "rfc3986",
                                 form = "normalized"),
                   c("foo:///", url[-1L]))
  # A "//" that dot removal leaves behind an authority is path data.
  dots <- c("foo:///..//h", "foo://h/..//p", "file:///..//p")
  want <- c("foo:////h", "foo://h//p", "file:////p")
  expect_identical(serialize_url(dots), want)
  expect_identical(serialize_url(dots, url_standard = "rfc3986",
                                 form = "normalized"), want)
  expect_identical(format_url(dots), want)
  expect_identical(get_clean_url(dots), want)
  expect_identical(get_clean_url(dots, url_standard = "rfc3986"), want)
})

test_that("a bare file: path names no host", {
  url <- c("file:/..//h/p", "file:/a/..//", "file:/.//h", "file:/p")
  # RFC 3986: no authority was written, so none is written back.
  for (out in list(
    serialize_url(url, url_standard = "rfc3986", form = "source"),
    serialize_url(url, url_standard = "rfc3986", form = "normalized"),
    get_clean_url(url, url_standard = "rfc3986"),
    get_clean_url(url, url_standard = "rfc3986", scheme_acceptance = "web")
  )) {
    expect_identical(out, url)
  }
  # WHATWG: a `file:` URL always has a host, here the empty one, and the "//"
  # that dot removal leaves is path data behind it.
  want <- c("file:////h/p", "file:////", "file:////h", "file:///p")
  for (out in list(serialize_url(url), format_url(url), get_clean_url(url),
                   get_clean_url(url, scheme_acceptance = "web"))) {
    expect_identical(out, want)
    expect_identical(pnh_authority(out), rep("", 4L))
  }
})

# Every hostless scheme, and none, against every shape that can leave or fake
# a "//".
pnh_grid <- local({
  paths <- c(
    "/..//h/p", "/.//h/p", "/a/..//h/p", "/a/../..//h", "//..//h", "/x//h",
    "a/..//h", "./", "..//h", "/..//..//h", "/%2e%2e//h/p", "/.//", "/..///h",
    "/a//../..//h", "/../", "/a/.//", "/./.././/h?x#y", "/..//h:80/p",
    "/..//u@h/", "/..//index.html", "/.//?q", "/", "/..//a/../h/"
  )
  as.vector(outer(c("foo:", "urn:", "file:", "http:", ""), paths, paste0))
})

# Each distinct output of `url` over the option sets `sets`, beside its input.
pnh_outputs <- function(url, sets, fixed, serialized) {
  built <- lapply(seq_len(nrow(sets)), function(i) {
    set <- as.list(sets[i, ])
    if (identical(set$path_normalization, "standard")) {
      set$path_normalization <- NULL
      set$profile <- NULL
      set$url_standard <- "rfc3986"
    }
    do.call(get_clean_url, c(list(url), set, fixed))
  })
  out <- unlist(c(serialized, built))
  rows <- unique(data.frame(url = rep(url, length(out) / length(url)), out))
  rows[!is.na(rows$out), ]
}

# The outputs that show an authority their input did not write. The input's own
# is read by the same expression: these inputs have none, or (`foo://..//h`)
# one they spelled.
pnh_gained <- function(rows, allow_empty = FALSE) {
  before <- pnh_authority(rows$url)
  after <- pnh_authority(rows$out)
  empty <- allow_empty & !is.na(after) & after == ""
  paste(rows$url, "->", rows$out)[is.na(before) & !is.na(after) & !empty]
}

# The same, asked of the parser: a host where the input wrote no authority.
pnh_host_found <- function(rows, ...) {
  hostless <- rows[is.na(pnh_authority(rows$url)), ]
  host <- safe_parse_urls(hostless$out, ...)$host
  paste(hostless$url, "->", hostless$out)[!is.na(host)]
}

pnh_options <- list(
  scheme_acceptance = c("general", "web"),
  protocol_handling = c("keep", "none", "strip", "https"),
  trailing_slash_handling = c("none", "keep", "strip"),
  index_page_handling = c("keep", "strip")
)

test_that("no option set makes a path name a host under rfc3986", {
  skip_on_cran() # the option grid takes seconds, not milliseconds
  sets <- do.call(expand.grid, c(pnh_options, list(
    path_normalization = c("standard", "none", "dot_segments",
                           "collapse_slashes", "both"),
    profile = "rfc-syntax", stringsAsFactors = FALSE
  )))
  rows <- pnh_outputs(
    pnh_grid, sets, list(query_handling = "keep"),
    list(serialize_url(pnh_grid, url_standard = "rfc3986", form = "source"),
         serialize_url(pnh_grid, url_standard = "rfc3986", form = "normalized"))
  )
  expect_identical(pnh_gained(rows), character())
  expect_identical(pnh_host_found(rows, url_standard = "rfc3986"), character())
})

test_that("no option set makes a path name a host under whatwg", {
  skip_on_cran()
  # `http:` always has a host under whatwg, and `file:` an empty one.
  url <- pnh_grid[!startsWith(pnh_grid, "http:")]
  sets <- do.call(expand.grid, c(pnh_options, list(
    path_normalization = c("dot_segments", "both"), stringsAsFactors = FALSE
  )))
  rows <- pnh_outputs(
    url, sets, list(query_handling = "keep"),
    list(serialize_url(url), format_url(url))
  )
  expect_identical(pnh_gained(rows, startsWith(rows$url, "file:")), character())
  expect_identical(pnh_host_found(rows), character())
})
