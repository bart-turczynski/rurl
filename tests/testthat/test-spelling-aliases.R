# Exported names are US English; a British spelling is accepted as an alias
# (SEOR-qwomlgjd, SEOR-oytkybis).
#
# The first block pins the `path_normalization` behavior of the three functions
# that take it: by name, and in get_clean_url() by position too, so that a
# signature change cannot silently shift an existing call.

.pn_url <- "http://example.com//a/./b/../c"

# Each mode's expected path and clean URL for `.pn_url` on the arm that
# offers every value, `profile = "rfc-syntax"`.
.pn_expected <- list(
  none = list(path = "//a/./b/../c", clean = "http://example.com//a/./b/../c"),
  collapse_slashes = list(
    path = "/a/./b/../c", clean = "http://example.com/a/./b/../c"
  ),
  dot_segments = list(path = "//a/c", clean = "http://example.com//a/c"),
  both = list(path = "/a/c", clean = "http://example.com/a/c")
)
# Under the default whatwg (ADR 0020 D4a) the parsed path is always the WHATWG
# path (dot segments removed by the path state); "both" collapses slashes in
# clean_url only, and "none" / "collapse_slashes" are an error.
.pn_expected_whatwg <- list(
  dot_segments = list(path = "//a/c", clean = "http://example.com//a/c"),
  both = list(path = "//a/c", clean = "http://example.com/a/c")
)

# The formals of get_clean_url() as they stood before the alias was added. A new
# formal may only be appended after these, never inserted among them.
.pn_formals_before <- c(
  "url", "protocol_handling", "www_handling", "source", "case_handling",
  "trailing_slash_handling", "index_page_handling", "path_normalization",
  "scheme_relative_handling", "subdomain_levels_to_keep", "host_encoding",
  "path_encoding", "query_handling", "params_keep", "params_drop",
  "params_case_sensitive", "sort_params", "empty_param_handling",
  "decode_plus", "port_handling", "scheme_policy", "scheme_acceptance",
  "url_standard", "engine", "profile", "credential_handling"
)

test_that("pin: get_clean_url() keeps its formals, the alias last", {
  expect_named(
    formals(get_clean_url), c(.pn_formals_before, "path_normalisation")
  )
  expect_null(formals(get_clean_url)$path_normalisation)
})

test_that("pin: path_normalization by name", {
  rs <- "rfc-syntax"
  for (mode in names(.pn_expected)) {
    want <- .pn_expected[[mode]]
    expect_identical(
      get_clean_url(.pn_url, path_normalization = mode, profile = rs),
      want$clean
    )
    expect_identical(
      safe_parse_url(.pn_url, path_normalization = mode, profile = rs)$path,
      want$path
    )
    expect_identical(
      safe_parse_urls(.pn_url, path_normalization = mode, profile = rs)$path,
      want$path
    )
  }
  # The default whatwg arm.
  for (mode in names(.pn_expected_whatwg)) {
    want <- .pn_expected_whatwg[[mode]]
    expect_identical(
      get_clean_url(.pn_url, path_normalization = mode), want$clean
    )
    expect_identical(
      safe_parse_url(.pn_url, path_normalization = mode)$path, want$path
    )
    expect_identical(
      safe_parse_urls(.pn_url, path_normalization = mode)$clean_url, want$clean
    )
  }
  expect_identical(get_path(.pn_url),
                   .pn_expected_whatwg$dot_segments$path)
  for (mode in c("none", "collapse_slashes")) {
    expect_error(get_clean_url(.pn_url, path_normalization = mode),
                 "governs `path_normalization`")
    expect_error(safe_parse_urls(.pn_url, path_normalization = mode),
                 "governs `path_normalization`")
  }
})

test_that("pin: get_clean_url() takes its options by position", {
  expect_identical(
    get_clean_url(
      .pn_url, "keep", "none", "all", "lower_host", "none", "keep", "both"
    ),
    .pn_expected$both$clean
  )
  # Every formal after `url` at its default, but for the two set here.
  cred <- "http://u:pw@example.com//a/./b/../c"
  clean <- function(credentials) {
    args <- lapply(formals(get_clean_url)[.pn_formals_before[-1L]], eval)
    args$path_normalization <- "both"
    args$credential_handling <- credentials
    do.call(get_clean_url, c(list(cred), unname(args)))
  }
  expect_identical(clean("reject"), NA_character_)
  expect_identical(clean("strip"), .pn_expected$both$clean)
})

# --- serialise_url() --------------------------------------------------------

test_that("serialise_url() is serialize_url()", {
  expect_identical(serialise_url, serialize_url)
  expect_true("serialise_url" %in% getNamespaceExports("rurl"))
})

# --- path_normalisation -----------------------------------------------------

# Calls `fn_name` with `url` and the extra named arguments in `args`.
.pn_call <- function(fn_name, url, args) {
  do.call(get(fn_name, envir = asNamespace("rurl")), c(list(url), args))
}

.pn_functions <- c("get_clean_url", "safe_parse_url", "safe_parse_urls")

test_that("path_normalisation alone equals path_normalization alone", {
  for (fn_name in .pn_functions) {
    for (mode in names(.pn_expected)) {
      # A value the default whatwg cannot honor errors under either spelling.
      as_value <- function(args) {
        tryCatch(.pn_call(fn_name, .pn_url, args),
                 error = function(e) conditionMessage(e))
      }
      expect_identical(
        as_value(list(path_normalisation = mode)),
        as_value(list(path_normalization = mode)),
        label = paste(fn_name, mode)
      )
    }
  }
  # And it takes effect: "both" collapses clean_url's slashes.
  expect_identical(
    get_clean_url(.pn_url, path_normalisation = "both"),
    .pn_expected_whatwg$both$clean
  )
})

test_that("an abbreviated alias value resolves like the US spelling", {
  for (fn_name in .pn_functions) {
    expect_identical(
      .pn_call(fn_name, .pn_url, list(path_normalisation = "dot")),
      .pn_call(fn_name, .pn_url, list(path_normalization = "dot")),
      label = fn_name
    )
  }
})

test_that("supplying both spellings is an error naming both", {
  for (fn_name in .pn_functions) {
    for (pair in list(c("both", "both"), c("none", "dot_segments"))) {
      expect_error(
        .pn_call(fn_name, .pn_url, list(
          path_normalization = pair[[1]], path_normalisation = pair[[2]]
        )),
        "`path_normalization`.*`path_normalisation`",
        label = paste(fn_name, toString(pair))
      )
    }
  }
})

test_that("the alias counts as supplied in the url_standard conflict check", {
  # "none" conflicts with whatwg (which resolves dot segments); the US
  # spelling errors, so the alias must too rather than slip past as missing.
  for (fn_name in .pn_functions) {
    expect_error(
      .pn_call(fn_name, .pn_url, list(
        path_normalization = "none", url_standard = "whatwg"
      )),
      "governs `path_normalization`",
      label = paste(fn_name, "US")
    )
    expect_error(
      .pn_call(fn_name, .pn_url, list(
        path_normalisation = "none", url_standard = "whatwg"
      )),
      "governs `path_normalization`",
      label = paste(fn_name, "alias")
    )
    expect_identical(
      .pn_call(fn_name, .pn_url, list(
        path_normalisation = "dot_segments", url_standard = "whatwg"
      )),
      .pn_call(fn_name, .pn_url, list(
        path_normalization = "dot_segments", url_standard = "whatwg"
      )),
      label = paste(fn_name, "compatible")
    )
  }
})

test_that("the alias overrides a profile like the US spelling", {
  # rfc-syntax preserves dot segments; an explicit knob overrides it.
  for (fn_name in c("get_clean_url", "safe_parse_url", "safe_parse_urls")) {
    via_alias <- .pn_call(fn_name, .pn_url, list(
      profile = "rfc-syntax", path_normalisation = "both"
    ))
    expect_identical(
      via_alias,
      .pn_call(fn_name, .pn_url, list(
        profile = "rfc-syntax", path_normalization = "both"
      )),
      label = fn_name
    )
    expect_false(identical(
      via_alias,
      .pn_call(fn_name, .pn_url, list(profile = "rfc-syntax"))
    ), label = fn_name)
  }
})

test_that("url_profile() accepts the alias as a knob override", {
  # rfc-syntax is the profile that lets an explicit path_normalization through.
  via_alias <- url_profile("rfc-syntax", path_normalisation = "both")
  expect_identical(
    via_alias, url_profile("rfc-syntax", path_normalization = "both")
  )
  expect_identical(via_alias$path_normalization, "both")
  expect_true(via_alias$customized)
  expect_error(
    url_profile(
      "seo", path_normalization = "both", path_normalisation = "both"
    ),
    "`path_normalization`.*`path_normalisation`"
  )
})

test_that("a resolved address takes the alias", {
  expect_identical(
    resolve_clean("x/./y", "http://example.com//a/",
                  path_normalisation = "both"),
    resolve_clean("x/./y", "http://example.com//a/",
                  path_normalization = "both")
  )
  expect_error(
    resolve_clean(
      "x", "http://example.com/", url_standard = "whatwg",
      path_normalisation = "none"
    ),
    "governs `path_normalization`"
  )
})
