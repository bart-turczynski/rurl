# A WHATWG profile checks an explicit governed knob as a direct call does
# (ADR 0020 D4a, #62). test-cleaning-options-keep-columns.R pins that the
# accepted values shape clean_url only.

pgk_profiles <- c("whatwg", "browser", "seo", "canonical")
pgk_refused <- list(
  list(path_normalization = "none"),
  list(path_normalization = "collapse_slashes"),
  list(case_handling = "keep")
)
pgk_calls <- list(
  safe_parse_url = function(...) safe_parse_url("http://h.com/a//b", ...),
  safe_parse_urls = function(...) safe_parse_urls("http://h.com/a//b", ...),
  get_clean_url = function(...) get_clean_url("http://h.com/a//b", ...),
  resolve_url = function(...) {
    resolve_url("b", "http://h.com/a//", output = "clean", ...)
  },
  resolve_url_empty = function(...) {
    resolve_url(character(), "http://h/", output = "clean", ...)
  },
  url_profile = function(...) url_profile(...)
)

test_that("a value the profile's standard cannot honor stops every call", {
  for (f in names(pgk_calls)) {
    for (p in pgk_profiles) {
      for (knob in pgk_refused) {
        expect_error(
          do.call(pgk_calls[[f]], c(list(profile = p), knob)),
          sprintf(
            'profile = "%s" sets url_standard = "whatwg", which governs `%s`',
            p, names(knob)
          ),
          fixed = TRUE, info = paste(f, p, names(knob), knob[[1L]])
        )
      }
    }
  }
})

test_that("an explicit url_standard is named as the setter, NULL included", {
  for (std in list("whatwg", NULL)) {
    expect_error(
      get_clean_url("http://h.com/", profile = "seo", url_standard = std,
                    path_normalization = "none"),
      paste0("^url_standard = \"whatwg\" governs `path_normalization`.*",
             "profile = \"rfc-syntax\" without `url_standard`")
    )
  }
})

test_that("a value no profile offers is refused as such", {
  for (p in pgk_profiles) {
    expect_error(
      resolve_url("b", "http://h.com/", profile = p,
                  path_normalization = "bogus", output = "clean"),
      "should be one of", info = p
    )
    expect_error(
      resolve_url("b", "http://h.com/", profile = p,
                  path_normalization = c("none", "both"), output = "clean"),
      "must be of length 1", info = p
    )
  }
})

test_that("every way out the message names works", {
  url <- "http://H.com/A//b/../c"
  clean <- function(...) get_clean_url(url, ...)
  for (p in pgk_profiles) {
    scheme <- if (p %in% c("seo", "canonical")) "https" else "http"
    expect_identical(clean(profile = p, path_normalization = "dot_segments"),
                     paste0(scheme, "://h.com/A//c"))
    expect_identical(clean(profile = p, path_normalization = "both"),
                     paste0(scheme, "://h.com/A/c"))
    expect_identical(clean(profile = p, case_handling = "lower_host"),
                     paste0(scheme, "://h.com/A//c"))
    expect_identical(clean(profile = p, case_handling = "lower"),
                     paste0(scheme, "://h.com/a//c"))
    expect_identical(clean(profile = p, case_handling = "upper"),
                     paste0(if (scheme == "https") "HTTPS" else "HTTP",
                            "://H.COM/A//C"))
  }
  expect_identical(
    clean(profile = "rfc-syntax", path_normalization = "none"), url
  )
  expect_identical(
    clean(profile = "rfc-syntax", path_normalization = "collapse_slashes"),
    "http://H.com/A/b/../c"
  )
  expect_identical(clean(profile = "rfc-syntax", case_handling = "keep"), url)
})
