# The parse options: one table, and one place that reads a public function's
# arguments (R/options.R, #45). safe_parse_url(), safe_parse_urls() and
# get_clean_url() must give one answer, or one error, to the same arguments.

opt_url <- "http://u:p@WWW.a.Example.com:80/A/../b/index.html?utm_source=1&b=2"

# get_clean_url() calls the PSL section `source`.
opt_names <- function(args) {
  names(args)[names(args) == "tld_source"] <- "source"
  args
}

# The clean URL, or the error's text. A `match.arg()` error names the argument
# in its call, so that is compared too.
opt_answer <- function(f, args) {
  tryCatch({
    out <- do.call(f, c(list(opt_url), args))
    if (is.list(out)) out$clean_url else out
  }, error = function(e) {
    called <- if (grepl("^'arg'", conditionMessage(e))) {
      sub("(source", "(tld_source", deparse(conditionCall(e))[1L], fixed = TRUE)
    }
    c("error", conditionMessage(e), called)
  })
}

expect_one_answer <- function(args) {
  want <- opt_answer(safe_parse_urls, args)
  label <- deparse1(args, collapse = "")
  expect_identical(opt_answer(safe_parse_url, args), want, label = label)
  expect_identical(opt_answer(get_clean_url, opt_names(args)), want,
                   label = label)
}

# For an option: its last value, that value's first letters, a bad one and NULL.
opt_values <- function(name) {
  option <- rurl:::.OPTIONS[[name]]
  own <- if (is.character(option)) {
    last <- option[[length(option)]]
    list(last, substr(last, 1L, 4L))
  } else {
    switch(name,
      url_standard = list("rfc3986", "rfc"),
      subdomain_levels_to_keep = list(0, -1),
      params_keep = , params_drop = list("utm_*", 1),
      engine = list("engine"),
      list(TRUE, NA)
    )
  }
  c(own, list("zzz", NULL))
}

# `missing_scheme` is the parse functions' alone (test-missing-scheme.R).
opt_public <- setdiff(
  names(rurl:::.OPTIONS), c("fixup_posture", "missing_scheme")
)

test_that("the three functions offer every option, with one default", {
  for (f in list(safe_parse_url, safe_parse_urls, get_clean_url)) {
    args <- setdiff(names(formals(f)), "missing_scheme")
    expect_setequal(sub("^source$", "tld_source", args),
                    c("url", opt_public, "profile", "path_normalisation"))
    for (name in opt_public) {
      arg <- if (name %in% args) name else "source"
      expect_identical(eval(formals(f)[[arg]])[1L],
                       rurl:::.option_default(name)[1L], label = name)
    }
  }
})

test_that("the three functions agree on one option, with and without profile", {
  for (name in opt_public) {
    for (value in opt_values(name)) {
      args <- stats::setNames(list(value), name)
      expect_one_answer(args)
      expect_one_answer(c(args, list(profile = "seo")))
      expect_one_answer(c(args, list(profile = "rfc-syntax")))
    }
  }
})

test_that("the three functions agree on two options", {
  # Two bad values apart, whose order get_clean_url() has always taken its own
  # way: it matches five of its arguments before anything else.
  pairs <- utils::combn(
    c("url_standard", "path_normalization", "case_handling", "www_handling",
      "port_handling", "query_handling", "scheme_policy"), 2L,
    simplify = FALSE
  )
  for (pair in pairs) {
    for (value in opt_values(pair[2L])) {
      expect_one_answer(
        stats::setNames(list(opt_values(pair[1L])[[1L]], value), pair)
      )
    }
  }
  expect_one_answer(list(path_normalisation = "both"))
  expect_one_answer(list(path_normalisation = "both", profile = "seo"))
  expect_one_answer(
    list(path_normalisation = "both", path_normalization = "both")
  )
})

test_that("unread arguments are evaluated in the function's own order", {
  # So the first of two that fail, or warn, does not depend on `.OPTIONS`.
  fails <- function(why) stop(why)
  for (f in list(safe_parse_url, safe_parse_urls, get_clean_url)) {
    expect_error(f(opt_url, host_encoding = fails("later"),
                   subdomain_levels_to_keep = fails("first")), "first")
  }
  expect_error(get_clean_url(fails("no url"), profile = "seo",
                             case_handling = "keep"), "no url")
})

test_that("an accessor evaluates nothing after the option that fails", {
  read <- new.env()
  note <- function(name, value) {
    read$names <- c(read$names, name)
    value
  }
  expect_error(get_user(opt_url, scheme_policy = note("policy", "infer"),
                        protocol_handling = note("protocol", "bad")), "'arg'")
  expect_identical(read$names, "protocol")
  expect_error(
    get_parse_verdicts(opt_url, url_standard = "bad",
                       protocol_handling = "bad"),
    "keep.+none.+strip"
  )
})

test_that("an argument a wrapper passes on counts as its caller gave it", {
  # `case_handling = "keep"` conflicts with the standard, if it is supplied. A
  # wrapper's own default is a value like any other.
  for (f in list(safe_parse_url, safe_parse_urls, get_clean_url)) {
    through <- function(case = "keep", ...) {
      f(opt_url, case_handling = case, ...)
    }
    twice <- function(...) through(...)
    expect_error(through(), "governs `case_handling`")
    expect_error(twice("keep"), "governs `case_handling`")
    expect_no_error(twice("lower_host", host_encoding = "idna"))
    # An argument it left out is missing in the function too.
    left_out <- function(case) f(opt_url, case_handling = case)
    expect_error(left_out(), "\"case\" is missing")
    # A supplied option overrides the profile's.
    seo <- function(www) f(opt_url, www_handling = www, profile = "seo")
    out <- seo("none")
    out <- if (is.list(out)) out$clean_url else out
    expect_match(out, "https://www.a", fixed = TRUE)
  }
})

test_that("an error names the option as the function calls it", {
  call_of <- function(expr) {
    deparse(conditionCall(tryCatch(expr, error = identity)))
  }
  expect_identical(call_of(safe_parse_url("x", www_handling = "zzz")),
                   "match.arg(www_handling)")
  expect_identical(call_of(get_clean_url("x", source = "zzz")),
                   "match.arg(source)")
  expect_error(rurl:::.parse_options(no_such_option = 1))
})
