# The options of a call beyond those in the argument list, and what the older
# option names still do (#106, design/prd/simpler-options.md, section 6).
#
# Every public function that reads URLs has `...` right after its input, so that
# each option has to be named. Behind it stand the function's rare options, and
# the names that rurl 3.1.0 used. `.OLD_OPTIONS` says for each of those what a
# call with it does; everything else here is the wording of the advice.
#
# get_clean_url(), safe_parse_url() and safe_parse_urls() keep every older
# option. They are read by `.caller_args()` (R/options.R), not here.

# What an older name does, by function: "stop" for one that can't change the
# answer, "warn" for one that has a better way now, and "silent" for one that a
# package on CRAN passes. The next major release removes all of them.
.OLD_OPTIONS <- list(
  protocol_handling = list(
    stop = c(
      "get_host", "get_path", "get_domain", "get_parse_status",
      "get_subdomain", "get_scheme", "get_port", "get_query", "get_fragment",
      "get_user", "get_password", "get_userinfo"
    ),
    silent = "get_parse_verdicts"
  ),
  www_handling = list(
    stop = c("get_host", "get_domain", "get_parse_status", "get_subdomain")
  ),
  subdomain_levels_to_keep = list(
    stop = c("get_host", "get_domain", "get_parse_status")
  ),
  case_handling = list(stop = c("get_host", "get_path")),
  trailing_slash_handling = list(stop = "get_path"),
  index_page_handling = list(stop = "get_path"),
  path_normalization = list(stop = "get_path"),
  path_normalisation = list(stop = "get_path"),
  engine = list(stop = "get_host"),
  source = list(
    stop = "get_host",
    warn = c("get_domain", "get_subdomain", "get_tld", "get_parse_status")
  ),
  scheme_policy = list(
    warn = c(
      "check_hosts", "check_schemes", "is_valid_host", "get_domain",
      "get_fragment", "get_host", "get_host_type", "get_mailto_recipients",
      "get_parse_status", "get_password", "get_path", "get_port", "get_query",
      "get_scheme", "get_scheme_class", "get_subdomain", "get_tld", "get_user",
      "get_userinfo"
    ),
    silent = c("get_parse_verdicts", "get_url_diagnostics")
  ),
  scheme_relative_handling = list(
    warn = c("get_scheme", "get_url_diagnostics"),
    silent = "get_parse_verdicts"
  ),
  standard = list(warn = "url_key_policy", silent = "serialize_url"),
  query_handling = list(warn = "get_query"),
  form = list(warn = "resolve_url"),
  output = list(silent = "resolve_url")
)

# The rare options of a function that has more of them than
# `scheme_acceptance`, which every function that reads URLs takes.
.RARE_OPTIONS <- list(
  get_domain = c("scheme_acceptance", "engine"),
  get_subdomain = c("scheme_acceptance", "engine"),
  get_tld = c("scheme_acceptance", "engine"),
  get_query = c(
    "query", "params_keep", "params_drop", "params_case_sensitive",
    "sort_params", "empty_param_handling", "decode_plus", "scheme_acceptance"
  ),
  serialize_url = "engine",
  resolve_url = character(),
  url_key_policy = character()
)

# The options that got a new name.
.NEW_NAMES <- c(source = "tld_source", standard = "url_standard")

# What the old names in a call of `fn` do: a character vector by name.
.old_option_does <- function(fn) {
  does <- lapply(.OLD_OPTIONS, function(what) {
    names(what)[vapply(what, function(fns) fn %in% fns, NA)]
  })
  unlist(does[lengths(does) > 0L])
}

# The options that stand in the argument list of `fn` behind its `...`.
.shown_options <- function(fn) {
  formal <- names(formals(get(fn, envir = topenv())))
  formal[seq_along(formal) > match("...", formal)]
}

# --- Reading a call -----------------------------------------------------------

# The finished options of a call of `fn` that returns a parsed part: `dots` is
# its list(...), and `...` are its own arguments that are parse options.
.call_options <- function(fn, dots, ...) {
  do.call(.parse_options, .call_args(fn, dots, ...))
}

# The same as a list of arguments, for a function that reads some itself. An
# option whose value is NULL is as good as left out. `beside` are arguments of
# `fn` that are no parse options; the advice repeats them.
.call_args <- function(fn, dots, ..., beside = list()) {
  own <- list(...)
  does <- .old_option_does(fn)
  rare <- .if_null(.RARE_OPTIONS[[fn]], "scheme_acceptance")
  .check_dot_names(
    dots, fn, .shown_options(fn), rare, names(does),
    .TIDY_INSTEAD[c("scheme_policy", "scheme_relative_handling", "standard")]
  )
  dots <- .with_whole_words(dots[!vapply(dots, is.null, NA)])
  does <- does[names(does) %in% names(dots)]
  named <- .named_options(fn, c(own, beside))
  if ("stop" %in% does) {
    .refuse_old_option(fn, names(does)[does == "stop"], dots, named)
  }
  for (old in intersect(names(dots), names(.NEW_NAMES))) {
    .check_one_name(old, own)
  }
  if (all(c("query", "query_handling") %in% names(dots))) {
    stop(
      "`query_handling` is the old name of `query`. Use `query` alone.",
      call. = FALSE
    )
  }
  .check_missing_scheme(c(own["missing_scheme"], dots))
  for (old in names(does)[does == "warn"]) {
    .warn_old_option(old, .advice(old, dots, named))
  }
  dots <- .with_new_names(dots)
  c(own[setdiff(names(own), names(dots))], dots)
}

# `dots` with the value of each older option as the whole word that it stands
# for: `match.arg()` takes "i" for "infer", and the advice depends on the word.
.with_whole_words <- function(dots) {
  can <- c(.OPTIONS[vapply(.OPTIONS, is.character, NA)], list(
    source = .OPTIONS$tld_source, form = c("source", "normalized"),
    path_normalisation = .OPTIONS$path_normalization
  ))
  for (name in intersect(names(dots), names(can))) {
    value <- .first_choice(dots[[name]], can[[name]])
    whole <- if (is.character(value) && length(value) == 1L) {
      pmatch(value, can[[name]])
    }
    dots[[name]] <- if (length(whole) == 1L && !is.na(whole)) {
      can[[name]][[whole]]
    } else {
      value
    }
  }
  dots
}

# The arguments among `own` that the call gives a value of its own, as far as
# their values tell.
.named_options <- function(fn, own) {
  default <- formals(get(fn, envir = topenv()))
  # `match.arg()` has already read a list of choices as its first one.
  same <- vapply(names(own), function(name) {
    usual <- eval(default[[name]])
    identical(own[[name]], usual) || identical(own[[name]], usual[1L])
  }, NA)
  own[!same]
}

# An error if the call names an option and its old name: two answers to one
# question.
.check_one_name <- function(old, own) {
  new <- .NEW_NAMES[[old]]
  value <- own[[new]]
  default <- .OPTIONS[[new]]
  if (is.null(value) || identical(value, default) ||
        (!is.character(default) && identical(value, default$default))) {
    return(invisible(NULL))
  }
  stop(
    "`", old, "` is the old name of `", new, "`. Use `", new, "` alone.",
    call. = FALSE
  )
}

# The options that `missing_scheme` replaces: each decides about one of the two
# strings without a scheme, `example.com/a` and `//example.com/a`. An error if
# the options in `given` hold it and one of them (#105).
.MISSING_SCHEME_REPLACES <- c("scheme_policy", "scheme_relative_handling")

.check_missing_scheme <- function(given) {
  both <- intersect(.MISSING_SCHEME_REPLACES, names(given))
  if (length(both) > 0L &&
        !is.null(.validate_missing_scheme(given[["missing_scheme"]]))) {
    stop(
      "Use `missing_scheme` without `", both[[1L]], "`: it decides about ",
      "`example.com/a` and `//example.com/a` alike.",
      call. = FALSE
    )
  }
}

# The standard that a call of serialize_url() or url_key_policy() names; `named`
# says whether it does so under the new name. NULL means "whatwg" there, as
# everywhere (ADR 0020 D4). Under the old name, `standard`, it stays an error:
# a string or a key is written in the standard it names (RURL-ouorolhb). Both
# standards, the older default that a wrapper may pass on, and a shortened name
# work as they did with `match.arg()`.
.named_standard <- function(fn, dots, url_standard, named) {
  if ("standard" %in% names(dots) && is.null(dots[["standard"]]) &&
        !named) {
    stop(
      "`standard` must be named; NULL is not accepted. ",
      "Pass url_standard = \"whatwg\" or \"rfc3986\".",
      call. = FALSE
    )
  }
  if (named && !is.null(dots[["standard"]])) {
    stop(
      "`standard` is the old name of `url_standard`. Use `url_standard` alone.",
      call. = FALSE
    )
  }
  args <- .call_args(fn, dots)
  value <- if (named) url_standard else args[["url_standard"]]
  if (identical(value, c("whatwg", "rfc3986"))) {
    value <- "whatwg"
  }
  if (is.character(value) && length(value) == 1L) {
    short <- pmatch(value, .url_standard_choices)
    if (!is.na(short)) {
      value <- .url_standard_choices[[short]]
    }
  }
  .validate_url_standard(value)
}

# --- The advice ---------------------------------------------------------------

# A warning that names an old option and what to write instead. rurl's own code
# uses no old name, so a user sees this for their own call only.
.warn_old_option <- function(old, advice) {
  what <- if (old %in% names(.NEW_NAMES)) "The old name" else {
    paste0("`", old, "`")
  }
  warning(warningCondition(
    paste(advice, what, "stops working in rurl 5.0.0."),
    old = old, package = "rurl", class = "deprecatedWarning", call = NULL
  ))
}

# What to write in place of the old option `old`, which still works. `dots` are
# the options behind `...` and `own` the others that the call names.
.advice <- function(old, dots, own) {
  if (old %in% names(.NEW_NAMES)) {
    return(paste0("`", old, "` is now called `", .NEW_NAMES[[old]], "`."))
  }
  switch(old,
    query_handling = .query_advice(dots, own),
    form = .form_advice(dots, own),
    .scheme_advice(old, dots)
  )
}

# The `missing_scheme` that comes closest to the older pair, or NULL.
.closest_missing_scheme <- function(dots) {
  relative <- dots[["scheme_relative_handling"]]
  if (.is_word(relative, c("http", "https"))) {
    return(relative[[1L]])
  }
  if (.is_word(dots[["scheme_policy"]], "infer")) "http"
}

.is_word <- function(value, words) {
  is.character(value) && length(value) == 1L && value %in% words
}

.scheme_advice <- function(old, dots) {
  scheme <- .closest_missing_scheme(dots)
  if (is.null(scheme)) {
    return(paste0(
      "Leave `", old, "` out: without it, no scheme is added to an address."
    ))
  }
  paste0(
    "In place of `", old, "`, use `missing_scheme = \"", scheme, "\"`. It ",
    "reads `example.com/a` and `//example.com/a` alike, both with ", scheme,
    "."
  )
}

.query_advice <- function(dots, own) {
  word <- dots[["query_handling"]]
  keeps <- !is.null(dots[["params_keep"]])
  drops <- !is.null(dots[["params_drop"]])
  if (.is_word(word, "filter") && keeps) {
    clean <- intersect(names(dots), names(formals(get_clean_url)))
    clean <- setdiff(clean, c(.MISSING_SCHEME_REPLACES, "scheme_acceptance"))
    kept <- c(.kept_options(dots[setdiff(names(dots), clean)]), own)
    return(paste0(
      "`query_handling = \"filter\"` with `params_keep` has no new name in ",
      "get_query(). Use ", .on_clean_url("get_query", dots[clean], kept), "."
    ))
  }
  if (.is_word(word, "filter")) {
    return("In place of `query_handling`, use `query = \"drop_trackers\"`.")
  }
  if (.is_word(word, "allow") && keeps) {
    return(paste0(
      "Leave `query_handling` ", if (drops) "and `params_drop` ", "out: ",
      "`params_keep` alone keeps only the parameters in it."
    ))
  }
  if (.is_word(word, c("allow", "drop"))) {
    idle <- .idle_with(dots, c(
      "params_keep", "params_drop", "params_case_sensitive", "sort_params",
      "empty_param_handling", "decode_plus"
    ))
    return(paste0(
      "In place of `query_handling`, use `query = \"drop\"`",
      if (length(idle) > 0L) paste(" without", idle), "."
    ))
  }
  idle <- .idle_with(
    dots, c("params_keep", "params_drop", "params_case_sensitive")
  )
  paste0(
    "Leave ", paste(c("`query_handling`", idle), collapse = " and "),
    " out: every parameter stays then."
  )
}

# Those of `options` that the call names, for the advice: they have nothing left
# to do beside the new option, which stops on them.
.idle_with <- function(dots, options) {
  idle <- intersect(options, names(dots))
  if (length(idle) > 0L) paste0("`", idle, "`", collapse = " and ")
}

.form_advice <- function(dots, own) {
  if (!.is_word(dots[["form"]], "normalized") ||
        !identical(own[["url_standard"]], "rfc3986")) {
    return("Leave `form` out: it changes nothing here.")
  }
  paste0(
    "In place of `form`, use ",
    .code_call(
      "serialize_url", .code_call("resolve_url", c("link", "page"), own),
      c(own, list(form = "normalized"))
    ), "."
  )
}

# --- The names that stop ------------------------------------------------------

# What a function returns, for the advice.
.RETURNS <- c(
  get_host = "host", get_path = "path", get_domain = "domain",
  get_parse_status = "status", get_subdomain = "subdomain",
  get_scheme = "scheme", get_port = "port", get_query = "query",
  get_fragment = "fragment", get_user = "user name", get_password = "password",
  get_userinfo = "user name and password"
)

# The value of each refused option that asks for what the function gives
# anyway. An option that isn't here never changed the answer.
.asks_nothing <- function(fn, name, value) {
  plain <- switch(name,
    protocol_handling = if (fn == "get_scheme") "keep",
    www_handling = "none",
    subdomain_levels_to_keep = "",
    case_handling =
      c("lower_host", if (fn == "get_host") "lower" else "keep"),
    trailing_slash_handling = "none",
    index_page_handling = "keep",
    path_normalization = , path_normalisation = "dot_segments"
  )
  is.null(plain) || length(value) != 1L || value %in% plain
}

# Stop on the options `refused`, old ones that can't change what `fn` returns.
# Where a value asks for something else, the message names the call that gives
# it, with the other options of this call.
.refuse_old_option <- function(fn, refused, dots, own) {
  idle <- vapply(refused, function(name) {
    .asks_nothing(fn, name, dots[[name]])
  }, NA)
  name <- c(refused[!idle], refused)[[1L]]
  start <- paste0("`", name, "` is not an option of ", fn, "()")
  if (all(idle)) {
    stop(
      start, ". Leave it out: ",
      if (.asks_nothing(fn, name, "?")) {
        paste0("it can't change the ", .RETURNS[[fn]], ".")
      } else {
        "it changes nothing here."
      },
      call. = FALSE
    )
  }
  kept <- c(.kept_options(dots[setdiff(names(dots), refused)]), own)
  stop(
    start, ", which returns the ", .RETURNS[[fn]], " as the URL has it. Use ",
    .replacing_call(fn, dots[refused[!idle]], kept), ".",
    call. = FALSE
  )
}

# The call that gives what the refused options in `asked` ask for. The letter
# case is changed afterwards, a path that keeps its `..` comes from the profile
# that has one, and everything else from the clean URL. `kept` are the options
# of the call that `fn` still takes.
.replacing_call <- function(fn, asked, kept) {
  names(asked) <- sub("^path_normal.*", "path_normalization", names(asked))
  if (.is_word(asked[["protocol_handling"]], "none")) {
    # NA for a scheme that the URL doesn't have, so none is supplied.
    asked[["protocol_handling"]] <- NULL
    kept[["missing_scheme"]] <- NULL
  }
  case <- asked[["case_handling"]]
  dots_kept <- c("none", "collapse_slashes")
  as_written <- c(
    if (.is_word(asked[["path_normalization"]], dots_kept)) {
      asked["path_normalization"]
    },
    if (.is_word(case, "keep")) asked["case_handling"]
  )
  clean <- asked[setdiff(names(asked), c("case_handling", names(as_written)))]
  call <- .on_clean_url(fn, clean, kept, as_written)
  if (.is_word(case, c("lower", "upper"))) {
    call <- .code_call(paste0("to", case), call)
  }
  call
}

# The call of `fn` on the clean URL that the options in `clean` make, or on `x`
# itself if there are none. `as_written` are options that only the profile
# "rfc-syntax" has: safe_parse_urls() then stands in for `fn`.
.on_clean_url <- function(fn, clean, kept, as_written = list()) {
  profile <- if (length(as_written) > 0L) {
    kept$url_standard <- NULL
    c(list(profile = "rfc-syntax"), as_written)
  }
  x <- "x"
  if (length(clean) > 0L) {
    if (!is.null(kept$missing_scheme)) {
      x <- .code_call(
        "serialize_url", x, kept[c("missing_scheme", "url_standard")]
      )
      kept$missing_scheme <- NULL
    }
    section <- kept["tld_source"]
    names(section) <- "source"
    x <- .code_call(
      "get_clean_url", x, c(clean, profile, section, kept["url_standard"])
    )
  }
  if (is.null(profile)) {
    return(.code_call(fn, x, kept))
  }
  paste0(
    .code_call("safe_parse_urls", x, c(profile, kept)), "$", .RETURNS[[fn]]
  )
}

# The options in `dots` that work as they stand, under their new names.
.kept_options <- function(dots) {
  scheme <- .closest_missing_scheme(dots)
  dots <- .with_new_names(dots)
  c(
    dots[setdiff(names(dots), .MISSING_SCHEME_REPLACES)],
    if (!is.null(scheme)) list(missing_scheme = scheme)
  )
}

.with_new_names <- function(dots) {
  old <- names(dots) %in% names(.NEW_NAMES)
  names(dots)[old] <- .NEW_NAMES[names(dots)[old]]
  dots
}

# A call as R code: `first` as it stands, then the options that have a value.
.code_call <- function(fn, first, options = list()) {
  options <- options[!vapply(options, is.null, NA)]
  code <- vapply(options, function(value) {
    if (is.character(value)) .as_r_code(value) else deparse1(value)
  }, "")
  code[names(options) == "engine"] <- "engine"
  paste0(
    fn, "(", toString(c(first, sprintf("%s = %s", names(options), code))), ")"
  )
}

# --- resolve_url() ------------------------------------------------------------

# An error for what stands behind `...` of resolve_url(), unless it is one of
# the two old names that still work. Up to 3.1.0 a clean URL was the default
# there and the options of get_clean_url() shaped it, so the error names the
# call that cleans the resolved address (#105, #106). `own` are the options in
# the argument list that the call names.
.check_resolve_dots <- function(dots, own) {
  cleaning <- setdiff(names(.OPTIONS), c("fixup_posture", "url_standard"))
  cleaning <- c(cleaning, "source", "profile", "path_normalisation")
  .check_dot_names(
    dots, "resolve_url", "url_standard", character(),
    c("form", "output", cleaning)
  )
  dots <- .with_whole_words(dots[!vapply(dots, is.null, NA)])
  output <- dots[["output"]]
  clean <- .is_word(output, "clean")
  if (!clean && !is.null(output) && !.is_word(output, "serialized") &&
        !identical(output, c("serialized", "clean"))) {
    stop(
      "`output` takes only \"serialized\", which resolve_url() always gives. ",
      "Leave it out.",
      call. = FALSE
    )
  }
  asked <- dots[names(dots) %in% cleaning]
  if (clean || length(asked) > 0L) {
    .refuse_cleaning(asked, own)
  }
  if (!is.null(dots[["form"]])) {
    .warn_old_option("form", .form_advice(dots, own))
  }
}

.refuse_cleaning <- function(asked, own) {
  name <- c(names(asked), "output")[[1L]]
  page <- "page"
  if (any(names(asked) %in% c("missing_scheme", .MISSING_SCHEME_REPLACES))) {
    # A base URL without a scheme is none, so it gets one first.
    scheme <- .if_null(
      asked[["missing_scheme"]], .closest_missing_scheme(asked)
    )
    if (!is.null(scheme)) {
      page <- .code_call("serialize_url", page, list(missing_scheme = scheme))
    }
    asked <- asked[!names(asked) %in%
                     c("missing_scheme", .MISSING_SCHEME_REPLACES)]
  }
  if (.is_word(asked[["profile"]], "rfc-syntax") && is.null(own)) {
    own <- list(url_standard = "rfc3986")
  }
  names(asked)[names(asked) == "tld_source"] <- "source"
  resolved <- .code_call("resolve_url", c("link", page), own)
  standard <- if (is.null(asked[["profile"]])) own
  stop(
    "`", name, "` is not an option of resolve_url(), which returns the whole ",
    "address. Clean the result: ",
    .code_call("get_clean_url", resolved, c(asked, standard)),
    ", or tidy_url() for one tidy address per page.",
    call. = FALSE
  )
}
