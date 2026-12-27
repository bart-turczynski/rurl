# The parse options: every option with its allowed values, the named profiles,
# the rules between options and `url_standard`, and the one place that turns a
# public function's arguments into finished options (#45).
#
# To add an option, give it a row in `.OPTIONS` and an argument in the public
# functions that offer it. `safe_parse_url()`, `safe_parse_urls()` and
# `get_clean_url()` offer every row but `fixup_posture`, the last one without
# `missing_scheme` either, and need no other change: `.caller_args()` reads
# their arguments by the names in the table.

# --- url_standard selector (RURL-eqzkkohm) ------------------------------------
#
# `url_standard` is the top-level coherent-profile selector: one of the two
# governed standards, "whatwg" by default; NULL is accepted and reads as
# "whatwg" (ADR 0020 D4). It is threaded through every public parse/accessor
# function and stored on `opts` for Stage A/B.
.url_standard_choices <- c("rfc3986", "whatwg")

# Final conflict matrix (PRD §5, D3; amended by ADR 0011 / RURL-sjnqhwtl). For
# each GOVERNED knob it records the value the selected profile "would choose".
# `path_identity` is the profile's path IDENTITY-normalization mode (a
# profile-internal sentinel with NO public enum equivalent) -- it is NOT a
# public argument, so it is never conflict-checked. The public presentation
# knob `path_encoding` (keep/encode/decode) is now ORTHOGONAL and un-governed:
# it layers on any profile like `host_encoding` (ADR 0011). `path_normalization`
# resolves dot segments under both profiles, so its value is "dot_segments"
# (v1 profiles do not collapse slashes, so "both" conflicts).
# `case_handling` (PRD v2 §5 D5, RURL-mevmyhxz): both profiles require
# "lower_host" -- it already matches RFC 3986 sec 6.2.2.1 and WHATWG
# scheme/host casing, and lowercases scheme+host only. "lower" also
# lowercases the path (R/parse-phases.R .apply_case_policy_vec), which
# neither spec sanctions, so it conflicts like "keep"/"upper" rather than
# being treated as a superset of "lower_host". No new casing logic -- this
# is a conflict-matrix entry only.
# Host IPv4 behavior is governed too, but it is not exposed as a public knob, so
# it contributes no conflict-checkable argument here.
.URL_STANDARD_PROFILES <- list(
  rfc3986 = list(
    path_identity = ".rfc3986_unreserved",
    path_normalization = "dot_segments",
    case_handling = "lower_host"
  ),
  whatwg = list(
    path_identity = ".whatwg_preserve",
    path_normalization = "dot_segments",
    case_handling = "lower_host"
  )
)

# --- validation of single values ----------------------------------------------

# Validate `url_standard` and return the standard it names. `NULL` stays
# accepted and means "whatwg" (ADR 0020 D4): the frozen pre-selector profile
# is retired, so this is the one place a `NULL` selector is read, and nothing
# downstream of a public entry point ever sees one. Any other value must be
# one of the allowed profile names, or it errors.
.validate_url_standard <- function(url_standard) {
  if (is.null(url_standard)) {
    return("whatwg")
  }
  valid <- is.character(url_standard) &&
    length(url_standard) == 1L &&
    !is.na(url_standard) &&
    url_standard %in% .url_standard_choices
  if (!valid) {
    stop(
      "url_standard must be \"whatwg\", \"rfc3986\", or NULL ",
      "(read as \"whatwg\").",
      call. = FALSE
    )
  }
  .url_standard_choices[[match(url_standard, .url_standard_choices)]]
}

# Validate the optional per-request pslr engine (RURL-mhibnqbd). NULL means the
# session-global default (unchanged behavior); otherwise it must be a
# `psl_engine` object from `pslr::psl_engine()`. Returned unchanged so callers
# store it verbatim. NOTE (process-local hazard): a psl_engine holds a C++
# external pointer that does NOT serialize across R sessions or parallel
# workers; it must be built in the process that uses it, never cached to disk
# or sent to a worker.
.validate_engine <- function(engine) {
  if (is.null(engine)) {
    return(NULL)
  }
  if (!inherits(engine, "psl_engine")) {
    stop(
      "engine must be NULL or a `psl_engine` object from ",
      "`pslr::psl_engine()`.",
      call. = FALSE
    )
  }
  engine
}

# Validate a params_keep / params_drop argument: NULL or a character vector of
# glob patterns. Returns it unchanged (NULL passes through) or errors.
.validate_param_patterns <- function(x, arg_name) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x)) {
    stop(arg_name, " must be NULL or a character vector.", call. = FALSE)
  }
  x
}

# Validate a scalar logical flag (sort_params / params_case_sensitive /
# decode_plus). Returns it unchanged or errors.
.validate_flag <- function(x, arg_name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop(arg_name, " must be a single logical (TRUE or FALSE).", call. = FALSE)
  }
  x
}

# Validate `subdomain_levels_to_keep`: NULL or a whole number, zero or more.
.validate_subdomain_levels <- function(x) {
  valid <- is.null(x) || (
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x %% 1 == 0
  )
  if (!valid) {
    stop(
      "subdomain_levels_to_keep must be NULL or a non-negative integer.",
      call. = FALSE
    )
  }
  x
}

# Validate `missing_scheme`: NULL, or the scheme to supply.
.validate_missing_scheme <- function(x) {
  can <- c("http", "https")
  if (is.null(x)) {
    return(NULL)
  }
  if (!(is.character(x) && length(x) == 1L && x %in% can)) {
    stop("missing_scheme must be NULL, \"http\" or \"https\".", call. = FALSE)
  }
  # The plain word: a name or a class on `x` would go on to `identical()`.
  can[[match(x, can)]]
}

# The options that `missing_scheme` replaces: each decides about one of the two
# strings without a scheme, `example.com/a` and `//example.com/a`.
.MISSING_SCHEME_REPLACES <- c("scheme_policy", "scheme_relative_handling")

# The valid `missing_scheme` of the public function whose frame `frame` is, or
# an error if the call names an option it replaces beside it (#105): two answers
# to one question. Ask before `match.arg()` writes to one of those, since
# `missing()` then says that the caller gave it.
.missing_scheme <- function(frame = parent.frame()) {
  value <- .validate_missing_scheme(get("missing_scheme", envir = frame))
  if (is.null(value)) {
    return(NULL)
  }
  has <- vapply(
    .MISSING_SCHEME_REPLACES, exists, NA, envir = frame, inherits = FALSE
  )
  named <- Filter(
    function(name) !eval(call("missing", as.name(name)), frame),
    .MISSING_SCHEME_REPLACES[has]
  )
  if (length(named) > 0L) {
    stop(
      "Use `missing_scheme` without `", named[[1L]], "`: it decides about ",
      "`example.com/a` and `//example.com/a` alike.",
      call. = FALSE
    )
  }
  value
}

# The value of an option that has a new name, `new`, and still takes its old
# one, `old`: both are arguments of the public function whose frame `frame` is,
# and a call names one of them (#105).
.renamed <- function(new, old, frame = parent.frame()) {
  given <- function(name) !eval(call("missing", as.name(name)), frame)
  # NULL, the default of an old name, is as good as left out beside the new one.
  if (!given(old) || (given(new) && is.null(get(old, envir = frame)))) {
    return(get(new, envir = frame))
  }
  if (given(new)) {
    stop(
      "`", old, "` is the old name of `", new, "`. Use `", new, "` alone.",
      call. = FALSE
    )
  }
  get(old, envir = frame)
}

# The standard that a call of serialize_url() or url_key_policy() names. NULL
# means "whatwg" under `url_standard`, as everywhere (ADR 0020 D4). Under the
# old name alone, `standard`, it stays an error: `match.arg()` would read it as
# the first choice, and a string or a key is written in the standard it names
# (RURL-ouorolhb). Both standards, the older default that a wrapper may pass on,
# and a shortened name work as they did with `match.arg()`.
.named_standard <- function(frame = parent.frame()) {
  value <- .renamed("url_standard", "standard", frame)
  if (is.null(value) && eval(quote(missing(url_standard)), frame) &&
        !eval(quote(missing(standard)), frame)) {
    stop(
      "`standard` must be named; NULL is not accepted. ",
      "Pass url_standard = \"whatwg\" or \"rfc3986\".",
      call. = FALSE
    )
  }
  if (identical(value, c("whatwg", "rfc3986"))) {
    return("whatwg")
  }
  if (is.character(value) && length(value) == 1L) {
    short <- pmatch(value, .url_standard_choices)
    if (!is.na(short)) {
      return(.url_standard_choices[[short]])
    }
  }
  .validate_url_standard(value)
}

# --- the options --------------------------------------------------------------

# An option that is no choice from a list: its default, and the function that
# returns a valid value (it takes the option's name too) or stops.
.checked_option <- function(default, check) {
  list(default = default, check = check)
}

# Every option `.parse_options()` takes, in the order it checks them, which
# decides the error a call with two bad values gets. A character vector holds
# the allowed values, the default first; it is matched as `match.arg()` does.
.OPTIONS <- list(
  protocol_handling = c("keep", "none", "strip", "http", "https"),
  www_handling = c("none", "strip", "add", "if_no_subdomain"),
  # The PSL section; get_clean_url() and get_host() call it `source`.
  tld_source = c("all", "private", "icann"),
  case_handling = c("lower_host", "keep", "lower", "upper"),
  trailing_slash_handling = c("none", "add", "strip"),
  index_page_handling = c("keep", "strip"),
  path_normalization = c("none", "collapse_slashes", "dot_segments", "both"),
  scheme_relative_handling = c("keep", "http", "https", "error"),
  host_encoding = c("keep", "idna", "unicode"),
  path_encoding = c("keep", "encode", "decode"),
  query_handling = c("drop", "filter", "allow", "keep"),
  empty_param_handling = c("keep", "drop"),
  # Editorial, and independent of the standard (PRD v2 D1, RURL-qdlvldts):
  # "exclude" keeps the port out of clean_url. "keep" includes it, subject to
  # url_standard's own default ports. "strip_default" keeps only non-default
  # ports, whatever the standard, and is the spec-style port renderer for clean
  # URLs. "strip_all" is an explicit alias of "exclude".
  port_handling = c("exclude", "keep", "strip_default", "strip_all"),
  # Inference is an explicit input repair. With no repair the selected standard
  # decides whether the input can be a reference (ADR 0010).
  scheme_policy = c("require", "infer"),
  # One answer for the two strings without a scheme, `example.com/a` and
  # `//example.com/a` (#105). It wins over the two options above that decide
  # about one each, whoever set them; see `.with_missing_scheme()`.
  missing_scheme = .checked_option(
    NULL, function(x, arg_name) .validate_missing_scheme(x)
  ),
  # Scheme admission (ADR 0012, 4.0 amendment) is independent of presentation
  # and interpretation. Only explicit "web" or the SEO profile limits schemes.
  scheme_acceptance = c("general", "web"),
  # Input repair (RURL-jynceqrj, ADR 0012 Layer 6a): "none" never touches the
  # string; "browser" runs the bounded single-pass fixer before the WHATWG
  # parser (`.apply_browser_fixup_vec()`). No public argument: only the browser
  # profile sets it.
  fixup_posture = c("none", "browser"),
  # A policy of the cleaned URL, no standards axis (RUL-001, ADR 0017 row 12),
  # so it composes with every `url_standard` and is in no cache key. "strip"
  # drops the userinfo and emits the rest. "reject" sets `clean_url` to NA
  # wherever the parsed authority carried a userinfo delimiter (RFC 3986
  # sections 3.2.1, 7.5 and 7.6). There is deliberately no "keep":
  # serialize_url() preserves credentials under both standards.
  credential_handling = c("strip", "reject"),
  params_keep = .checked_option(NULL, .validate_param_patterns),
  params_drop = .checked_option(NULL, .validate_param_patterns),
  sort_params = .checked_option(FALSE, .validate_flag),
  params_case_sensitive = .checked_option(FALSE, .validate_flag),
  decode_plus = .checked_option(FALSE, .validate_flag),
  subdomain_levels_to_keep = .checked_option(
    NULL, function(x, arg_name) .validate_subdomain_levels(x)
  ),
  url_standard = .checked_option(
    "whatwg", function(x, arg_name) .validate_url_standard(x)
  ),
  # The per-request pslr snapshot of the domain lookup (RURL-mhibnqbd). NULL
  # means pslr's session-wide default. Its identity is in the Stage A cache key
  # (`.parse_cache_keys()`), so two engines never share a cached domain.
  engine = .checked_option(NULL, function(x, arg_name) .validate_engine(x))
)

# The options with a value that was called "keep" until "add" said better what
# it does: it adds what is missing (#105). The old word still works, without a
# warning, and is no part of the help or of an error.
.ADDING_OPTIONS <- c("www_handling", "trailing_slash_handling")

# A valid value of the option `name`, or an error. `arg` is what the caller
# calls it: a `match.arg()` error shows the argument in its call. An option with
# two words for a value gives back the one the caller used; `.parse_options()`
# makes them one.
.option_value <- function(name, value, arg = name) {
  option <- .OPTIONS[[name]]
  if (!is.character(option)) {
    return(option$check(value, name))
  }
  if (is.character(value) && length(value) == 1L && value %in% option) {
    return(option[[match(value, option)]])
  }
  if (name %in% .ADDING_OPTIONS && is.character(value)) {
    if (length(value) == 1L && !is.na(pmatch(value, "keep"))) {
      return("keep")
    }
    # The older argument list, which a wrapper may pass on as its own default.
    value[value == "keep"] <- "add"
  }
  .catch_error(match.arg(value, option), function(e) {
    e$call <- call("match.arg", as.name(arg))
    stop(e)
  })
}

# The finished options: every row of `.OPTIONS`, valid, with its default where
# `...` does not give it, and what the selected standard sets.
#
# The last four are no options of a caller. `profile_authorized` is the named
# profile's exceptions to the standard (`.merge_profile_args()`, ADR 0012 D6):
# it wins over the standard's values below. `clean_only` holds the values of
# governed knobs that shape `clean_url` alone (`.apply_clean_only()`, ADR 0020
# D4a); Stage B applies them after the record took the governed value. NULL
# means clean_url is built from the record's own values. `http_with_port` is for
# clean_url too (`.resolve_profile()`), and so is `denylist_source`, the list of
# trackers that `query_handling = "filter"` drops (R/query-denylist.R): none
# where `tidy_url()` drops only the parameters that the call names.
#
# Each option is evaluated when its row is checked, so the first bad one is the
# error and nothing after it is evaluated.
.parse_options <- function(..., profile_authorized = NULL, clean_only = NULL,
                           http_with_port = FALSE,
                           denylist_source = "builtin") {
  given <- ...names()
  stopifnot(all(given %in% names(.OPTIONS)))
  # `opts[name] <- list()` keeps an element whose value is NULL.
  opts <- list()
  for (name in names(.OPTIONS)) {
    opts[name] <- list(
      if (name %in% given) {
        .option_value(name, ...elt(match(name, given)))
      } else {
        .option_default(name)
      }
    )
  }
  for (name in .ADDING_OPTIONS) {
    opts[[name]] <- sub("^add$", "keep", opts[[name]])
  }
  opts <- .with_missing_scheme(opts)
  opts$scheme_relative_handling <- .resolve_scheme_relative(
    opts$scheme_relative_handling, opts$url_standard
  )
  # The conflict checks already hold an explicit governed knob to the standard's
  # value, so this only fills in one the caller left alone. `path_identity`, the
  # path's IDENTITY mode (ADR 0011), is no public argument; it is applied before
  # `path_encoding`, which is presentation, and which no standard governs.
  standard <- .URL_STANDARD_PROFILES[[opts$url_standard]]
  opts$path_identity <- standard$path_identity
  opts$path_normalization <- standard$path_normalization
  opts[names(profile_authorized)] <- profile_authorized
  opts["clean_only"] <- list(clean_only)
  opts$http_with_port <- http_with_port
  opts["denylist_source"] <- list(denylist_source)
  opts
}

# `inferred_scheme` is what inference writes in front of a bare host
# (`.route_input()`): http, unless `missing_scheme` says https.
.with_missing_scheme <- function(opts) {
  opts$inferred_scheme <- .if_null(opts$missing_scheme, "http")
  if (!is.null(opts$missing_scheme)) {
    opts$scheme_policy <- "infer"
    opts$scheme_relative_handling <- opts$missing_scheme
  }
  opts
}

.option_default <- function(name) {
  option <- .OPTIONS[[name]]
  if (is.character(option)) option[[1L]] else option$default
}

# --- the arguments of a public function ---------------------------------------

# What `.parse_options()` takes, from the arguments of the public function whose
# frame `frame` is: the British alias, which options the caller supplied, the
# profile and the conflict checks. The frame has an argument for every row of
# `.OPTIONS` but `fixup_posture`, and `path_normalisation` and `profile`. Only
# the parse functions have `missing_scheme`, which wins over a profile.
#
# Only the frame can tell a supplied argument from its default, so `missing()`
# is asked there; the answer is right for an argument a wrapper passed on, too.
# Which of two errors a call gets depends on the order here. So a caller names
# the options it wants matched `first`, and `ready` and `before_rest` are
# expressions of the caller's, evaluated once the alias is known and before the
# options nobody has read yet, which follow in the function's own order.
.caller_args <- function(frame, first = character(), ready = NULL,
                         before_rest = NULL) {
  formal <- names(formals(sys.function(sys.parent())))
  formal[formal == "source"] <- "tld_source"
  value <- function(name) eval(as.name(.arg_name(name, frame)), frame)
  supplied <- Filter(
    function(name) !eval(call("missing", as.name(name)), frame), .PROFILE_KNOBS
  )
  args <- list()
  # The alias counts as supplied, exactly as the US spelling does.
  alias <- value("path_normalisation")
  if (!is.null(alias)) {
    args$path_normalization <- .resolve_path_normalisation_alias(
      "path_normalization" %in% supplied, alias
    )
    supplied <- union(supplied, "path_normalization")
  } else if ("path_normalization" %in% supplied &&
               is.null(value("path_normalization"))) {
    # NULL is the default, as it is under the other spelling.
    supplied <- setdiff(supplied, "path_normalization")
  }
  force(ready)
  if ("missing_scheme" %in% formal) {
    args["missing_scheme"] <- list(.missing_scheme(frame))
  }
  for (name in first) {
    args[[name]] <- .option_value(name, value(name), .arg_name(name, frame))
  }
  args$url_standard <- .validate_url_standard(value("url_standard"))
  profile <- .validate_profile(value("profile"))
  # The supplied ones among `knobs`, in that order, valid and spelled in full:
  # `path_normalization = "dot"` must compare as "dot_segments".
  resolved <- function(knobs) {
    knobs <- intersect(knobs, supplied)
    names(knobs) <- knobs
    lapply(knobs, function(name) {
      .option_value(name, .if_null(args[[name]], value(name)))
    })
  }
  # `.resolve_profile()` runs the same check for a profile. `path_encoding` is
  # orthogonal and never conflicts (ADR 0011).
  if (is.null(profile)) {
    confined <- .check_url_standard_conflicts(
      args$url_standard, resolved(names(.url_standard_governed_choices))
    )
  }
  force(before_rest)
  rest <- setdiff(intersect(formal, names(.OPTIONS)), names(args))
  args[rest] <- lapply(rest, value)
  if (is.null(profile)) {
    return(.apply_clean_only(args, confined))
  }
  # The profile's own standard holds unless the caller passed one; an explicit
  # NULL is read as "whatwg" here too (ADR 0020 D4).
  .merge_profile_args(args, .resolve_profile(profile, resolved(.PROFILE_KNOBS)))
}

# The argument that holds an option: get_clean_url() calls the PSL section
# `source`.
.arg_name <- function(name, frame) {
  source <- name == "tld_source" &&
    exists("source", envir = frame, inherits = FALSE)
  if (source) "source" else name
}

# Resolve the British-spelling alias `path_normalisation` (SEOR-oytkybis).
# Every public function that takes `path_normalization` also takes
# `path_normalisation = NULL` behind the others, so no positional call shifts,
# and calls this only when the alias is non-NULL, assigning the result to its
# own `path_normalization`. `path_normalization_supplied` is the caller's
# !missing(path_normalization) (or, across a `...` seam, whether the US name is
# among the dots): the US formal defaults to a non-NULL choice vector, so only
# the caller can tell whether it was passed. Supplying both spellings errors.
.resolve_path_normalisation_alias <- function(path_normalization_supplied,
                                              path_normalisation) {
  if (isTRUE(path_normalization_supplied)) {
    stop(
      "Supply `path_normalization` or its alias `path_normalisation`, ",
      "not both.",
      call. = FALSE
    )
  }
  path_normalisation
}

# --- public named profiles (ADR 0012 Layer 6 / D6, RURL-djmgzjmr) -------------
#
# A `profile` is the public sugar that bundles the parser knobs the earlier
# layers built (acceptance + interpretation + leniency + canonicalization) under
# one inspectable name. It is SEPARATE from `url_standard` (merging them is a
# category error): a profile RESOLVES to a bundle of knob->value pairs, expands
# only into slots the caller did not explicitly supply (explicit args override
# the profile -- iron rule), and is inspectable via `url_profile()`.
#
# `.URL_PROFILES` mirrors `.URL_STANDARD_PROFILES` in shape/placement: each
# entry is the resolved knob->value set for that profile. Only knobs the profile
# actually governs appear; everything else flows from the caller's arguments (or
# their defaults). The four bundles keep the "<= 4 profiles" claim true; `seo`
# is primary with `canonical` an ALIAS (one bundle, not a fifth).
#
# `fixup_posture` and `path_identity` are NOT public wrapper formals (ADR 0012
# standing rule 2 / ADR 0011); a profile is the ONLY seam that may set them.
.URL_PROFILES <- list(
  # honest home for the historical http-prepending: browser-*like*, not
  # Chrome-faithful. NO https_upgrade knob (navigation-layer, out of scope).
  browser = list(
    url_standard = "whatwg",
    scheme_acceptance = "general",
    scheme_policy = "infer",
    scheme_relative_handling = "http",
    fixup_posture = "browser",
    credential_handling = "strip"
  ),
  # Absolute URL without a base, matching the default parse.
  whatwg = list(
    url_standard = "whatwg",
    scheme_acceptance = "general",
    scheme_policy = "require",
    scheme_relative_handling = "error",
    credential_handling = "strip"
  ),
  # Unicode-tolerant RFC-shaped generic syntax: PARSING, not normalization. The
  # path_normalization/case_handling/path_identity entries are AUTHORIZED
  # normalization exceptions (ADR 0012 lines 518-519), not conflicts with
  # ADR 0007 -- they bypass the direct-user conflict matrix on the profile path
  # only and win over the url_standard profile expansion in .parse_options().
  # They hold under rfc3986 only: .resolve_profile() drops them when the
  # caller overrides `url_standard` (RURL-wvqchweq).
  `rfc-syntax` = list(
    url_standard = "rfc3986",
    scheme_acceptance = "general",
    scheme_policy = "require",
    scheme_relative_handling = "keep",
    path_normalization = "none",
    case_handling = "keep",
    path_identity = "none",
    credential_handling = "strip"
  ),
  # SEO explicitly keeps the five-scheme web policy (ADR 0012 D6).
  #
  # `url_standard` and `host_encoding` implement the clean-URL definition
  # (RURL-hcntbqku, ADR 0017 D1): a clean URL is a lossy policy projection of
  # a WHATWG-parsed URL, not a separate weaker construction and not "visual
  # tweaks" -- the editorial knobs below can change the addressed resource,
  # and RUL-017 keeps them here on purpose (an SEO bundle is a site policy).
  # `url_standard = "whatwg"` puts a real
  # standard parse underneath -- which is also what RESOLVES dot segments, via
  # the .URL_STANDARD_PROFILES expansion in .parse_options() (path_identity +
  # path_normalization = "dot_segments"). `host_encoding = "unicode"` makes the
  # host canonical in the Unicode direction: under `whatwg` the default "keep"
  # is the ASCII host the host parser records (RUL-034), and under `rfc3986`
  # it echoes whichever spelling the input used (`xn--` from one row, Unicode
  # from the next). Both live in the BUNDLE: `host_encoding =
  # "unicode"` is the bundle's editorial choice, and the global default is
  # already `url_standard = "whatwg"` (ADR 0020).
  seo = list(
    url_standard = "whatwg",
    scheme_acceptance = "web",
    protocol_handling = "https",
    www_handling = "strip",
    trailing_slash_handling = "strip",
    index_page_handling = "strip",
    host_encoding = "unicode",
    # ADR 0017 D3: the WHOLE query goes. `filter` reads as a category and
    # behaves as a name list (`utm=x` survives, `utm_source=x` does not), and
    # leaving it here made `profile = "seo"` LESS clean on parameters than
    # passing no profile at all -- the surface's own default is "drop".
    query_handling = "drop",
    # RUL-045 (ADR 0017 D2 row 9, amended for #107): every port goes, as the
    # query does. That is editorial, since `:8080` can be another site (RFC 6454
    # sec 4). A caller who keeps ports keeps http with them: see
    # `http_with_port` in `.resolve_profile()`.
    port_handling = "exclude",
    # ADR 0017 row 12 / RUL-001: every bundle keeps the surface default. The
    # dial is caller-pickable (iron rule) and never a bundle's opinion.
    credential_handling = "strip"
  )
)

# Profile aliases: `canonical` resolves identically to `seo` (one bundle, keeps
# the count at 4). This naming is a maintainer decision (RURL-djmgzjmr).
.URL_PROFILE_ALIASES <- list(canonical = "seo")

# Public choice set for the `profile` argument (bundle names + aliases).
.url_profile_choices <- c(names(.URL_PROFILES), names(.URL_PROFILE_ALIASES))

# The options a profile bundle may set and a caller may override, in the order
# url_profile() names them. `path_identity` and `fixup_posture` are the
# profile's alone, and are not among them.
.PROFILE_KNOBS <- c(
  "url_standard", "scheme_acceptance", "scheme_policy",
  "scheme_relative_handling", "path_normalization", "case_handling",
  "protocol_handling", "www_handling", "trailing_slash_handling",
  "index_page_handling", "host_encoding", "query_handling", "port_handling",
  "credential_handling"
)

# Validate `profile`: NULL (default) or one of the allowed profile/alias names.
# Returns the value unchanged (NULL passes through) or errors.
.validate_profile <- function(profile) {
  if (is.null(profile)) {
    return(NULL)
  }
  valid <- is.character(profile) &&
    length(profile) == 1L &&
    !is.na(profile) &&
    profile %in% .url_profile_choices
  if (!valid) {
    stop(
      "profile must be NULL or one of: ",
      toString(.url_profile_choices),
      ".",
      call. = FALSE
    )
  }
  profile
}

# Without a base, keeping the scheme absent fails in WHATWG's no scheme
# state. RFC 3986 section 4.2 admits the reference. Explicit repairs supply
# a scheme before parsing under either standard (ADR 0010).
.resolve_scheme_relative <- function(handling, standard) {
  if (handling == "keep" && standard == "whatwg") "error" else handling
}

# Resolve a profile to its final knob->value bundle. `supplied` is a named list
# of knobs the caller EXPLICITLY supplied (already resolved to canonical
# spellings); each of them OVERRIDES the profile's value (iron rule) or joins
# the bundle, and the resolution is marked `customized`.
#
# `http_with_port`: whether an http URL that shows a port stays http, although
# the bundle says https (RUL-045, #107). A port that served http seldom serves
# https too, so `https://example.com:8080/a` would be an address nobody gave.
# The https has to be the bundle's own: a `protocol_handling` that the caller
# names holds for every URL.
# Alias names (canonical) are resolved first. Single source of truth shared by
# the parse wrappers and the url_profile() inspector so they cannot diverge.
.resolve_profile <- function(profile, supplied = list()) {
  name <- profile
  if (!is.null(.URL_PROFILE_ALIASES[[name]])) {
    name <- .URL_PROFILE_ALIASES[[name]]
  }
  bundle <- .URL_PROFILES[[name]]
  supplied <- supplied[!vapply(supplied, is.null, logical(1))]
  # A name on a character scalar does not select a different standard.
  if (!is.null(supplied$url_standard)) {
    supplied$url_standard <- unname(supplied$url_standard)
  }
  standard <- .if_null(supplied$url_standard, bundle$url_standard)
  own_standard <- identical(standard, bundle$url_standard)
  governed <- names(.URL_STANDARD_PROFILES[[standard]])
  # A bundle's governed knobs are exceptions authorized for the bundle's OWN
  # standard (ADR 0012 D6), and only `rfc-syntax` has any. There the caller may
  # set them freely. Everywhere else a profile is shorthand for its settings,
  # so an explicit governed knob passes the check a direct call gets (ADR 0020
  # D4a, #62). `confined` is NULL for the exception alone.
  confined <- NULL
  if (!own_standard || !any(governed %in% names(bundle))) {
    confined <- .check_url_standard_conflicts(
      standard, supplied[intersect(names(supplied), governed)],
      profile = profile, standard_supplied = !is.null(supplied$url_standard)
    )
  }
  if (!own_standard) {
    # Under another standard the bundle's exceptions would rewrite that
    # standard's record (`rfc-syntax` + "whatwg" kept `/a/../b`,
    # RURL-wvqchweq), so drop the ones the caller did not supply.
    bundle <- bundle[setdiff(names(bundle), setdiff(governed, names(supplied)))]
    # The standards profiles' error/keep defaults follow the new selector.
    # The browser profile's HTTP repair is independent of that choice.
    if (name %in% c("whatwg", "rfc-syntax")) {
      bundle$scheme_relative_handling <- "keep"
    }
  }
  bundle[names(supplied)] <- supplied
  if (!is.null(bundle$scheme_relative_handling)) {
    bundle$scheme_relative_handling <- .resolve_scheme_relative(
      bundle$scheme_relative_handling, bundle$url_standard
    )
  }
  list(
    profile = name,
    opts = bundle,
    confined = confined,
    http_with_port = identical(bundle$protocol_handling, "https") &&
      is.null(supplied$protocol_handling),
    customized = length(supplied) > 0L
  )
}

# Merge a resolved profile bundle into a list of arguments for .parse_options()
# (`.caller_args()`). Bundle
# knobs that are formals of the target overwrite their entry; `fixup_posture`
# (browser) is threaded even though it is not a public wrapper formal; and the
# authorized path exceptions (path_normalization / path_identity) are handed
# over as `profile_authorized` so they SURVIVE the url_standard profile
# expansion inside .parse_options() (localized to the profile path).
.merge_profile_args <- function(args, res) {
  for (knob in intersect(names(res$opts), names(args))) {
    args[[knob]] <- res$opts[[knob]]
  }
  if (!is.null(res$opts$fixup_posture)) {
    args$fixup_posture <- res$opts$fixup_posture
  }
  args$http_with_port <- res$http_with_port
  # Governed knobs that passed the standard's check: what they may still change
  # is clean_url. Even an empty list means no path exception can bypass the
  # standard's expansion.
  if (!is.null(res$confined)) {
    return(.apply_clean_only(args, res$confined))
  }
  # `res$opts` holds the caller's explicit path value where there is one.
  args$profile_authorized <- .path_exceptions(res$opts)
  args
}

# A bundle's exceptions to its standard's path rules, or NULL.
.path_exceptions <- function(bundle) {
  own <- intersect(names(bundle), c("path_normalization", "path_identity"))
  if (length(own) > 0L) bundle[own]
}

# --- the conflict rules -------------------------------------------------------

# Public choice sets for the CONFLICT-CHECKABLE governed knobs, used to resolve
# partial matches (e.g. path_normalization = "dot" -> "dot_segments") before the
# conflict check so a legitimate abbreviated value is not mistaken for a
# conflicting one. `path_identity` is absent: it is profile-internal, not a
# public argument, so it is never supplied and never resolved here.
.url_standard_governed_choices <- .OPTIONS[
  c("path_normalization", "case_handling")
]

# Collect the governed knobs a caller EXPLICITLY supplied: each argument is
# either the resolved value or NULL (not supplied). Drops the NULLs, leaving a
# named list keyed by knob name.
.governed_supplied <- function(...) {
  args <- list(...)
  args[!vapply(args, is.null, logical(1))]
}

# Resolve each supplied governed value against its public choice set so partial
# matches compare as their canonical spelling. A value outside the set (or an
# internal profile sentinel) is left untouched so it still registers as a
# conflict.
.resolve_governed_values <- function(supplied) {
  for (knob in names(supplied)) {
    choices <- .url_standard_governed_choices[[knob]]
    if (!is.null(choices)) {
      supplied[[knob]] <- .catch_error(
        match.arg(supplied[[knob]], choices),
        function(e) supplied[[knob]]
      )
    }
  }
  supplied
}

# Governed knob values that the `whatwg` arm confines to `clean_url`
# (ADR 0020 D4a, RURL-mbhuhwzk). Under "whatwg" the parse record, the
# components and every serialization keep the WHATWG values (`lower_host`,
# dot segments resolved by the path state); an explicit value listed here
# shapes only `clean_url`, which is cleaning policy (ADR 0017):
#   * case_handling "lower" / "upper": a case fold applied to the projection
#     of the parsed URL (the path's case is the record's otherwise).
#   * path_normalization "both": slash collapsing applied to the projection,
#     after the WHATWG path state has already removed the dot segments.
# Every other non-governed value cannot be confined and keeps the conflict
# error: `case_handling = "keep"` asks for the input's scheme and host case,
# which the parsed URL no longer holds, and `path_normalization = "none"` or
# `"collapse_slashes"` asks for the dot segments the parse removed.
.WHATWG_CLEAN_ONLY_VALUES <- list(
  case_handling = c("lower", "upper"),
  path_normalization = "both"
)

# The same conflict beside a profile whose standard is "whatwg" (#62): who set
# the standard, and only ways out that work in such a call. Adding
# `url_standard = "rfc3986"` is not one, since that arm governs both knobs too,
# and `profile = "rfc-syntax"` is one only without a `url_standard` that takes
# its exceptions away.
.whatwg_profile_conflict_message <- function(profile, knob, value,
                                             standard_supplied) {
  allowed <- c(
    path_normalization = paste0(
      "\"dot_segments\" (keeps double slashes), \"both\" (collapses them in ",
      "clean_url)"
    ),
    case_handling = paste0(
      "\"lower_host\" (folds scheme and host), \"lower\" or \"upper\" (fold ",
      "clean_url)"
    )
  )
  setter <- if (standard_supplied) {
    "url_standard = \"whatwg\" governs"
  } else {
    sprintf("profile = \"%s\" sets url_standard = \"whatwg\", which governs",
            profile)
  }
  sprintf(
    paste0(
      "%s `%s`: `%s = \"%s\"` would change the parsed components, not only ",
      "clean_url. Use %s, or profile = \"rfc-syntax\"%s, which offers it. ",
      "That profile parses under url_standard = \"rfc3986\" with ",
      "scheme_policy = \"require\" and scheme_acceptance = \"general\" and ",
      "accepts relative references. See url_profile()."
    ),
    setter, knob, knob, value, allowed[[knob]],
    if (standard_supplied) " without `url_standard`" else ""
  )
}

# The conflict error for a governed knob the selected standard cannot honor.
# Every value is on offer under `profile = "rfc-syntax"`, which keeps the
# conflict matrix off and lets an explicit knob override the bundle, so that
# is the escape the message names (ADR 0020 D4a); dropping `url_standard` is
# no escape any more, because the default is "whatwg". The message also says
# what else that profile changes, since following it can drop rows.
# `component` names the column an accessor without a `profile` argument
# returns (get_host(), get_path()), so the message can point at
# `safe_parse_urls(profile = "rfc-syntax")$<component>` instead.
# `profile` is the profile the caller named, if any: under "whatwg" the
# message then comes from .whatwg_profile_conflict_message().
.url_standard_conflict_error <- function(url_standard, knob, value,
                                         component = NULL, profile = NULL,
                                         standard_supplied = TRUE) {
  if (!is.null(profile) && identical(url_standard, "whatwg")) {
    stop(
      .whatwg_profile_conflict_message(profile, knob, value, standard_supplied),
      call. = FALSE
    )
  }
  why <- if (identical(url_standard, "whatwg") &&
               value %in% .WHATWG_CLEAN_ONLY_VALUES[[knob]]) {
    sprintf(
      paste0(
        "`%s = \"%s\"` shapes only clean_url under \"whatwg\", and this ",
        "function returns a parsed component, not clean_url"
      ),
      knob, value
    )
  } else if (identical(url_standard, "whatwg")) {
    sprintf(
      paste0(
        "`%s = \"%s\"` would change the parsed components, not only ",
        "clean_url"
      ),
      knob, value
    )
  } else {
    sprintf("the profile sets `%s`", knob)
  }
  escape <- if (is.null(component)) {
    "parse with profile = \"rfc-syntax\""
  } else {
    sprintf(
      "use safe_parse_urls(x, profile = \"rfc-syntax\", %s = \"%s\")$%s",
      knob, value, component
    )
  }
  stop(
    sprintf(
      paste0(
        "url_standard = \"%s\" governs `%s`: %s. Remove the explicit `%s` ",
        "argument, or %s (RFC 3986 syntax with no normalization), which ",
        "offers it. That profile also parses under url_standard = ",
        "\"rfc3986\" with scheme_policy = \"require\" and scheme_acceptance ",
        "= \"general\" and accepts relative references. See url_profile()."
      ),
      url_standard, knob, why, knob, escape
    ),
    call. = FALSE
  )
}

# Conflict check (PRD §5, D3; ADR 0020 D4a): every governed knob the caller
# EXPLICITLY supplied must equal the value the selected profile would choose,
# except that under "whatwg" a value in .WHATWG_CLEAN_ONLY_VALUES is accepted
# and confined to `clean_url` when `clean_only` is TRUE (the wrapper returns
# clean_url; get_host() and get_path() pass FALSE, since they return a
# component). Any other value errors. `supplied` is a named list of resolved
# governed values (from .governed_supplied()). Returns the named list of the
# accepted clean_url-only values (empty when there are none), for the wrapper
# to hand .parse_options() as `clean_only`. `component`, `profile` and
# `standard_supplied` (whether the caller named the standard) are passed through
# to the error (see .url_standard_conflict_error()).
.check_url_standard_conflicts <- function(url_standard, supplied,
                                          clean_only = TRUE,
                                          component = NULL, profile = NULL,
                                          standard_supplied = TRUE) {
  confined <- list()
  governed <- .URL_STANDARD_PROFILES[[url_standard]]
  for (knob in names(supplied)) {
    required <- governed[[knob]]
    value <- supplied[[knob]]
    if (is.null(required) || identical(value, required)) {
      next
    }
    confinable <- identical(url_standard, "whatwg") &&
      value %in% .WHATWG_CLEAN_ONLY_VALUES[[knob]]
    if (isTRUE(clean_only) && confinable) {
      confined[[knob]] <- value
      next
    }
    .url_standard_conflict_error(url_standard, knob, value, component,
                                 profile, standard_supplied)
  }
  confined
}

# Apply the clean_url-only values .check_url_standard_conflicts() accepted to
# a parse-argument list: the record keeps the governed value and the caller's
# value travels as `clean_only` (ADR 0020 D4a). A no-op for an empty list.
.apply_clean_only <- function(args, confined) {
  if (length(confined) == 0L) {
    return(args)
  }
  for (knob in names(confined)) {
    args[[knob]] <- .URL_STANDARD_PROFILES$whatwg[[knob]]
  }
  args$clean_only <- confined
  args
}

# Check forwarded options before resolve_url() can return an empty result.
# Return the standard for resolution as well.
.check_url_standard_conflicts_dots <- function(dots, profile = NULL) {
  # The British alias reaches the governed check under its US name.
  if (!is.null(dots$path_normalisation)) {
    dots$path_normalization <- .resolve_path_normalisation_alias(
      "path_normalization" %in% names(dots), dots$path_normalisation
    )
  }
  url_standard <- .validate_url_standard(dots$url_standard)
  governed <- names(.URL_STANDARD_PROFILES[[url_standard]])
  supplied <- dots[intersect(names(dots), governed)]
  # NULL is the default.
  supplied <- .resolve_governed_values(
    supplied[!vapply(supplied, is.null, logical(1))]
  )
  if (!is.null(profile)) {
    # A value outside the choice set is left for safe_parse_urls() to refuse:
    # no profile offers it, so the conflict message would be false.
    supplied <- supplied[vapply(names(supplied), function(knob) {
      length(supplied[[knob]]) == 1L &&
        supplied[[knob]] %in% .url_standard_governed_choices[[knob]]
    }, logical(1))]
    # An omitted standard keeps the profile's; an explicit NULL is "whatwg".
    if ("url_standard" %in% names(dots)) {
      supplied$url_standard <- url_standard
    }
    return(.resolve_profile(profile, supplied)$opts$url_standard)
  }
  .check_url_standard_conflicts(url_standard, supplied)
  url_standard
}

# --- the postures of the serializer and the key -------------------------------

# Parse posture per standard. Both are EXISTING public profiles, deliberately:
# the FSSS serializes what the standard's own parser accepted, so the parse
# posture must be the standard's, not rurl's web-cleaning default.
#
#   whatwg     -> scheme_acceptance "general", scheme_policy "require"
#                 (absolute-URL, no-base spec posture; scheme-less input is a
#                 parse failure under WHATWG without a base URL, so `require`
#                 is the conformant reading, not a foot-gun).
#   rfc-syntax -> the same acceptance/policy with no normalization at all, which
#                 is what `form = "source"` needs. `form = "normalized"` uses
#                 the SAME parse posture and applies RFC 3986 sec 6.2.2/6.2.3
#                 inside the serializer, so the two forms differ only in
#                 normalization and never in what was accepted.
.STANDARD_PROFILE <- c(whatwg = "whatwg", rfc3986 = "rfc-syntax")

# The finished options for a standard's own reading: its bundle, expanded as the
# public `profile =` argument is, and nothing else, save what `...` sets.
.standard_parse_options <- function(standard, engine = NULL, ...) {
  bundle <- .URL_PROFILES[[.STANDARD_PROFILE[[standard]]]]
  args <- utils::modifyList(
    bundle[setdiff(names(bundle), "path_identity")], list(...)
  )
  do.call(.parse_options, c(args, list(
    engine = engine, profile_authorized = .path_exceptions(bundle)
  )))
}
