# Scheme-side policy companion (RUL-021, carrier RURL-zfycisur).
#
# WHY THIS EXISTS. rurl already ships an allowlist: `scheme_acceptance = "web"`
# admits exactly `.SUPPORTED_SCHEMES` and rejects everything else at parse time.
# What it does not ship is a PARAMETERIZABLE one. The moment a caller needs one
# scheme outside those five they must move to `scheme_acceptance = "general"`,
# which admits every syntactically valid scheme token at once -- an
# all-or-nothing dial where the established transfer libraries offer a set. See
# NEWS and RUL-021 for the prior art this mirrors.
#
# WHY A COMPANION RATHER THAN A PARSE ARGUMENT. Under `general` the parser is
# telling the caller what the standard says about the input. Turning a
# conformant scheme into `parse_status = "error"` because of a caller's local
# policy would make the parse result a function of that policy rather than of
# the standard. So the facts are reported here and the caller filters, exactly
# as `check_hosts()` does on the host axis (ADR 0006: companion helpers surface
# metadata; parse results are never widened).
#
# WHY THE VOCABULARY IS DESCRIPTIVE. Every token below names something
# observable about the parse -- which scheme, which class, whether an authority
# was present, whether it falls inside the built-in web acceptance set. None of
# them is a risk label. "Dangerous" is not a property of a scheme in the
# abstract; it is a property of what the caller does with the URL, which this
# package cannot see. The same reasoning `check_hosts()` applies with
# `ip-literal` / `not-registrable` / `underscore-label`.

#' Check the schemes in a list of URLs
#'
#' One row per URL: its scheme, what kind it is, and whether it is on your own
#' list of allowed schemes.
#'
#' The function reports and doesn't judge. Whether `scp:` is fine depends on
#' what you do with the URL.
#'
#' @param url A character vector of URLs.
#' @param allowed_schemes The schemes you accept, such as `c("http", "https")`.
#'   Letter case doesn't matter. It adds the column `allowed`.
#' @inheritParams safe_parse_url
#' @param scheme_acceptance **What to let in.** Leave it at `"general"`
#'   (default). With `"web"`, other schemes are not read and show up as missing.
#' @return A data frame with one row per URL:
#'   * `url`: the input.
#'   * `scheme`: in lower case, or `NA`.
#'   * `scheme_class`: `"special"`, `"non-special"` or `"missing-or-error"`. See
#'     [get_scheme_class()].
#'   * `web_scheme`: whether it is http, https, ftp, ftps or file.
#'   * `allowed`: only if you give `allowed_schemes`. `FALSE` for a URL without
#'     a scheme.
#'   * `reasons`: a list column with codes for what was found: `"no-scheme"`,
#'     `"special-scheme"`, `"non-special-scheme"`, `"outside-web-acceptance"`
#'     (not one of the five in `web_scheme`), `"no-authority"` (nothing like
#'     `//host`, as in `mailto:jane@example.com`), `"scheme-inferred"` (the
#'     text has no scheme that rurl reads as one, so `scheme` is the one you
#'     asked it to supply with `missing_scheme` or `scheme_policy = "infer"`)
#'     and `"not-in-allowlist"`.
#'
#' Use the address that [get_clean_url()] or [serialize_url()] gives, not the
#' text you checked: another program can read that text in another way.
#'
#' Under WHATWG `http:example.com` has a host, although the `//` is missing.
#' Under RFC 3986 it hasn't, and gets `"no-authority"`.
#' @seealso [check_hosts()], [get_scheme()]
#' @export
#' @examples
#' urls <- c(
#'   "https://example.com/a", "ftp://example.com/a",
#'   "mailto:jane@example.com", "javascript:alert(1)", "example.com"
#' )
#' check_schemes(urls)
#'
#' # Keep only what you accept.
#' ok <- check_schemes(urls, allowed_schemes = c("http", "https"))$allowed
#' urls[ok]
check_schemes <- function(url,
                          allowed_schemes = NULL,
                          url_standard = "whatwg",
                          scheme_policy = c("require", "infer"),
                          scheme_acceptance = c("general", "web"),
                          missing_scheme = NULL) {
  if (!is.character(url)) {
    stop(
      "`url` must be a character vector of URL strings; ",
      "pass the URL, not a parsed object.",
      call. = FALSE
    )
  }
  allowed_schemes <- .clean_allowed_schemes(allowed_schemes)
  missing_scheme <- .missing_scheme()
  scheme_policy <- match.arg(scheme_policy)
  scheme_acceptance <- match.arg(scheme_acceptance)
  url_standard <- .validate_url_standard(url_standard)
  opts <- .parse_options(url_standard = url_standard,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy, scheme_acceptance = scheme_acceptance)

  # One read of the cached parse, each distinct URL judged once (#53). The
  # `url` column echoes the caller's element.
  rows <- .cached_rows(url, opts)
  facts <- .scheme_policy_facts(rows$columns, allowed_schemes, opts)
  out <- data.frame(
    url = url,
    scheme = facts$scheme[rows$pos],
    scheme_class = facts$scheme_class[rows$pos],
    web_scheme = facts$web_scheme[rows$pos],
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  if (!is.null(allowed_schemes)) {
    out$allowed <- facts$allowed[rows$pos]
  }
  out$reasons <- facts$reasons[rows$pos]
  out
}

# The allowlist as `check_schemes()` matches it, or an error. ASCII lowercase:
# tolower() follows the locale, and under tr_TR "FILE" became "f\u0131le", which
# no scheme matches (SEOR-rxxuzhmc).
.clean_allowed_schemes <- function(allowed_schemes) {
  if (is.null(allowed_schemes)) {
    return(NULL)
  }
  if (!is.character(allowed_schemes) || anyNA(allowed_schemes)) {
    stop(
      "`allowed_schemes` must be a character vector of scheme names ",
      "with no NA, or NULL.",
      call. = FALSE
    )
  }
  unique(.ascii_tolower(trimws(allowed_schemes)))
}

# Which rows of Stage A's columns `a` have a scheme that the text does not have:
# a bare host, and a `//host` that an option gave a scheme (#139). Under "keep"
# such a reference has none.
.scheme_was_supplied <- function(a, opts) {
  a$scheme_inferred |
    (a$is_scheme_relative & !identical(opts$scheme_relative_handling, "keep"))
}

# What `check_schemes()` reports about each row of Stage A's columns `a`.
#
# `no-authority` (RURL-ktpjscne) is a fact of the URL record, never of how the
# input was spelled. The parsed host is NA only where the URL has no authority;
# one with nothing in it (`foo:///a`) has the empty host. Under `whatwg` a
# special scheme always gets a host: `http:example.com` reaches the special
# authority states without its `//`, and `file:foo` is the same record as
# `file:///foo`. Under `rfc3986` an authority exists only after `//` (RFC 3986
# section 3), special scheme or not.
.scheme_policy_facts <- function(a, allowed_schemes, opts) {
  # The parsed scheme, as get_scheme() gives it: none for a failed row, nor for
  # a `//host` reference that was parsed behind a stand-in, which is one that
  # `missing_scheme` gives no scheme.
  scheme <- .ascii_tolower(a$raw_scheme)
  stand_in <- a$is_scheme_relative &
    identical(opts$scheme_relative_handling, "keep")
  scheme[a$null_row | stand_in] <- NA_character_
  have <- !is.na(scheme)
  class <- .scheme_class_vec(scheme)
  web <- scheme %in% .SUPPORTED_SCHEMES
  no_authority <- have & is.na(a$final_host) &
    (!.is_whatwg(opts$url_standard) | class == "non-special")
  # A URL with no parsed scheme cannot satisfy an allowlist: there is nothing
  # to match. FALSE rather than NA, because the caller's question ("may I act
  # on this?") has a definite answer.
  allowed <- have & (is.null(allowed_schemes) | scheme %in% allowed_schemes)

  reasons <- rep(list(character(0)), length(scheme))
  reasons <- .append_token(reasons, class == "special", "special-scheme")
  reasons <- .append_token(
    reasons, class == "non-special", "non-special-scheme"
  )
  reasons <- .append_token(reasons, have & !web, "outside-web-acceptance")
  reasons <- .append_token(reasons, no_authority, "no-authority")
  reasons <- .append_token(reasons, !have, "no-scheme")
  reasons <- .append_token(
    reasons, have & .scheme_was_supplied(a, opts), "scheme-inferred"
  )
  if (!is.null(allowed_schemes)) {
    reasons <- .append_token(reasons, !allowed, "not-in-allowlist")
  }
  list(
    scheme = scheme, scheme_class = class, web_scheme = web, allowed = allowed,
    reasons = reasons
  )
}
