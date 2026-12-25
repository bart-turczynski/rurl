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

#' Report scheme facts for a set of URLs, and score them against an allowlist
#'
#' Tabular companion to \code{\link{get_scheme}} and
#' \code{\link{get_scheme_class}}, and the scheme-axis counterpart of
#' \code{\link{check_hosts}}: for each URL, reports the parsed scheme, its
#' special/non-special classification, whether it falls inside the built-in
#' web-acceptance set, an optional \code{allowed} column scored against a
#' caller-supplied allowlist, and a \code{reasons} list-column naming the
#' scheme facts observed.
#'
#' Like \code{\link{check_hosts}} this is a \strong{policy} layer, not parser
#' conformance: it never changes how a URL parses. Restricting which schemes
#' your application will act on is the caller's decision, and this helper
#' supplies the facts to make it --- it does not make it for you.
#'
#' \subsection{Why the reasons are descriptive}{
#' Every token names something observable about the parse. None is a risk
#' label, and none is intended as one: whether a scheme is safe depends on what
#' the caller does with the URL, which this package cannot observe. A
#' \code{scp:} URL is unremarkable to a mirroring tool and unacceptable in an
#' HTTP fetcher, and no property of the string distinguishes those cases.
#' }
#'
#' @param url A character vector of URLs.
#' @param allowed_schemes Optional character vector of schemes the caller will
#'   act on, compared case-insensitively. When supplied, the result gains a
#'   logical \code{allowed} column (\code{FALSE} for a URL with no parsed
#'   scheme) and the token \code{"not-in-allowlist"} where it is \code{FALSE}.
#'   When \code{NULL} (default) no \code{allowed} column is emitted and no
#'   allowlist judgment is made.
#' @param url_standard Standard profile governing scheme interpretation:
#'   \code{"whatwg"} (default) or \code{"rfc3986"}; \code{NULL} means
#'   \code{"whatwg"} (ADR 0020).
#' @inheritParams safe_parse_url
#' @return A \code{data.frame} with one row per input URL (input order
#'   preserved): \code{url}, \code{scheme} (the parsed scheme, lowercased, or
#'   \code{NA}), \code{scheme_class} (\code{"special"}, \code{"non-special"} or
#'   \code{"missing-or-error"}), \code{web_scheme} (is the scheme one of the
#'   five \code{scheme_acceptance = "web"} admits), \code{allowed} (only when
#'   \code{allowed_schemes} is supplied), and \code{reasons} --- a list-column
#'   whose i-th element is a character vector of the scheme facts observed
#'   (\code{character(0)} when none). The tokens are \code{"no-scheme"},
#'   \code{"special-scheme"}, \code{"non-special-scheme"},
#'   \code{"outside-web-acceptance"}, \code{"no-authority"} and
#'   \code{"not-in-allowlist"}.
#'
#'   \code{"no-authority"} marks a URL that has a scheme but carries no
#'   authority: \code{mailto:someone@example.com}, \code{javascript:alert(1)},
#'   \code{foo:bar}. It is reported when all three hold: the input has no
#'   \code{//} after its scheme colon; the parse record's \code{host} is
#'   \code{NA}; and, under \code{url_standard = "whatwg"}, the scheme is
#'   non-special. The last condition exists because WHATWG gives every
#'   special-scheme URL a host, with or without \code{//}:
#'   \code{http:example.com} parses to host \code{example.com}, and
#'   \code{file:foo} is the same URL as \code{file:///foo}. Under
#'   \code{url_standard = "rfc3986"} an authority exists only after \code{//}
#'   (RFC 3986 section 3), so \code{http:example.com} does get the token there.
#'   A row with no scheme never gets it: without a scheme there is no
#'   scheme-driven authority question to answer.
#'
#'   The token is computed from the parse. For
#'   \code{mailto:someone@example.com} the parse record's \code{host} is
#'   \code{NA} and its path is \code{someone@example.com}, and
#'   \code{\link{get_host}} gives \code{NA} too.
#' @note Keep the default \code{scheme_acceptance = "general"} when auditing
#'   schemes. With \code{"web"}, schemes outside the five-scheme allowlist
#'   already failed parsing and appear as missing.
#' @seealso \code{\link{check_hosts}} for the host axis,
#'   \code{\link{get_scheme_class}}, \code{\link{get_url_diagnostics}}.
#' @export
#' @examples
#' urls <- c(
#'   "https://example.com/a",   # special, inside web acceptance
#'   "ftp://example.com/a",     # special, inside web acceptance
#'   "scp://host/a",            # non-special, outside web acceptance
#'   "smb://server/share",      # non-special, outside web acceptance
#'   "mailto:someone@example.com", # non-special, opaque path
#'   "javascript:alert(1)",     # non-special, opaque path
#'   "notaurl"                  # no scheme
#' )
#' check_schemes(urls)
#' # Score against the schemes an application will actually act on:
#' check_schemes(urls, allowed_schemes = c("https", "http"))
check_schemes <- function(url,
                          allowed_schemes = NULL,
                          url_standard = "whatwg",
                          scheme_policy = c("require", "infer"),
                          scheme_acceptance = c("general", "web")) {
  if (!is.character(url)) {
    stop(
      "`url` must be a character vector of URL strings; ",
      "pass the URL, not a parsed object.",
      call. = FALSE
    )
  }
  allowed_schemes <- .clean_allowed_schemes(allowed_schemes)
  scheme_policy <- match.arg(scheme_policy)
  scheme_acceptance <- match.arg(scheme_acceptance)
  url_standard <- .validate_url_standard(url_standard)
  opts <- .parse_options(url_standard = url_standard,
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
  # a `//host` reference, which was parsed behind a stand-in.
  scheme <- .ascii_tolower(a$raw_scheme)
  scheme[a$null_row | a$is_scheme_relative] <- NA_character_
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
  if (!is.null(allowed_schemes)) {
    reasons <- .append_token(reasons, !allowed, "not-in-allowlist")
  }
  list(
    scheme = scheme, scheme_class = class, web_scheme = web, allowed = allowed,
    reasons = reasons
  )
}
