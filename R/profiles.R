# Public named-profile inspector (ADR 0012 Layer 6 / D6, RURL-djmgzjmr).
# The resolution machinery (.URL_PROFILES, .validate_profile, .resolve_profile)
# lives in R/options.R beside the options it bundles; this file only holds
# the exported inspector, which runs the SAME .resolve_profile() the parse
# wrappers use, so the inspector and the parse path cannot diverge.

#' See what a profile sets
#'
#' A profile is a name for a set of options. Give it to [get_clean_url()] or
#' [safe_parse_urls()] as `profile =`. This function lists the options that a
#' profile sets. It doesn't read any URL.
#'
#' * `"seo"` cleans addresses for a report: https, no `www.`, trailing slash,
#'   index page, query or port. The letter case of the path stays. It lets in
#'   http, https, ftp, ftps and file.
#'   `"canonical"` is another name for it.
#' * `"browser"` reads what a person types into an address bar: it adds the
#'   missing `http://`, and takes a string that starts with one `/` for a file
#'   on your computer.
#' * `"whatwg"` reads a URL as the WHATWG URL Standard does and rejects one
#'   without a scheme.
#' * `"rfc-syntax"` splits a URL by RFC 3986 and leaves every part as written.
#'
#' An option you give yourself wins over the profile.
#'
#' @section What the "seo" profile assumes:
#' Some of its steps don't change where a URL leads: lower case in the host and
#' resolved `..` steps. The others are guesses about the site: that https works,
#' that `www.` leads to the same place, and that the trailing slash, index page,
#' query and port don't matter. Turn one off by setting that option yourself,
#' for example `query_handling = "filter"`. To find out whether two URLs are the
#' same without guesses, use [get_url_key()].
#'
#' The port is the guess to check first. `example.com:8080` can be another site
#' than `example.com`, and this profile gives both the same address, without a
#' warning. Add `port_handling = "strip_default"` to keep such a port. An http
#' address that shows a port then stays http, because a port that answers http
#' seldom answers https as well. That exception isn't in the list this function
#' returns, which says `protocol_handling = "https"`. If you name
#' `protocol_handling` yourself, your value holds for every address.
#'
#' @param profile `"seo"`, `"canonical"`, `"browser"`, `"whatwg"` or
#'   `"rfc-syntax"`.
#' @param ... Options that you would give besides the profile, to see the
#'   combination. Options that no profile sets are not accepted, such as
#'   `sort_params`, `path_encoding` and `subdomain_levels_to_keep`. If you
#'   change `url_standard`, the exceptions for case and path in the profile no
#'   longer apply.
#' @return A named list with the options and their values. The last element,
#'   `customized`, is `TRUE` if you gave options of your own.
#' @seealso [rurl_options] for what each option does.
#' @export
#' @examples
#' str(url_profile("seo"))
#' str(url_profile("browser"))
#'
#' # Combined with your own options.
#' str(url_profile("seo", query_handling = "filter"))
url_profile <- function(profile = NULL, ...) {
  profile <- .validate_profile(profile)
  if (is.null(profile)) {
    stop(
      "url_profile() requires a profile name (one of: ",
      toString(.url_profile_choices),
      ").",
      call. = FALSE
    )
  }
  supplied <- list(...)
  if (length(supplied) > 0L) {
    nms <- names(supplied)
    if (is.null(nms) || !all(nzchar(nms))) {
      stop(
        "url_profile() overrides must be supplied as named `knob = value` ",
        "arguments.",
        call. = FALSE
      )
    }
    if (anyDuplicated(nms) > 0L) {
      stop(
        "url_profile() takes each override once, and `",
        nms[[anyDuplicated(nms)]], "` comes twice.",
        call. = FALSE
      )
    }
    # NULL is the default of both spellings, so there is nothing to override.
    path <- nms %in% c("path_normalization", "path_normalisation")
    supplied <- supplied[!path | !vapply(supplied, is.null, logical(1))]
    nms <- names(supplied)
    # The British alias `path_normalisation` (SEOR-oytkybis) is accepted and
    # resolved to its US name before the knob-name check.
    if ("path_normalisation" %in% nms) {
      alias_value <- .resolve_path_normalisation_alias(
        "path_normalization" %in% nms, supplied$path_normalisation
      )
      supplied <- supplied[nms != "path_normalisation"]
      supplied["path_normalization"] <- list(alias_value)
      nms <- names(supplied)
    }
    unknown <- setdiff(nms, .PROFILE_KNOBS)
    if (length(unknown) > 0L) {
      stop(
        "url_profile() does not recognize override(s): ",
        toString(unknown),
        ". Recognized knobs: ",
        toString(.PROFILE_KNOBS),
        ".",
        call. = FALSE
      )
    }
    # `url_standard` first, as at every entry point; its NULL means "whatwg"
    # (ADR 0020 D4), and it is never matched by its first letters.
    for (knob in union(intersect("url_standard", nms), nms)) {
      supplied[[knob]] <- .option_value(knob, supplied[[knob]])
    }
  }
  res <- .resolve_profile(profile, supplied)
  c(res$opts, list(customized = res$customized))
}
