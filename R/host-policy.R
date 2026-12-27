# Practical host validation POLICY helpers (RURL-clsmspfb; PRD
# _scratch/PRD-host-validation-policy.md, epic RURL-kdzwamop).
#
# A policy layer that sits ON TOP of standards-correct parsing. It answers the
# product question "is this parsed host usable as a practical web hostname / DNS
# owner name / registrable site host / SEO-safe host?" WITHOUT ever changing how
# a URL parses:
#
#   * It never turns a practical-hostname failure into a parse error, never
#     touches parse_status, and never widens safe_parse_url()'s fields -- it is
#     a companion helper that reads the facts behind get_host_type(),
#     get_url_diagnostics() and get_host(), exactly the ADR 0006 contract.
#   * It is NOT a conformance oracle (ADR 0012 D5): "web = TRUE" means "no
#     practical LDH/length/hygiene footgun rurl checks for", not "provably valid
#     per every RFC". Absence of a `reasons` token is not a conformance claim.
#
# The one axis the raw parse facts cannot express is the underscore split
# (`domain-std3-violation` bundles `_` with `+`), so the web/dns char-class
# checks below run their own regex on the ASCII (idna) host form. Everything
# else -- registrability, hyphen/empty-label/length hygiene, IP-vs-name -- is
# already a fact the parser surfaces and this layer only reads it.

# The rule vocabulary (PRD S4). Each token is a policy predicate over the
# per-URL facts; the descriptive name is documentation.
.HOST_POLICY_RULES <- c("url", "dns", "web", "registrable", "seo")

# Host-shape diagnostic tokens surfaced verbatim as `reasons` evidence. A subset
# of .URL_DIAGNOSTICS restricted to the host facts (domain hygiene + IPv4
# shorthand + IPv6 spelling and embedding + the whatwg host-charset shim);
# path/port/scheme facts are not host policy and are left to
# get_url_diagnostics().
.HOST_SHAPE_DIAGNOSTICS <- c(
  "domain-label-too-long", "domain-name-too-long", "domain-empty-label",
  "domain-hyphen-violation", "domain-std3-violation",
  "domain-invalid-ace-label", "host-charset-shimmed",
  "ipv4-number-form", "ipv4-non-dotted", "ipv4-short-form",
  "ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero", "ipv4-out-of-range",
  "ipv6-non-canonical", "ipv6-embedded-ipv4"
)

# Footgun tokens that disqualify an otherwise-registrable host from `seo`: the
# domain hygiene facts plus the IP literal facts (an IP host is not
# registrable, but the guard is kept explicit and future-proof). The whatwg
# host-charset shim is deliberately excluded -- a shimmed host is already caught
# by the `web` LDH check.
.HOST_SEO_FOOTGUNS <- c(
  "domain-label-too-long", "domain-name-too-long", "domain-empty-label",
  "domain-hyphen-violation", "domain-std3-violation",
  "domain-invalid-ace-label",
  "ipv4-number-form", "ipv4-non-dotted", "ipv4-short-form",
  "ipv4-non-decimal", "ipv4-octal", "ipv4-leading-zero", "ipv4-out-of-range",
  "ipv6-non-canonical", "ipv6-embedded-ipv4"
)

# Per-label char classes, anchored, case-insensitive. `web` is strict LDH (no
# leading/trailing hyphen); `dns` additionally permits the underscore anywhere
# (RFC 1035 preferred-name syntax + the underscore that SRV/DMARC/DKIM owner
# names rely on).
.RE_HOST_WEB_LABEL <- "^[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?$"
.RE_HOST_DNS_LABEL <- "^[A-Za-z0-9_]([A-Za-z0-9_-]*[A-Za-z0-9_])?$"

# Char-class + length verdict for one ASCII host string (the idna form). Returns
# c(web=, dns=) logicals; both FALSE for an absent/empty host. A single trailing
# root dot is stripped first (a legal FQDN spelling). Length rules: each label
# 1-63 octets, no empty label, and the whole name (labels + separating dots)
# <= 253. The split keeps an empty last label: `a.com..` has one after the root
# dot is gone, and strsplit() drops it (RFC 1035 section 2.3.4, #115).
.host_label_shape <- function(h) {
  if (is.na(h) || !nzchar(h)) {
    return(c(web = FALSE, dns = FALSE))
  }
  h <- sub("\\.$", "", h)
  if (!nzchar(h)) {
    return(c(web = FALSE, dns = FALSE))
  }
  labels <- .split_host_labels(h)[[1L]]
  lens <- nchar(labels)
  len_ok <- length(labels) >= 1L &&
    all(lens >= 1L & lens <= 63L) &&
    sum(lens) + length(labels) - 1L <= 253L
  if (!len_ok) {
    return(c(web = FALSE, dns = FALSE))
  }
  c(
    web = all(grepl(.RE_HOST_WEB_LABEL, labels)),
    dns = all(grepl(.RE_HOST_DNS_LABEL, labels))
  )
}

# Everything the two exported helpers report, from one read of the cached parse
# (#53), so is_valid_host() and check_hosts() agree by construction. Each
# distinct URL is judged once and its answer given to every row that has it.
#
# Returns `host` (the parsed host, for display), `host_type`, `rules` (one
# logical vector per rule, NA where there is no host to judge) and `reasons`
# (the evidence, one character vector per URL).
.gather_host_policy <- function(url, url_standard, scheme_policy,
                                scheme_acceptance, missing_scheme) {
  opts <- .parse_options(
    url_standard = url_standard,
    missing_scheme = missing_scheme,
    scheme_policy = scheme_policy,
    scheme_acceptance = scheme_acceptance
  )
  rows <- .cached_rows(url, opts)
  a <- rows$columns
  facts <- .row_facts_vec(a, !a$null_row, opts)
  meta <- .derive_url_metadata_vec(a, facts, opts, rows$uniq)
  hosts <- .policy_hosts(a, facts, opts)
  judged <- .judge_hosts(hosts$ascii, meta$host_type, meta$diagnostics)

  each <- function(column) column[rows$pos]
  list(
    host = each(hosts$shown),
    host_type = each(meta$host_type),
    rules = lapply(judged$rules, each),
    reasons = each(judged$reasons)
  )
}

# The host of each row as `get_host()` gives it by default (`shown`), and under
# `host_encoding = "idna"` (`ascii`), which the character classes are judged on.
# A `whatwg` host is in its ASCII form either way (RUL-034).
.policy_hosts <- function(a, facts, opts) {
  rendered <- function(encoding) {
    opts$host_encoding <- encoding
    host <- .render_host_vec(
      a$final_host, a$is_ip_host, facts$host_transform_eligible,
      opts$case_handling, opts
    )
    host[a$null_row | .is(host, "")] <- NA_character_
    .mark_host_utf8(host)
  }
  shown <- rendered("keep")
  ascii <- if (.is_whatwg(opts$url_standard)) shown else rendered("idna")
  list(shown = shown, ascii = ascii)
}

# The rules and the reasons of each row, from its ASCII host, its host type and
# its diagnostics.
.judge_hosts <- function(ascii, host_type, diag) {
  present <- !is.na(host_type) & host_type != "missing"
  # An rfc3986 IPvFuture literal is an IP-literal too (RURL-zniwbsdh).
  is_ip <- host_type %in% c("ipv4", "ipv6", "ipvfuture")
  is_domain <- .is(host_type, "domain")
  is_name <- host_type %in% c("domain", "reg-name")

  # Only a name has labels to judge. The rows of `shape` are web and dns; with
  # no name in the batch it has no names of its own.
  shape <- vapply(
    ascii[is_name], .host_label_shape, c(web = NA, dns = NA), USE.NAMES = FALSE
  )
  dns <- rep(FALSE, length(ascii))
  dns[is_name] <- shape[2L, ]
  web <- is_ip
  web[is_name] <- shape[1L, ]
  has_footgun <- vapply(diag, function(tokens) {
    any(tokens %in% .HOST_SEO_FOOTGUNS)
  }, NA)
  rules <- list(
    url = present,
    dns = dns,
    web = web,
    registrable = is_domain,
    seo = web & is_domain & !has_footgun
  )
  # No host to judge -> NA (never FALSE): the rule simply does not apply.
  rules <- lapply(rules, function(rule) {
    rule[!present] <- NA
    rule
  })

  reasons <- rep(list(character(0)), length(ascii))
  told <- present & lengths(diag) > 0L
  reasons[told] <- lapply(diag[told], function(tokens) {
    tokens[tokens %in% .HOST_SHAPE_DIAGNOSTICS]
  })
  reasons <- .append_token(reasons, is_ip, "ip-literal")
  reasons <- .append_token(reasons, is_name & !is_domain, "not-registrable")
  reasons <- .append_token(
    reasons, is_name & grepl("_", ascii, fixed = TRUE), "underscore-label"
  )
  list(rules = rules, reasons = reasons)
}

#' Test whether a host makes sense in practice
#'
#' The URL standards accept hosts that no website has, such as `a+b.example`.
#' This function tests the host against a stricter rule that you choose.
#'
#' It looks only at how the host is written. `TRUE` doesn't mean that the site
#' exists or is safe. How the URL is read doesn't change either.
#'
#' @param url A character vector of URLs, or a factor.
#' @param rule One of:
#'   * `"web"` (default): could be a web server: an IP address, or a name of
#'     letters, digits and hyphens. No hyphen at the start or end of a label, at
#'     most 63 characters per label and 253 in all.
#'   * `"dns"`: a name as in `"web"`, but underscores are fine, as in
#'     `_dmarc.example.com`. No IP addresses.
#'   * `"registrable"`: has a registered domain by the Public Suffix List.
#'     `FALSE` for `localhost` and IP addresses.
#'   * `"seo"`: `"web"` and `"registrable"` together, and nothing odd about how
#'     the host is written.
#'   * `"url"`: the standard found a host. The loosest rule.
#' @inheritParams safe_parse_url
#' @return A logical vector. `NA` for a URL without a host or one that can't be
#'   read.
#' @seealso [check_hosts()] for all rules at once and the reasons,
#'   [get_host_type()].
#' @export
#' @examples
#' u <- c(
#'   "http://example.com", "http://_dmarc.example.com", "http://-example.com",
#'   "http://localhost", "http://192.168.0.1"
#' )
#' is_valid_host(u)
#' is_valid_host(u, rule = "dns")
#' is_valid_host(u, rule = "registrable")
is_valid_host <- function(url,
                          rule = c("web", "dns", "registrable", "seo", "url"),
                          url_standard = "whatwg",
                          scheme_policy = c("require", "infer"),
                          scheme_acceptance = c("general", "web"),
                          missing_scheme = NULL) {
  url <- .url_vector(url)
  rule <- match.arg(rule)
  missing_scheme <- .missing_scheme()
  scheme_policy <- match.arg(scheme_policy)
  scheme_acceptance <- match.arg(scheme_acceptance)
  url_standard <- .validate_url_standard(url_standard)
  policy <- .gather_host_policy(
    url, url_standard, scheme_policy, scheme_acceptance, missing_scheme
  )
  policy$rules[[rule]]
}

#' Check the hosts in a list of URLs
#'
#' One row per URL: its host, what kind it is, which of the rules of
#' [is_valid_host()] it passes, and why not.
#'
#' Another program can read another host in the same URL, and this table doesn't
#' say so. If you check hosts before a download, see "Check the URL you
#' download" in `vignette("url-standard")`.
#'
#' @param url A character vector of URLs, or a factor.
#' @param rules The rules to test, by default all five. [is_valid_host()]
#'   explains them.
#' @inheritParams safe_parse_url
#' @return A data frame with one row per URL:
#'   * `url`: the input.
#'   * `host`, `host_type`: as [get_host()] and [get_host_type()] give them.
#'   * One logical column per rule, `NA` for a URL without a host. The column
#'     for the rule `"url"` is called `url_valid`.
#'   * `reasons`: a list column with codes for what was found, whatever rules
#'     you asked for: those that [get_url_diagnostics()] has for hosts, and
#'     `"ip-literal"`, `"not-registrable"` and `"underscore-label"`.
#' @seealso [is_valid_host()], [check_schemes()]
#' @export
#' @examples
#' urls <- c(
#'   "http://example.com", "http://_dmarc.example.com", "http://a..com",
#'   "http://localhost", "http://192.168.0.1", "http://2130706433"
#' )
#' check_hosts(urls)
#' check_hosts(urls, rules = c("web", "dns"))
check_hosts <- function(url,
                        rules = c("url", "dns", "web", "registrable", "seo"),
                        url_standard = "whatwg",
                        scheme_policy = c("require", "infer"),
                        scheme_acceptance = c("general", "web"),
                        missing_scheme = NULL) {
  url <- .url_vector(url)
  rules <- .validate_host_rules(rules)
  missing_scheme <- .missing_scheme()
  scheme_policy <- match.arg(scheme_policy)
  scheme_acceptance <- match.arg(scheme_acceptance)
  url_standard <- .validate_url_standard(url_standard)

  g <- .gather_host_policy(
    url, url_standard, scheme_policy, scheme_acceptance, missing_scheme
  )
  out <- data.frame(
    url = url,
    host = g$host,
    host_type = g$host_type,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  for (rule in rules) {
    # The `url` rule's column is emitted under its descriptive name `url_valid`
    # so it never shadows the input `url` column; the other tokens are unique.
    col <- if (identical(rule, "url")) "url_valid" else rule
    out[[col]] <- g$rules[[rule]]
  }
  # Assigning a length-n list makes `reasons` a proper list-column.
  out$reasons <- g$reasons
  out
}

# The names in `rules`, spelled in full, or an error if one is no rule:
# `match.arg(several.ok = TRUE)` leaves such a name out. NULL means all rules.
.validate_host_rules <- function(rules) {
  if (is.null(rules)) {
    return(.HOST_POLICY_RULES)
  }
  at <- if (is.character(rules)) {
    pmatch(rules, .HOST_POLICY_RULES, duplicates.ok = TRUE)
  }
  if (length(at) == 0L || anyNA(at)) {
    wrong <- rules[is.na(at)]
    stop(
      "`rules` takes ", toString(dQuote(.HOST_POLICY_RULES, FALSE)),
      if (length(wrong) > 0L && is.character(rules)) {
        paste0(", not ", toString(dQuote(wrong, FALSE)))
      },
      ".",
      call. = FALSE
    )
  }
  .HOST_POLICY_RULES[at]
}
