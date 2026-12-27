#' Show how both standards read a URL
#'
#' The WHATWG URL Standard (what browsers follow) and RFC 3986 read many
#' strings differently, and can name a different host for the same one.
#' `url_readings()` puts the two readings side by side and says how they
#' differ. Use it to find the URLs that another program may read differently.
#'
#' Each address is what [serialize_url()] gives for that standard, and each host
#' what [get_host()] gives.
#'
#' @section What `differs` says:
#'
#' \describe{
#'   \item{`"none"`}{Both standards give the same address, and so the same
#'     host.}
#'   \item{`"spelling"`}{The same host, but the address is written differently.
#'     Mostly the two are equivalent, such as `HTTP://Example.com:80/a` and
#'     `http://example.com/a`. Not always: WHATWG reads `file:p` as
#'     `file:///p`. Which differences matter depends on the scheme, so
#'     `url_readings()` does not judge them; compare the two addresses.}
#'   \item{`"host"`}{Both standards accept the URL, but name different hosts.
#'     That includes a host one of them does not see: `http:example.com` has
#'     the host `example.com` under WHATWG, and only a path under RFC 3986.
#'     ASCII case, an escaped letter, digit, `-`, `.`, `_` or `~` (`%61` for
#'     `a`) and the spelling of an IPv6 address make no different host. The
#'     two spellings of an international name do: `http://b%C3%BCcher.de/` has
#'     the host `xn--bcher-kva.de` under WHATWG, and RFC 3986 leaves it as
#'     written, although a program may look up the same name for both.}
#'   \item{`"rejected"`}{Exactly one standard rejects the string. Its
#'     `_url` column is `NA`.}
#'   \item{`NA`}{There is nothing to compare: neither standard gives an
#'     address. `url` is `NA`, both reject it, or it has no scheme and needs a
#'     base ([resolve_url()]).}
#' }
#'
#' `"none"` says that these two standards agree, not that every program does.
#'
#' @param url A character vector of URLs, or a factor.
#'
#' @return A data frame with one row per element of `url` and these character
#'   columns:
#'   \describe{
#'     \item{`url`}{The input.}
#'     \item{`whatwg_url`, `rfc3986_url`}{The full address under each standard.
#'       `NA` where the standard rejects the string, or it has no scheme.
#'       RFC 3986 does not rewrite a valid address, so its reading is spelled
#'       like the input.}
#'     \item{`whatwg_host`, `rfc3986_host`}{The host under each standard. `NA`
#'       where the address is `NA` or names no host. The RFC 3986 host can be
#'       in its normal form: `example.com` for `ftps://EXAMPLE.com/`.}
#'     \item{`differs`}{One of the values listed in this page.}
#'   }
#'
#' @seealso [serialize_url()] and [get_host()] for one reading at a time,
#'   [get_url_diagnostics()] for what a standard found unusual in a URL.
#'
#' @examples
#' readings <- url_readings(c(
#'   "http://example.com/a",
#'   "HTTP://Example.com:80/a",
#'   "http://0x7f.1/",
#'   "http://good.example/x\\y",
#'   "http://good.example\\@evil.example/"
#' ))
#' readings[c("url", "whatwg_host", "rfc3986_host", "differs")]
#'
#' # The full addresses.
#' readings[c("whatwg_url", "rfc3986_url")]
#' @export
url_readings <- function(url) {
  # Input that is no character vector reads as `serialize_url()` reads it.
  if (is.factor(url)) {
    url <- as.character(url)
  }
  attributes(url) <- NULL
  if (!is.character(url)) {
    url <- vapply(
      as.list(url),
      function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
      character(1)
    )
  }
  whatwg <- .one_reading(url, "whatwg")
  rfc3986 <- .one_reading(url, "rfc3986")
  data.frame(
    url = url,
    whatwg_url = whatwg$url,
    rfc3986_url = rfc3986$url,
    whatwg_host = whatwg$host,
    rfc3986_host = rfc3986$host,
    differs = .readings_differ(whatwg, rfc3986),
    stringsAsFactors = FALSE
  )
}

# The address and the host of each URL under one standard. A reference without a
# scheme has no address, and `//h/p` may still have a host, which would then
# belong to no address: it is dropped.
.one_reading <- function(url, standard) {
  address <- serialize_url(url, url_standard = standard)
  host <- get_host(url, url_standard = standard)
  host[is.na(address)] <- NA_character_
  list(url = address, host = host)
}

# The `differs` value of each row.
.readings_differ <- function(a, b) {
  differs <- rep("spelling", length(a$url))
  differs[a$url == b$url] <- "none"
  differs[.host_identity(a$host) != .host_identity(b$host)] <- "host"
  rejected <- is.na(a$url) + is.na(b$url)
  differs[rejected == 1L] <- "rejected"
  differs[rejected == 2L] <- NA_character_
  differs
}

# A host as it is compared: without ASCII case, its escaped unreserved
# characters decoded (RFC 3986 section 6.2.2.2), an IPv6 address in one
# spelling, and "" for none. An opaque WHATWG host keeps the escape, but both
# readings then hand the same text to whatever looks the host up
# (`ftps://good%2ecom/`).
.host_identity <- function(host) {
  escaped <- which(.bytes_detect(host, "%", fixed = TRUE))
  host[escaped] <- vapply(
    host[escaped], .rfc_unreserved_normalize, character(1), USE.NAMES = FALSE
  )
  host <- .serialize_whatwg_ipv6_hosts_vec(.ascii_tolower(host))
  host[is.na(host)] <- ""
  host
}
