# Logins that the parse does not see: a user name and a password of an address
# that stands inside another one. The parser reads `jdbc:postgresql://u:p@h/x`
# and `u:p@h/x` as a scheme and an opaque path (WHATWG URL section 4.4, opaque
# path state; RFC 3986 section 3.3, path-rootless), and `/https://u:p@h/` as a
# plain path. It has no user name or password to report there. `clean_url` and
# `format_url()` look for them here (RUL-001; ADR 0017 row 12); no other
# output does.
#
# Two shapes:
#
#   * An INNER login stands between "//" and the last "@" before the next "/",
#     "?" or "#", which is where an authority would have it. In a path, query or
#     fragment the "//" and the "@" may both be percent-encoded.
#   * A FRONT login stands at the start of an opaque path, before the first "/":
#     `u:p@h/x`, where the "user name" reads as the scheme.

# The schemes whose addresses have an "@" in that place by definition, and two
# whose content is any text. A closed list, named in ?get_clean_url.
.FRONT_AT_SCHEMES <- c(
  "mailto", "sip", "sips", "xmpp", "acct", "im", "pres", "mid", "cid", "news",
  "data", "javascript"
)

# The bytes of an inner login with its "@", but for an "@" with nothing in front
# of it (`//@name`). `more` holds further bytes that end it. No part of the
# pattern can give a byte back, so its time grows with the length of the input.
.inner_login_pattern <- function(more = "") {
  chunk <- function(rest, at) {
    sprintf("(?!%s(?!%s%s))(?:%s%s)++", at, rest, at, rest, at)
  }
  raw <- chunk(sprintf("[^/?#@%s]*+", more), "@")
  encoded <- chunk(
    sprintf("(?:[^/?#@%%%s]|%%(?!2[Ff]|3[Ff]|23|40))*+", more), "(?:@|%40)"
  )
  sprintf("(?<=//)%s|(?<=%%2[Ff]%%2[Ff])%s", raw, encoded)
}

# In a query "&" ends a parameter, and so the address in it.
.INNER_LOGIN <- .inner_login_pattern()
.INNER_LOGIN_IN_QUERY <- .inner_login_pattern("&")

.FRONT_LOGIN <- "\\A(?:[^/?#@]*+@)++"

# Which of the opaque paths `path` start with a login.
.has_front_login <- function(scheme, path) {
  .detects(path, .FRONT_LOGIN) &
    !(.ascii_tolower(scheme) %in% .FRONT_AT_SCHEMES)
}

# Which of the general parser's rows have an opaque path. RFC 3986 calls it a
# rootless one; `state` holds the term of the standard that read the row. An
# unresolved reference has none.
.is_opaque_path <- function(scheme, state) {
  !is.na(scheme) & (
    .is(state$path_kind, "opaque") | .is(state$rfc_path_form, "rootless")
  )
}
