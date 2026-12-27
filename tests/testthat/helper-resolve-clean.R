# The clean form of a resolved address: resolve_url() returns the whole one, so
# it is cleaned in a step of its own (#106). `...` are options of
# get_clean_url(), and both steps get the standard. A profile brings its own.
resolve_clean <- function(ref, base, ...) {
  options <- list(...)
  standard <- options[names(options) == "url_standard"]
  if (length(standard) == 0L && identical(options$profile, "rfc-syntax")) {
    standard <- list(url_standard = "rfc3986")
  }
  address <- do.call(resolve_url, c(list(ref, base), standard))
  do.call(get_clean_url, c(list(address), options))
}
