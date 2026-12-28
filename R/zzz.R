# Package initialization and the public cache functions. The caches themselves
# are in cache.R.

# Single source of truth for the shipped full_parse bound. .onLoad initializes
# .rurl_config$full_parse_max to this value; every piece of documentation that
# names the default bound (the rurl_cache_config/rurl_cache_info roxygen ->
# man/*.Rd, the Getting Started vignette, and inline comments) must agree with
# it. The C-08 documentation-consistency gate (tools/cache-doc-consistency.R)
# reads this literal by sourcing this file and fails the verify chain on any
# divergence.
# It is a hard reset-watermark bound (peak-memory cap), NOT an LRU/FIFO
# working set; max_full_parse = Inf opts into the historical unbounded behavior.
.FULL_PARSE_MAX_DEFAULT <- 100000L

#' @noRd
.onLoad <- function(libname, pkgname) {
  # Initialize memoization caches from registry. Subassignment mutates the
  # .rurl_cache environment in place (reference semantics), exactly as
  # rurl_clear_caches() does, so a plain <- suffices — no <<- rebind needed.
  for (entry in .CACHE_REGISTRY) {
    .rurl_cache[[entry$name]] <- new.env(parent = emptyenv())
    assign(entry$config_field, entry$default_enabled, envir = .rurl_config)
  }

  # Initialize cache configuration. Use assign() so we mutate the .rurl_config
  # environment in place rather than rebinding the (locked) namespace binding,
  # mirroring how the cache environments above are populated by reference. The
  # full_parse cache is bounded by default (.FULL_PARSE_MAX_DEFAULT unique url x
  # core-option combos, i.e. protocol/scheme handling and
  # tld_source) so parsing millions of unique URLs cannot grow it without limit;
  # override with rurl_cache_config(max_full_parse = ...).
  assign("full_parse_max", .FULL_PARSE_MAX_DEFAULT, envir = .rurl_config)

  # Register the built-in query-denylist source. A future backend package
  # registers additional named sources here the same way (see query-denylist.R).
  .register_query_denylist("builtin", .QUERY_DENYLIST_BUILTIN)

  invisible()
}

#' Clear all rurl caches
#'
#' Empties the caches in which rurl remembers the URLs it has read. That frees
#' most of their memory. R itself keeps the text of each key, about 300 bytes
#' per distinct URL, until the session ends. To avoid that for a very long list,
#' call `rurl_cache_config(full_parse = FALSE)` before you read it.
#'
#' @return Invisibly returns NULL.
#' @export
#' @examples
#' rurl_clear_caches()
rurl_clear_caches <- function() {
  # Clear memoization caches by replacing with fresh environments
  for (entry in .CACHE_REGISTRY) {
    .rurl_cache[[entry$name]] <- new.env(parent = emptyenv())
  }
  invisible(NULL)
}

#' Inspect the rurl memoization caches
#'
#' Reports the number of entries currently held in each memoization cache,
#' along with whether the cache is enabled and any configured entry bound.
#'
#' @return A data frame with one row per cache and the columns \code{cache} (its
#'   name: \code{full_parse}, \code{puny_encode} or \code{puny_decode}),
#'   \code{entries}, \code{enabled} and \code{max_entries}.
#' @seealso \code{\link{rurl_cache_config}}, \code{\link{rurl_clear_caches}}
#' @export
#' @examples
#' get_domain("https://www.example.com")
#' rurl_cache_info()
rurl_cache_info <- function() {
  data.frame(
    cache = vapply(.CACHE_REGISTRY, function(e) e$name, character(1L)),
    entries = vapply(
      .CACHE_REGISTRY,
      function(e) length(.rurl_cache[[e$name]]),
      integer(1L)
    ),
    enabled = vapply(
      .CACHE_REGISTRY,
      function(e) get(e$config_field, envir = .rurl_config, inherits = FALSE),
      logical(1L)
    ),
    max_entries = vapply(
      .CACHE_REGISTRY,
      function(e) {
        if (is.null(e$max_field)) {
          Inf
        } else {
          get(e$max_field, envir = .rurl_config, inherits = FALSE)
        }
      },
      numeric(1L)
    ),
    stringsAsFactors = FALSE
  )
}

#' Configure the rurl memoization caches
#'
#' Enables or disables individual caches and sets an optional bound on the
#' \code{full_parse} cache. Called with no arguments, it leaves the
#' configuration unchanged and returns the current state.
#'
#' A cache that is off is neither read nor written. Its entries stay until you
#' call \code{\link{rurl_clear_caches}}. When
#' \code{full_parse} reaches \code{max_full_parse} entries, the \emph{entire}
#' cache is cleared before the next new entry is stored, so new entries never
#' take it past the bound. If you lower the bound, the old entries stay until
#' the next new one. This is a hard reset-watermark, not an LRU or FIFO
#' eviction policy: \code{max_full_parse} caps the number of entries, but is
#' \emph{not} a working-set size — once the bound is hit the cache empties
#' completely and rebuilds from scratch. The default bound is \code{100000}
#' unique url × core-option combinations (the cache stores the
#' option-independent parse core,
#' keyed by url, protocol/scheme handling and
#' \code{tld_source}; set \code{max_full_parse = Inf} for no bound). Parsing
#' fills it, and so do
#' \code{\link{serialize_url}}, \code{\link{format_url}},
#' \code{\link{get_url_key}} and the helpers that describe a URL, such as
#' \code{\link{get_url_diagnostics}} and \code{\link{check_hosts}}. A key is
#' parsed with scheme inference, so its entries are separate from those of a
#' default parse. After \code{pslr::psl_use()}, URLs are parsed again with the
#' new suffix list, where the installed \pkg{pslr} has \code{psl_identity()};
#' with version 1.2.2 or older, call \code{\link{rurl_clear_caches}} yourself.
#' The
#' \code{puny_encode} and \code{puny_decode} caches have no bound: they grow
#' with the number of different hosts and labels, not with the number of URLs.
#'
#' Clearing a cache doesn't give back everything: see
#' \code{\link{rurl_clear_caches}}.
#'
#' @param full_parse Logical; enable/disable the full URL parse cache.
#' @param puny_encode Logical; enable/disable the IDNA/Punycode encode cache.
#' @param puny_decode Logical; enable/disable the Punycode decode cache.
#' @param max_full_parse A single number (\eqn{\ge 1}) or \code{Inf} bounding
#'   the \code{full_parse} cache.
#' @return Invisibly, the updated \code{\link{rurl_cache_info}} data.frame.
#' @seealso \code{\link{rurl_cache_info}}, \code{\link{rurl_clear_caches}}
#' @export
#' @examples
#' before <- rurl_cache_info()
#'
#' rurl_cache_config(max_full_parse = 10000, puny_encode = FALSE)
#' rurl_cache_info()
#'
#' # Back to what it was.
#' rurl_cache_config(
#'   max_full_parse = before$max_entries[before$cache == "full_parse"],
#'   puny_encode = before$enabled[before$cache == "puny_encode"]
#' )
rurl_cache_config <- function(full_parse = NULL,
                              puny_encode = NULL,
                              puny_decode = NULL,
                              max_full_parse = NULL) {
  given <- Filter(Negate(is.null), list(
    full_parse_enabled = .cache_flag_or_stop(full_parse, "full_parse"),
    puny_encode_enabled = .cache_flag_or_stop(puny_encode, "puny_encode"),
    puny_decode_enabled = .cache_flag_or_stop(puny_decode, "puny_decode"),
    full_parse_max = .validate_max_full_parse(max_full_parse)
  ))
  # Every value is valid here, so a call sets all it names or nothing.
  list2env(given, envir = .rurl_config)
  invisible(rurl_cache_info())
}

# Validate a single enable/disable flag, returning it or stopping with the
# field-named error used by rurl_cache_config(). NULL means not given.
.cache_flag_or_stop <- function(value, name) {
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    stop(
      sprintf("%s must be a single non-NA logical (TRUE or FALSE).", name),
      call. = FALSE
    )
  }
  value
}

# Validate the full_parse cache bound: a single integer >= 1, or Inf. NULL means
# not given.
.validate_max_full_parse <- function(max_full_parse) {
  if (is.null(max_full_parse)) {
    return(NULL)
  }
  invalid <- !is.numeric(max_full_parse) ||
    length(max_full_parse) != 1L ||
    is.na(max_full_parse) ||
    max_full_parse < 1 ||
    !(is.infinite(max_full_parse) || max_full_parse %% 1 == 0)
  if (invalid) {
    stop(
      "max_full_parse must be a single integer >= 1 (or Inf).",
      call. = FALSE
    )
  }
  max_full_parse
}
