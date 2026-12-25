# Package initialization and the rurl memoization caches.
#
# Public Suffix List matching and data now live in the pslr package (queried via
# the .psl_* helpers in domain.R); rurl no longer ships PSL data or builds its
# own rule/TLD hash sets here. The caches below only memoize rurl's own work:
# the option-independent parse core (Stage A -- see ._parse_urls_cached; still
# named the "full_parse" cache for API stability) and the Punycode encode/decode
# round-trips used to reconstruct hosts. (PSL query results are cached inside
# pslr itself.)

# Internal registry: one entry per memoization cache, in the canonical order
# that public functions (rurl_cache_info, rurl_clear_caches, .cache_enabled)
# must preserve.
#
# `max_field` is optional: when present it names the .rurl_config field holding
# the cache's configured max-entry bound; when NULL the cache is unbounded
# (max_entries reported as Inf). This lets rurl_cache_info() read max_entries
# uniformly instead of special-casing full_parse.
.CACHE_REGISTRY <- list(
  list(
    name = "full_parse",
    default_enabled = TRUE,
    config_field = "full_parse_enabled",
    max_field = "full_parse_max"
  ),
  list(
    name = "puny_encode",
    default_enabled = TRUE,
    config_field = "puny_encode_enabled",
    max_field = NULL
  ),
  list(
    name = "puny_decode",
    default_enabled = TRUE,
    config_field = "puny_decode_enabled",
    max_field = NULL
  )
)

# Precomputed cache-name -> config-field lookup, derived once from the registry
# at build time. .cache_enabled() is on the per-URL hot path, so this replaces
# the former Filter() linear scan of .CACHE_REGISTRY on every cache get/set with
# a single named-vector index.
.CACHE_CONFIG_FIELDS <- vapply(
  .CACHE_REGISTRY, function(e) e$config_field, character(1L)
)
names(.CACHE_CONFIG_FIELDS) <- vapply(
  .CACHE_REGISTRY, function(e) e$name, character(1L)
)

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

# Memoization caches
.rurl_cache <- new.env(parent = emptyenv())

# Cache configuration (enable/disable switches and the full_parse bound).
# Initialized in .onLoad; defaults enable all three caches. full_parse is
# bounded at .FULL_PARSE_MAX_DEFAULT entries (a peak-memory safety default);
# the Punycode encode/decode caches are unbounded by design (they stay small,
# bounded by the number of unique hosts/labels seen, not URL x option combos).
.rurl_config <- new.env(parent = emptyenv())

# Unique sentinel returned by .cache_get() on a miss. Distinct from every
# legitimately cached value, including NULL (unparseable URLs cache NULL) and
# NA, so a hit storing NULL is never mistaken for a miss.
.rurl_cache_sentinel <- new.env(parent = emptyenv())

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
#' Clears the memoization caches used by rurl functions. This is useful
#' if you need to free memory.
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

# Whether a named cache is currently enabled. Uses the precomputed
# .CACHE_CONFIG_FIELDS lookup (single-bracket index yields NA for an unknown
# name, preserving the former Filter()-empty -> FALSE contract).
.cache_enabled <- function(cache_name) {
  field <- .CACHE_CONFIG_FIELDS[cache_name]
  if (is.na(field)) {
    return(FALSE)
  }
  get(field, envir = .rurl_config, inherits = FALSE)
}

# Derive the pure-ASCII environment-variable name(s) used to index a cache.
#
# The caches are environments and the key is used as a *variable name*
# (exists/get/assign/mget). R must render a variable name in the native
# encoding, so a non-ASCII key (e.g. a UTF-8-declared IDN host, which is what
# the parse path now produces) makes R attempt a native translation and emit
# "unable to translate '<host>' to native encoding" under a non-UTF-8 LC_CTYPE
# (C locale, win-builder). Deriving an ASCII key here — one seam beneath every
# caller — removes the translation entirely rather than silencing the warning.
#
# Scheme, in base R (RURL-yyeohqah, ADR 0019). Each octet is spelled on its
# own, so a mostly-ASCII key stays about its own length:
#
#   * an ASCII octet other than `\` is itself;
#   * `\` is `\\`;
#   * an octet at or above 0x80 is `\x` and its two lowercase hex digits;
#   * NA, as a whole, is "\\zNA".
#
# In the image of a string, a single `\` is only ever followed by `\` or by
# `x` and two hex digits, so reading left to right decodes it unambiguously,
# and NA's `\z` cannot occur in it. So the map is total onto ASCII and
# injective. It reads a key by its declaration, never the session locale:
# "unknown" octets are read as UTF-8, as the input boundary does, and a latin1
# key is first spelled in UTF-8 by the exact ISO 8859-1 map
# (.latin1_input_to_utf8()). A latin1 key names the same text as its UTF-8
# twin and must share its key, while its raw octets would collide with a
# different UTF-8 text (latin1 C3 A9, U+00C3 U+00A9, holds the octets of UTF-8
# U+00E9). A "bytes" key is escaped as the octets it holds.
#
# Octets are data, so a leading U+FEFF is escaped like every other code point:
# no placeholder splice is needed, and an invalid-UTF-8 key takes the same
# path as a valid one. The caches live in memory only, so a change of scheme
# invalidates nothing persistent.
.cache_key_ascii <- function(keys) {
  na <- is.na(keys)
  keys <- .latin1_input_to_utf8(keys)
  # Byte mode reads the octets whatever the mark says, so no declaration is
  # needed. Called directly rather than through .bytes_detect(): this is the
  # cache's per-lookup path, the pattern is a fixed octet class with none of
  # the constructs that wrapper refuses, and its pattern check would cost more
  # than the match. grepl() gives FALSE, not NA, for an NA key, so NA keys are
  # never `wide`.
  wide <- grepl("[\\x80-\\xff]", keys, perl = TRUE, useBytes = TRUE)
  out <- .cache_key_escape(keys, wide)
  out[na] <- "\\zNA"
  out
}

# The lowercase hex digits, as octets.
.HEX_DIGIT_OCTETS <- charToRaw("0123456789abcdef")

# Each octet's spelling in a cache key, for .cache_key_escape(): column b + 1
# holds the spelling of octet b in its first .CACHE_KEY_OCTET_WIDTH[b + 1]
# rows. Octet 0 cannot occur in an R string; its column is unused.
.CACHE_KEY_OCTET_WIDTH <- c(rep(1L, 92L), 2L, rep(1L, 35L), rep(4L, 128L))
.CACHE_KEY_OCTET_SPELLING <- local({
  m <- matrix(as.raw(0L), 4L, 256L)
  m[1L, ] <- as.raw(0:255)
  m[1:2, 93L] <- charToRaw("\\\\")
  high <- 128:255
  m[1L, high + 1L] <- charToRaw("\\")
  m[2L, high + 1L] <- charToRaw("x")
  m[3L, high + 1L] <- .HEX_DIGIT_OCTETS[high %/% 16L + 1L]
  m[4L, high + 1L] <- .HEX_DIGIT_OCTETS[high %% 16L + 1L]
  m
})

# The non-NA spellings of .cache_key_ascii(). A key with no octet at or above
# 0x80 (`wide` FALSE) only has each `\` doubled, in one vectorized gsub().
# Only the wide keys are taken apart into octets, all at once: each octet's
# spelling is read from .CACHE_KEY_OCTET_SPELLING, the spellings are joined
# into one ASCII string, and that is cut back into keys at their spelled
# widths.
.cache_key_escape <- function(keys, wide) {
  out <- unname(keys)
  narrow <- !wide
  if (any(narrow)) {
    out[narrow] <- gsub("\\", "\\\\", out[narrow], fixed = TRUE,
                        useBytes = TRUE)
  }
  if (any(wide)) {
    octets <- lapply(out[wide], charToRaw)
    byte <- as.integer(unlist(octets, use.names = FALSE)) + 1L
    width <- .CACHE_KEY_OCTET_WIDTH[byte]
    spelled <- rawToChar(
      .CACHE_KEY_OCTET_SPELLING[cbind(sequence(width), rep(byte, width))]
    )
    end <- cumsum(width)[cumsum(lengths(octets))]
    out[wide] <- substring(spelled, c(1L, end[-length(end)] + 1L), end)
  }
  out
}

# R caps a variable name at 10,000 bytes: exists/get/assign/mget raise
# "variable names are limited to 10000 bytes" on a longer one (a name of
# exactly 10,000 bytes is accepted). A derived key past the cap therefore
# bypasses the cache -- a miss on lookup, a no-op on store -- so a long URL is
# simply recomputed. The derived key is pure ASCII (bytes == characters). An
# ASCII octet costs one byte of it (`\` two) and a non-ASCII octet four, so a
# mostly-ASCII URL reaches the cap at about its ASCII length, and a URL of
# non-ASCII text at about a quarter of it (RURL-tlmoybsl).
.CACHE_KEY_MAX_BYTES <- 10000L

# Whether each already-derived key can be used as an environment name.
# Vectorized C (nchar), so the warm path pays one pass over the key vector.
.cache_key_usable <- function(keys) {
  nchar(keys, type = "bytes") <= .CACHE_KEY_MAX_BYTES
}

# Look up `key` in the named cache. Returns the stored value (which may be
# NULL), or .rurl_cache_sentinel on a miss / when the cache is disabled / when
# the key is too long to be a variable name.
.cache_get <- function(cache_name, key) {
  if (!.cache_enabled(cache_name)) {
    return(.rurl_cache_sentinel)
  }
  env <- .rurl_cache[[cache_name]]
  key <- .cache_key_ascii(key)
  if (!.cache_key_usable(key)) {
    return(.rurl_cache_sentinel)
  }
  if (exists(key, envir = env, inherits = FALSE)) {
    get(key, envir = env, inherits = FALSE)
  } else {
    .rurl_cache_sentinel
  }
}

# Store `value` under `key` in the named cache, respecting the enable switch
# and (for full_parse) the max-entry bound. When adding a new key to a full
# full_parse cache, the cache is reset first so peak memory never exceeds the
# configured maximum. puny_encode/puny_decode are unbounded by design (they
# stay small — bounded by the number of unique hosts/labels, not URL+option
# combinations).
.cache_set <- function(cache_name, key, value) {
  .cache_set_derived(cache_name, .cache_key_ascii(key), value)
}

# Store `value` under an already-ASCII-derived `key` (see .cache_key_ascii()).
# Split out so .cache_set_many() can derive the whole key vector in one
# vectorized call instead of once per element on the cold parse path. A key too
# long to be a variable name is not stored (see .CACHE_KEY_MAX_BYTES), and is
# skipped before the bound check so it never triggers a full_parse reset.
.cache_set_derived <- function(cache_name, key, value) {
  if (!.cache_enabled(cache_name) || !.cache_key_usable(key)) {
    return(invisible(NULL))
  }
  env <- .rurl_cache[[cache_name]]
  if (cache_name == "full_parse" && is.finite(.rurl_config$full_parse_max)) {
    cache_full_for_new_key <- length(env) >= .rurl_config$full_parse_max &&
      !exists(key, envir = env, inherits = FALSE)
    if (cache_full_for_new_key) {
      .rurl_cache$full_parse <- new.env(parent = emptyenv())
      env <- .rurl_cache$full_parse
    }
  }
  assign(key, value, envir = env)
  invisible(NULL)
}

# Batch lookup: return a list aligned to `keys`, each element the stored value
# (which may be NULL) or .rurl_cache_sentinel on a miss / when the cache is
# disabled. One mget() over the whole key vector powers the vector-level warm
# path in ._parse_urls_cached(). `keys` must already be unique. A key too long
# to be a variable name reads as a miss and is kept out of the mget() call.
.cache_get_many <- function(cache_name, keys) {
  n <- length(keys)
  if (n == 0L) {
    return(list())
  }
  if (!.cache_enabled(cache_name)) {
    return(rep(list(.rurl_cache_sentinel), n))
  }
  env <- .rurl_cache[[cache_name]]
  keys <- .cache_key_ascii(keys)
  usable <- .cache_key_usable(keys)
  if (all(usable)) {
    return(mget(
      keys,
      envir = env,
      inherits = FALSE,
      ifnotfound = list(.rurl_cache_sentinel)
    ))
  }
  out <- rep(list(.rurl_cache_sentinel), n)
  if (any(usable)) {
    out[usable] <- mget(
      keys[usable],
      envir = env,
      inherits = FALSE,
      ifnotfound = list(.rurl_cache_sentinel)
    )
  }
  out
}

# Batch store: the same result as .cache_set() on each key in turn. Keys are
# ASCII-derived once for the whole vector.
#
# length() of an environment walks its whole hash table, so asking it before
# each entry made a cold parse quadratic in the entries held. It is asked once:
# a batch that fits whole is stored whole. One that might reach the bound goes
# in entry by entry through .cache_set_derived(), whose reset watermark keeps
# the peak size at max_full_parse even mid-batch.
.cache_set_many <- function(cache_name, keys, values) {
  if (length(keys) == 0L || !.cache_enabled(cache_name)) {
    return(invisible(NULL))
  }
  keys <- .cache_key_ascii(keys)
  env <- .rurl_cache[[cache_name]]
  fits <- cache_name != "full_parse" ||
    length(env) + length(keys) <= .rurl_config$full_parse_max
  if (fits) {
    usable <- .cache_key_usable(keys)
    entries <- values[usable]
    names(entries) <- keys[usable]
    list2env(entries, envir = env)
  } else {
    for (i in seq_along(keys)) {
      .cache_set_derived(cache_name, keys[[i]], values[[i]])
    }
  }
  invisible(NULL)
}

#' Inspect the rurl memoization caches
#'
#' Reports the number of entries currently held in each memoization cache,
#' along with whether the cache is enabled and any configured entry bound.
#'
#' @return A data.frame with one row per cache (\code{full_parse},
#'   \code{puny_encode}, \code{puny_decode}) and columns \code{entries},
#'   \code{enabled}, and \code{max_entries}.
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
#' Disabling a cache stops new writes to it (existing entries are left in
#' place until \code{\link{rurl_clear_caches}} is called). When
#' \code{full_parse} reaches \code{max_full_parse} entries, the \emph{entire}
#' cache is cleared before the next new entry is stored, so its peak size never
#' exceeds the bound. This is a hard reset-watermark, not an LRU or FIFO
#' eviction policy: \code{max_full_parse} caps peak memory, but is \emph{not} a
#' working-set size — once the bound is hit the cache empties completely and
#' rebuilds from scratch. The default bound is \code{100000} unique url ×
#' core-option combinations (the cache stores the option-independent parse core,
#' keyed by url, protocol/scheme handling and
#' \code{tld_source}; set \code{max_full_parse = Inf} for the historical
#' unbounded behavior). Parsing fills it, and so do
#' \code{\link{serialize_url}}, \code{\link{format_url}},
#' \code{\link{get_url_key}} and the helpers that describe a URL, such as
#' \code{\link{get_url_diagnostics}} and \code{\link{check_hosts}}. A key is
#' parsed with scheme inference, so its entries are separate from those of a
#' default parse. The cached domain and TLD do not notice a new session-wide
#' suffix list: call \code{\link{rurl_clear_caches}} after
#' \code{pslr::psl_use()}. The
#' \code{puny_encode} and \code{puny_decode} caches are unbounded by design
#' (each stays small — bounded by the number of unique hosts/labels seen, not
#' URL+option combinations).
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
#' rurl_cache_config(max_full_parse = 10000)
#' rurl_cache_config(puny_encode = FALSE)
#' rurl_cache_config() # inspect current configuration
rurl_cache_config <- function(full_parse = NULL,
                              puny_encode = NULL,
                              puny_decode = NULL,
                              max_full_parse = NULL) {
  if (!is.null(full_parse)) {
    .rurl_config$full_parse_enabled <-
      .cache_flag_or_stop(full_parse, "full_parse")
  }
  if (!is.null(puny_encode)) {
    .rurl_config$puny_encode_enabled <-
      .cache_flag_or_stop(puny_encode, "puny_encode")
  }
  if (!is.null(puny_decode)) {
    .rurl_config$puny_decode_enabled <-
      .cache_flag_or_stop(puny_decode, "puny_decode")
  }
  if (!is.null(max_full_parse)) {
    .rurl_config$full_parse_max <- .validate_max_full_parse(max_full_parse)
  }
  invisible(rurl_cache_info())
}

# Validate a single enable/disable flag, returning it or stopping with the
# field-named error used by rurl_cache_config().
.cache_flag_or_stop <- function(value, name) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) {
    stop(
      sprintf("%s must be a single non-NA logical (TRUE or FALSE).", name),
      call. = FALSE
    )
  }
  value
}

# Validate the full_parse cache bound: a single integer >= 1, or Inf.
.validate_max_full_parse <- function(max_full_parse) {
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
