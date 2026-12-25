# The rurl memoization caches: their registry, their storage and the helpers
# that read and write them. Loaded early because the host helpers and the parse
# call them. The public cache functions and the setup at load are in zzz.R.
#
# The caches only memoize rurl's own work: the option-independent parse core
# (Stage A -- see ._parse_urls_cached; still named the "full_parse" cache for
# API stability) and the Punycode encode/decode round-trips used to reconstruct
# hosts. Public Suffix List data and matching live in pslr (queried via the
# .psl_* helpers in domain.R), which caches its own results.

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

# Store `value` under `key` in the named cache: a batch of one.
.cache_set <- function(cache_name, key, value) {
  .cache_set_many(cache_name, key, list(value))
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

# How many entries a cache holds. length() of an environment walks its whole
# hash table, so never ask this once per entry: that made a cold parse quadratic
# in the entries held.
.cache_count <- function(env) {
  length(env)
}

# Batch store: put each value under its key, respecting the enable switch and
# (for full_parse) the max-entry bound. A new key for a full full_parse cache
# empties it first, in the middle of a batch too, so peak memory never exceeds
# the configured maximum. puny_encode/puny_decode are unbounded by design (they
# stay small: bounded by the number of unique hosts/labels, not URL+option
# combinations). A key too long to be a variable name is not stored (see
# .CACHE_KEY_MAX_BYTES) and never triggers a reset.
#
# The entries held are counted once, and the count kept from there.
.cache_set_many <- function(cache_name, keys, values) {
  if (length(keys) == 0L || !.cache_enabled(cache_name)) {
    return(invisible(NULL))
  }
  # Keys are ASCII-derived once for the whole vector.
  keys <- .cache_key_ascii(keys)
  env <- .rurl_cache[[cache_name]]
  bound <- if (cache_name == "full_parse") .rurl_config$full_parse_max else Inf
  held <- if (is.finite(bound)) .cache_count(env) else 0
  for (i in which(.cache_key_usable(keys))) {
    if (is.finite(bound) && !exists(keys[[i]], envir = env, inherits = FALSE)) {
      if (held >= bound) {
        env <- new.env(parent = emptyenv())
        .rurl_cache[[cache_name]] <- env
        held <- 0
      }
      held <- held + 1
    }
    assign(keys[[i]], values[[i]], envir = env)
  }
  invisible(NULL)
}
