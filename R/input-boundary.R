# How rurl reads a caller's string: the input boundary and the helpers it is
# made of. They change no text. They settle which encoding a string's bytes are
# read in, so the parse does not depend on the session locale or on the mark
# the caller's string carries. Loaded early because the cache key and most
# readers call them.

# A vector or list as the strings it holds, one for each element, without
# attributes: a factor's labels, and NA for an element that isn't one string,
# such as NULL or a number. `as.character()` would make the text "NULL" of the
# first, which reads as a URL (#125). A list with a class can keep its elements
# in several parts, such as a `POSIXlt` date with its time zone, so its own
# `length()` and `[[` say what an element is.
.url_strings <- function(url) {
  if (is.factor(url)) {
    url <- as.character(url)
  }
  if (inherits(url, "POSIXlt") || !(is.character(url) || is.list(url))) {
    return(rep(NA_character_, length(url)))
  }
  if (is.list(url) && is.object(url)) {
    url <- lapply(seq_along(url), function(i) url[[i]])
  }
  attributes(url) <- NULL
  if (is.character(url)) {
    return(url)
  }
  vapply(
    url,
    function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
    character(1)
  )
}

# The `url` argument of a function that takes a vector of strings: as given, a
# factor as its labels, and a logical vector of nothing but NA, which is how R
# reads an empty column of a file, as missing strings. Anything else, such as a
# parsed object, is an error. `arg` is what the function calls the argument.
.url_vector <- function(url, arg = "url") {
  if (is.character(url)) {
    return(url)
  }
  if (is.factor(url)) {
    return(as.character(url))
  }
  if (is.logical(url) && all(is.na(url))) {
    return(rep(NA_character_, length(url)))
  }
  stop(
    "`", arg, "` must be a character vector of URL strings; ",
    "pass the URL, not a parsed object.",
    call. = FALSE
  )
}

# Neutralize bytes-marked input to NA before it can reach any string operation.
#
# `Encoding(x) <- "bytes"` is R's declaration that a value is NOT text, and
# stringi honors it by refusing such a string WHOLESALE: `stri_escape_unicode()`
# inside `.cache_key_ascii()` throws "bytes encoding is not supported by this
# function" before the parse has even begun. That throw took the entire
# vectorized call with it -- `get_host()` over 1000 URLs lost all 1000 because
# one row carried a bytes mark (RURL-jttoigtc). Same broken promise as
# RURL-kmpnbvdl, at a different seam and with a different trigger: kmpnbvdl's
# guards scope on `validUTF8()` and on `Encoding()` being "UTF-8"/"latin1", and
# a "bytes" mark is neither, so they never see this row.
#
# NA, not a repair. There is no locale-free reading of a value whose author has
# declared it is not text, so `error` is the correct VERDICT here -- it is only
# the THROW that is wrong. Mapping to NA puts the row on the existing null-row
# path, where it reports `parse_status` "error" exactly like NA and "" input,
# and it costs no new column or field (ADR 0006).
#
# Deliberately NOT applied to `original_url`: safe_parse_urls() restores that
# column from the untouched input vector, so the caller still gets their own
# bytes back in the echo and can see WHICH row was refused.
#
# Reached through .prepare_url_input(), the one input boundary, below.
# Idempotent and O(n) in C, so calling it at more than one seam is cheap. Every
# function that reads the string itself calls it: a sibling reader of the same
# vector that skipped it threw on a bytes row even with the funnel guarded. The
# measured case was a `mailto:` row AND a bytes row under
# `scheme_acceptance = "general"` in one safe_parse_urls() call, through a
# parse-table mask that RURL-ezzhzoyf has since removed;
# test-locale-invariance.R keeps that batch.
.neutralize_bytes_input <- function(url) {
  bytes <- Encoding(url) == "bytes"
  if (any(bytes)) {
    url[bytes] <- NA_character_
  }
  url
}

# Re-spell latin1-marked input as UTF-8 before anything reads it
# (RURL-buemdwcq).
#
# A latin1 mark declares that octet 0xNN is the character U+00NN, so
# "http://h/?\xfc" marked latin1 IS "http://h/?\u00fc": R compares the two
# equal, `unique()` folds them, and the parse cache keys them alike. The parse
# did not read them alike. Only the whatwg web route's encoders honored the
# mark; elsewhere the octet went through as a byte, so under `NULL` the query
# became `%FC` where the twin's is `%C3%BC`, under `rfc3986` a UTF-8-marked
# string holding the lone, invalid octet 0xFC, and a non-ASCII host or any
# general-routed row failed. The shared cache key then served whichever twin
# was parsed first to the other, so a row's value depended on call order.
#
# The conversion is the exact ISO 8859-1 map, in base R (RURL-yyeohqah, ADR
# 0019): octet 0xNN becomes code point U+00NN, so 0x80-0x9F are the C1
# controls U+0080-U+009F, as the whatwg route reads them. It never consults
# the session locale. `enc2utf8()` and `iconv(from = "latin1")` are not used:
# R's own translation reads 0x80-0x9F as CP1252 on Windows (see
# test-locale-invariance.R, section 5).
#
# Called by .prepare_url_input(), below, which every entry point goes
# through, by the cache key (.cache_key_ascii()), and by the parameter-name
# globs (.compile_param_matcher() for the patterns, .param_matches() for the
# names).
.latin1_input_to_utf8 <- function(url) {
  latin1 <- !is.na(url) & Encoding(url) == "latin1"
  if (any(latin1)) {
    url[latin1] <- vapply(
      url[latin1], function(s) intToUtf8(as.integer(charToRaw(s))),
      character(1L), USE.NAMES = FALSE
    )
  }
  url
}

# The one input boundary (RURL-cwzickqy). R hands rurl a string in one of four
# representations -- UTF-8, latin1, bytes, or unmarked native bytes that may
# not be valid UTF-8 -- and every entry point that reshapes a URL string used
# to prepare them itself. The copies drifted: the parse seams ran both helpers
# above, serialize_url(), the host helpers, get_mailto_recipients() and
# resolve_url() copied only the latin1 half, and check_schemes() scanned the raw
# string. A bytes row then threw out of the whole call at every entry point but
# the parse, and resolve_url() read an invalid-UTF-8 row by the session locale.
#
# Returns `list(url, decodable)`:
#
#   * `url`: the input with a bytes-marked element as NA
#     (.neutralize_bytes_input()), a latin1 element re-spelled as UTF-8
#     (.latin1_input_to_utf8()), and an unmarked element declared UTF-8 with
#     `Encoding<-`, never `enc2utf8()`, which would transcode from the session
#     locale. The bytes do not move, only the reading of them stops depending
#     on LC_CTYPE (the rule .rfc3986_declare_native_utf8() and
#     .mark_host_utf8() already apply further in). An element already marked
#     UTF-8 is untouched.
#   * `decodable`: per element, whether `url` is valid UTF-8 (TRUE for NA, which
#     has nothing to decode). The boundary reports the verdict and does not act
#     on it: whether an undecodable string is an error, or is read with
#     U+FFFD replacement, is the parser's question under each standard, and
#     the parsers answer it today (the whatwg arm replaces, the rfc3986 arm
#     rejects). An entry point that cannot hand the row to a parser acts on
#     the verdict itself, as that parser would: resolve_url() reshapes both
#     operands as strings first, so it reads an undecodable one as U+FFFD
#     under whatwg and as NA under rfc3986.
#
# Ownership. The function that READS a URL string calls this, not its caller:
# the parse funnel (._stage_a_rows_cached()) and the scalar and vector parse
# entries, the serializer record (.fsss_record_vec(), behind serialize_url(),
# format_url() and the key), the key state, and every export that reads the
# string itself before or beside those (resolve_url(),
# get_mailto_recipients()). A wrapper that only forwards the
# string to one of them is prepared by it and cannot skip it. It is idempotent,
# so a string prepared twice is the string prepared once. What an output
# ECHOES (safe_parse_urls()'s `original_url`, check_schemes()'s `url`, the
# recipient table's `url`) is the caller's own element, never this one.
# test-input-boundary.R holds every export to it.
#
# ASCII fast path: a vector with no non-ASCII element (nearly every call)
# returns as it came, with an unnamed verdict. Base `Encoding()` reads the
# marks (RURL-yyeohqah, ADR 0019). It reports an ASCII element and an unmarked
# non-ASCII one alike as "unknown", so the unmarked elements are told apart by
# a byte-mode scan for an octet at or above 0x80. A non-character `url` (a
# number, a logical NA) has no marks and returns as it came.
.prepare_url_input <- function(url) {
  if (!is.character(url)) {
    return(list(url = url, decodable = rep(TRUE, length(url))))
  }
  enc <- Encoding(url)
  native <- enc == "unknown"
  if (any(native)) {
    high <- .bytes_detect(url[native], "[\\x80-\\xff]")
    native[native] <- !is.na(high) & high
  }
  if (!any(native) && all(enc == "unknown")) {
    return(list(url = url, decodable = rep(TRUE, length(url))))
  }
  url <- .latin1_input_to_utf8(.neutralize_bytes_input(url))
  if (any(native)) {
    Encoding(url[native]) <- "UTF-8"
  }
  list(url = url, decodable = is.na(url) | validUTF8(url))
}

# Declare (not convert) the parsed host as UTF-8. The web-route parser hands
# back the host as raw bytes marked "unknown" (native), so under a non-UTF-8
# LC_CTYPE (e.g. LC_ALL=C, which win-builder uses) downstream consumers --
# `pslr` and `punycoder::host_normalize()` -- re-decode those bytes in the
# session locale and disagree with a UTF-8 session: `pslr` returns NA (domain /
# tld / *_ascii / *_unicode all NA) and `host_normalize()` flips the WHATWG
# UTS-46 fatal gate. Marking the bytes UTF-8 makes the whole pipeline
# locale-invariant. It must be `Encoding<-` and NOT `enc2utf8()`: `enc2utf8()`
# *transcodes* from the session locale, which is the locale-sensitive step this
# is fixing. Bytes are untouched; NA elements keep their NA-ness.
.mark_host_utf8 <- function(x) {
  if (length(x) == 0L) {
    return(x)
  }
  ok <- !is.na(x)
  if (any(ok)) {
    Encoding(x[ok]) <- "UTF-8"
  }
  x
}
