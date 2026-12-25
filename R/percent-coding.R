# --- In-tree percent-coding primitives ---------------------------------------
#
# `.pct_escape()` / `.pct_unescape()` are the in-tree replacements for
# `curl::curl_escape()` / `curl::curl_unescape()` (RURL-robgajml). They are
# deliberately BYTE-EXACT with libcurl's `curl_easy_escape()` /
# `curl_easy_unescape()` on every reachable input, so swapping them in is a
# no-op on output -- the point of this seam is to shrink the libcurl surface,
# not to change what rurl emits. Two documented deviations, both of them
# strictly local improvements, are listed on each function.
#
# They are NOT the WHATWG component serializers.
# `.whatwg_component_percent_encode()`, at the end of this file, preserves
# existing percent spellings and encodes a per-component set; these two are the
# plain RFC 3986 unreserved-set escape and the permissive decode that rurl's
# non-WHATWG presentation paths have always used. Do not merge them.

# Byte -> output-chunk lookup, one entry per octet value (index = byte + 1).
# Unreserved octets (RFC 3986 section 2.3: ALPHA / DIGIT / "-" / "." / "_" /
# "~") map to themselves; every other octet maps to its uppercase triplet.
# libcurl's escape set is exactly this -- it is NOT locale-dependent, unlike a
# naive `isalnum()`.
.pct_escape_table <- local({
  out <- sprintf("%%%02X", 0:255)
  keep <- c(0x30:0x39, 0x41:0x5A, 0x61:0x7A, 0x2DL, 0x2EL, 0x5FL, 0x7EL)
  out[keep + 1L] <- vapply(
    keep, function(b) rawToChar(as.raw(b)), character(1), USE.NAMES = FALSE
  )
  out
})

# Render one string as the UTF-8 octets the percent-coding is defined over.
#
# libcurl's R wrappers run `enc2utf8()` first. That is the locale sensitivity
# this codebase has been bitten by before (see
# `.whatwg_component_percent_encode()`): a string marked "unknown" carries
# native bytes, and under a non-UTF-8 locale `enc2utf8()` RE-DECODES already-
# UTF-8 octets into mojibake. Declaring instead (`Encoding<-`, bytes untouched)
# reads the exact octets in every locale, and is identical to `enc2utf8()` in a
# UTF-8 session.
#
# The declaration is UNCONDITIONAL, including for a latin1-MARKED input -- the
# one case where libcurl's transcode would differ. `enc2utf8()` is barred from
# the whole namespace by the locale-invariance meta-guard
# (tests/testthat/test-locale-invariance.R), and rurl declares UTF-8 on the way
# in and out (`.mark_host_utf8()` / `.mark_result_utf8()`), so a latin1-marked
# string does not reach this seam.
.pct_as_utf8 <- function(s) {
  Encoding(s) <- "UTF-8"
  s
}

.pct_escape_one <- function(s) {
  if (is.na(s)) {
    return(NA_character_)
  }
  if (!nzchar(s)) {
    return("")
  }
  bytes <- as.integer(charToRaw(.pct_as_utf8(s)))
  paste(.pct_escape_table[bytes + 1L], collapse = "")
}

# Percent-encode every octet outside the RFC 3986 unreserved set, uppercase hex.
# Vectorized; `character(0)` in, `character(0)` out. Output is ASCII by
# construction, so it carries no encoding mark.
#
# Deviation from `curl::curl_escape()`: NA propagates as NA instead of being
# stringified to the literal `"NA"` (which is what `as.character()` on the C
# side yields). Every call site guards or masks NA before reaching here, so the
# deviation is unreachable today; propagating is the behavior a caller that
# stops guarding would want.
.pct_escape <- function(x) {
  x <- as.character(x)
  if (length(x) == 0L) {
    return(character(0))
  }
  out <- x
  ok <- !is.na(x)
  # A string made only of unreserved octets escapes to itself; skipping the
  # byte walk for it is what keeps the common path (ordinary path segments,
  # ordinary query keys) cheap.
  todo <- ok & grepl("[^A-Za-z0-9._~-]", x, useBytes = TRUE)
  if (any(todo)) {
    out[todo] <- vapply(
      x[todo], .pct_escape_one, character(1), USE.NAMES = FALSE
    )
  }
  out
}

.pct_unescape_one <- function(s) {
  if (is.na(s)) {
    return(NA_character_)
  }
  s <- .pct_as_utf8(s)
  # `useBytes` on both scans: a declared-UTF-8 string can hold invalid octets
  # (a `%FF` decode, or invalid input passed straight through), and a validity-
  # checking scan would warn on it where libcurl silently does not.
  if (!grepl("%", s, fixed = TRUE, useBytes = TRUE)) {
    return(s)
  }
  raw_in <- charToRaw(s)
  n <- length(raw_in)
  # Byte offsets, not character offsets: a literal run between two triplets can
  # hold multibyte UTF-8, and it is sliced out of `raw_in` by position.
  starts <- as.integer(
    gregexpr("%[0-9A-Fa-f]{2}", s, perl = TRUE, useBytes = TRUE)[[1]]
  )
  if (starts[1L] == -1L) {
    return(s)
  }

  chunks <- vector("list", 2L * length(starts) + 1L)
  k <- 0L
  pos <- 1L
  for (st in starts) {
    if (st > pos) {
      k <- k + 1L
      chunks[[k]] <- raw_in[pos:(st - 1L)]
    }
    value <- strtoi(rawToChar(raw_in[(st + 1L):(st + 2L)]), base = 16L)
    k <- k + 1L
    # An R string cannot hold the NUL a `%00` decodes to, so the triplet stays
    # as written and the rest of the value still decodes (RURL-fpujlvoq). It
    # used to end the result, as libcurl's NUL-terminated string does, so a
    # path or query lost everything after it, though `%00` is URI data (RFC
    # 3986 sections 2.1 and 2.4). Dropping the NUL instead would make `a%00b`
    # read as `ab`. A caller that must judge the NUL itself, the mailto field
    # decode, tests for the triplet before it decodes.
    chunks[[k]] <- if (value == 0L) raw_in[st:(st + 2L)] else as.raw(value)
    pos <- st + 3L
  }
  if (pos <= n) {
    k <- k + 1L
    chunks[[k]] <- raw_in[pos:n]
  }

  if (k == 0L) {
    return("")
  }
  out <- rawToChar(unlist(chunks[seq_len(k)], use.names = FALSE))
  # libcurl's wrapper marks its result UTF-8 unconditionally; R ignores the mark
  # on a pure-ASCII string, so this matches for both.
  Encoding(out) <- "UTF-8"
  out
}

# Percent-decode every `%XX` triplet, leaving a malformed `%` (not followed by
# two hex digits) byte-for-byte alone. Lowercase hex decodes. `+` is NOT treated
# as a space -- callers that want form decoding do that themselves. Vectorized.
#
# Deviation from `curl::curl_unescape()`: NA propagates as NA rather than
# decoding the literal `"NA"`. As with `.pct_escape()`, no live call site can
# reach it.
.pct_unescape <- function(x) {
  x <- as.character(x)
  if (length(x) == 0L) {
    return(character(0))
  }
  out <- x
  ok <- !is.na(x)
  todo <- ok & grepl("%", x, fixed = TRUE, useBytes = TRUE)
  # Nothing to decode: the value is the input, but the UTF-8 declaration still
  # has to happen (libcurl's wrapper marks unconditionally). One vectorized
  # assignment is what keeps the no-triplet path cheap.
  pass <- ok & !todo
  if (any(pass)) {
    Encoding(out[pass]) <- "UTF-8"
  }
  if (any(todo)) {
    out[todo] <- vapply(
      x[todo], .pct_unescape_one, character(1), USE.NAMES = FALSE
    )
  }
  out
}

# WHATWG component serializer core: encode C0 controls, non-ASCII UTF-8 bytes,
# and the component-specific encode set, while preserving every existing
# percent sign spelling so `%2e`, `%2E`, `%`, and `%2z` do not get decoded,
# hex-normalized, or double-encoded.
#
# ONE TOKEN PER OCTET. The output is a pure function of each input octet on
# its own: C0 controls (0x00-0x1F), DEL and every octet >= 0x80 become an
# uppercase `%XX` triplet, so do the members of `encode_set`, and every other
# printable ASCII octet passes through. `%` and the hex digits are printable
# ASCII and no WHATWG encode set names them, so an existing triplet (`%2e`) and
# a malformed one (`%`, `%2z`) both pass through verbatim -- which is what the
# former per-byte loop's special `%XX` re-emit branch did, and why that branch
# never changed a byte. `.whatwg_encode_table()` refuses a set that would break
# this (one naming `%` or a hex digit), because the re-emit rule would then
# disagree with a plain lookup.
#
# That makes the encoder a table lookup, and the lookup vectorizes: one
# `grepl()` finds the rows holding an octet that changes, and those rows go
# through ONE `paste()` / `charToRaw()` / table index / `rawToChar()` /
# `substring()` pass together, instead of an R-level loop per octet per row
# (RURL-khcicsca: about 1 us per byte before). Rows with nothing to change, NA
# and "" come back as they went in.
#
# The byte extraction is the INPUT-side counterpart of the host chokepoint's
# `.mark_host_utf8()`. This used to read `charToRaw(enc2utf8(x))`, and that
# `enc2utf8()` was the locale sensitivity: a path/query/fragment carrying
# non-ASCII arrives here marked "unknown" (native bytes -- the host chokepoint
# covers the host only), so under `LC_ALL=C` `enc2utf8()` RE-DECODES those UTF-8
# bytes as single native characters and `/école` serialized as
# `/%3Cc3%3E%3Ca9%3Ecole` instead of `/%C3%A9cole`. `.mark_host_utf8()` DECLARES
# instead (`Encoding<-`, bytes untouched) and `charToRaw()` then reads the exact
# UTF-8 octets WHATWG's percent-encode set is defined over, in every locale. In
# a UTF-8 session this is byte-for-byte the old behavior (`enc2utf8()` on
# already-UTF-8 bytes is the identity).
#
# The declaration is also what makes the batched `paste()` safe: it gives
# every non-ASCII row the SAME mark (ASCII rows carry none), so `paste()` has
# nothing to translate and concatenates the octets as they are. With mixed
# marks it would transcode a latin1-marked row to UTF-8 first and change its
# octets. The output is ASCII by construction, so it carries no mark.
#
# Vectorized over `x`; the scalar call `(x, integer(0))` the opaque-host parser
# makes (R/parse-state.R) is the length-one case. `batch_bytes` exists so a
# test can force several batches; callers leave it alone.
.whatwg_component_percent_encode <- function(x, encode_set,
                                             batch_bytes = 4194304) {
  out <- x
  todo <- which(!is.na(x) & grepl(
    .whatwg_encode_pattern(encode_set), x, perl = TRUE, useBytes = TRUE
  ))
  if (length(todo) == 0L) {
    return(out)
  }
  tab <- .whatwg_encode_table(encode_set)
  s <- .mark_host_utf8(x[todo])
  n_bytes <- nchar(s, type = "bytes")
  # Batches of about `batch_bytes` input octets bound the transient index
  # vectors (two integers per output octet). Ordinary input is one batch.
  batch <- cumsum(as.numeric(n_bytes)) %/% batch_bytes
  for (b in unique(batch)) {
    rows <- which(batch == b)
    out[todo[rows]] <- .whatwg_encode_batch(s[rows], n_bytes[rows], tab)
  }
  out
}

# Encode a batch of non-empty, same-mark rows: one octet pass, then cut the
# concatenated ASCII output back into rows. Octet `b` emits the first
# `tab$width[b + 1]` octets of column `b + 1` of `tab$octets`, so a row's
# output length is its octet count plus two per octet that became a triplet.
.whatwg_encode_batch <- function(s, n_bytes, tab) {
  bytes <- as.integer(charToRaw(paste(s, collapse = "")))
  width <- tab$width[bytes + 1L]
  octets <- tab$octets[rep.int(bytes * 3L, width) + sequence(width)]
  out_end <- cumsum(width)[cumsum(n_bytes)]
  out_start <- c(1L, out_end[-length(out_end)] + 1L)
  substring(rawToChar(octets), out_start, out_end)
}

# Encode tables and prefilter patterns, built once per distinct encode set.
.whatwg_encode_cache <- new.env(parent = emptyenv())

.whatwg_encode_key <- function(encode_set) {
  paste(sort(unique(as.integer(encode_set))), collapse = ",")
}

# The octet -> output table for one encode set: `octets` is a 3 x 256 raw
# matrix whose column `b + 1` holds octet `b`'s output -- `%` and two uppercase
# hex digits, or the octet itself in row 1 -- and `width` says how many of
# those three rows it uses (3, or 1 for a pass-through octet).
.whatwg_encode_table <- function(encode_set) {
  key <- paste0("tab:", .whatwg_encode_key(encode_set))
  tab <- .whatwg_encode_cache[[key]]
  if (!is.null(tab)) {
    return(tab)
  }
  passthrough <- c(0x25L, 0x30:0x39, 0x41:0x46, 0x61:0x66)
  if (any(encode_set %in% passthrough)) {
    stop(
      "internal error: a WHATWG encode set may not name `%` or a hex digit; ",
      "the table lookup relies on both passing through.",
      call. = FALSE
    )
  }
  hex <- charToRaw("0123456789ABCDEF")
  octets <- rbind(
    rep(charToRaw("%"), 256L), hex[0:255 %/% 16L + 1L], hex[0:255 %% 16L + 1L]
  )
  keep <- setdiff(0x20:0x7e, encode_set)
  octets[1L, keep + 1L] <- as.raw(keep)
  width <- rep(3L, 256L)
  width[keep + 1L] <- 1L
  tab <- list(octets = octets, width = width)
  assign(key, tab, envir = .whatwg_encode_cache)
  tab
}

# PCRE byte-mode class matching any octet the table changes: C0, DEL, every
# octet >= 0x80, and the encode set.
.whatwg_encode_pattern <- function(encode_set) {
  key <- paste0("pat:", .whatwg_encode_key(encode_set))
  pat <- .whatwg_encode_cache[[key]]
  if (!is.null(pat)) {
    return(pat)
  }
  pat <- paste0(
    "[\\x00-\\x1f\\x7f-\\xff",
    paste(sprintf("\\x%02x", unique(as.integer(encode_set))), collapse = ""),
    "]"
  )
  assign(key, pat, envir = .whatwg_encode_cache)
  pat
}
