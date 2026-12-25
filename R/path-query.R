# Low-level path normalization and query-string parsing helpers.

# Internal helper to collapse duplicate slashes in paths
._collapse_path_slashes <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }
  gsub("/+", "/", path, perl = TRUE)
}

# The two dot-segment removers, `._remove_dot_segments()` (RFC 3986 section
# 5.2.4) and `._remove_dot_segments_whatwg()`, share one walk and differ only
# in which whole segments are dot atoms: `atom` is the spelling, `kind` is 1
# for a single dot and 2 for a double dot.
.RFC_DOT_ATOMS <- list(atom = c(".", ".."), kind = 1:2)

# WHATWG reads "%2e" / "%2E" as "." in a dot atom. Kinds 3 and 4 are the same
# atoms before one LF, and count only as the last segment: the regexes this
# table replaced ended in PCRE's `$`, which also matches before a final LF.
# The WHATWG input step strips every LF, so no parsed URL reaches them.
.WHATWG_DOT_ATOMS <- local({
  one <- c(".", "%2e", "%2E")
  two <- c(outer(one, one, paste0))
  atom <- c(one, two)
  kind <- rep(1:2, c(length(one), length(two)))
  list(atom = c(atom, paste0(atom, "\n")), kind = c(kind, kind + 2L))
})

# Remove dot segments from each path; `atoms` is one of the tables above.
# Linear in path length: each path is split on "/" once, the segments are
# looked up in the table once, and what is kept is pasted once.
#
# The split is base R, never stringi: a U+FEFF that starts a path is data and
# stays on its segment, so `\ufeff..` is no dot segment (RURL-xrjtdnko). The
# "/" pasted on first makes `strsplit()`, which drops one trailing empty
# field, keep a path's own.
#
# ASCII and valid UTF-8 rows, all that the parser passes, are split together
# in bytes and declared UTF-8 again (ADR 0019). `Encoding<-` leaves ASCII
# "unknown", which is how an ASCII row is told apart. Any other row goes one
# at a time through the split that heeds its mark; an undecodable one stops.
.drop_dot_segments <- function(path, atoms) {
  todo <- which(!is.na(path) & nzchar(path))
  if (length(todo) == 0L) {
    return(path)
  }
  out <- as.vector(path)
  x <- out[todo]
  utf8 <- .bytes_utf8(x)
  plain <- Encoding(utf8) == "unknown" |
    (Encoding(x) == "UTF-8" & validUTF8(utf8))
  if (all(plain)) {
    segs <- strsplit(paste0(x, "/"), "/", fixed = TRUE, useBytes = TRUE)
  } else {
    segs <- vector("list", length(x))
    segs[plain] <- strsplit(
      paste0(x[plain], "/"), "/", fixed = TRUE, useBytes = TRUE
    )
    segs[!plain] <- lapply(x[!plain], .split_marked_path)
  }
  n <- lengths(segs)
  end <- cumsum(n)
  start <- end - n + 1L
  segs <- unlist(segs, use.names = FALSE)
  kind <- c(0L, atoms$kind)[match(segs, atoms$atom, nomatch = 0L) + 1L]
  before_lf <- which(kind > 2L)
  if (length(before_lf) > 0L) {
    kind[before_lf] <- ifelse(
      before_lf %in% end, kind[before_lf] - 2L, 0L
    )
  }
  # Unmarked non-ASCII text in a UTF-8 session comes back declared UTF-8 when
  # a double dot was resolved after it, and unmarked otherwise.
  native <- !plain & Encoding(x) == "unknown"
  native[native] <- isTRUE(l10n_info()[["UTF-8"]])
  res <- character(length(x))
  for (i in seq_along(x)) {
    row <- start[i]:end[i]
    walk <- .walk_dot_segments(kind[row])
    kept <- c(segs[row], "")[walk$keep]
    if (native[i]) {
      resolved <- seq_len(walk$resolved)
      kept[resolved] <- .bytes_utf8(kept[resolved])
    }
    res[i] <- paste(kept, collapse = "/")
  }
  res[plain] <- .bytes_utf8(res[plain])
  out[todo] <- res
  out
}

# Split one path that is not plain UTF-8 by its own encoding mark.
.split_marked_path <- function(x) {
  segs <- strsplit(paste0(x, "/"), "/", fixed = TRUE)[[1L]]
  if (anyNA(segs)) {
    stop("invalid multibyte string in a path", call. = FALSE)
  }
  segs
}

# The walk over one path's segment kinds (0 for data, 1 for a single dot, 2
# for a double dot). `keep` indexes the segments that remain, to be joined by
# "/"; `length(kind) + 1L` stands for an empty one. `resolved` counts the
# entries of `keep` that were there when the last double dot was resolved.
#
# A rooted path starts with an empty segment, so its first entry is empty and
# the join gives it its "/". Dot segments that start a rootless path are
# dropped with the "/" after them (`../a` is `a`), and a double dot that
# reaches the first segment empties it but keeps the "/" after it (`a/../b`
# is `/b`), both as section 5.2.4 does. An empty segment is a segment, and a
# dot segment at the end leaves an empty one behind.
.walk_dot_segments <- function(kind) {
  n <- length(kind)
  i <- 1L
  while (i <= n && kind[i] > 0L) {
    i <- i + 1L
  }
  keep <- integer(n + 1L)
  keep[1L] <- i
  top <- 1L
  resolved <- 0L
  while (i < n) {
    i <- i + 1L
    k <- kind[i]
    if (k == 0L) {
      top <- top + 1L
      keep[top] <- i
      next
    }
    if (k == 2L) {
      if (top > 1L) {
        top <- top - 1L
      } else {
        keep[1L] <- n + 1L
      }
      resolved <- top
    }
    if (i == n) {
      top <- top + 1L
      keep[top] <- n + 1L
    }
  }
  list(keep = keep[seq_len(top)], resolved = resolved)
}

# Internal helper to remove dot segments per RFC 3986 section 5.2.4, where
# only the literal "." and ".." are dot segments. Vectorized; NA and "" come
# back as they went in.
._remove_dot_segments <- function(path) {
  .drop_dot_segments(path, .RFC_DOT_ATOMS)
}

# Internal helper: decode ONLY unreserved percent-encoded octets (RFC 3986
# section 6.2.2.2: ALPHA / DIGIT / "-" / "." / "_" / "~"), used by the
# `url_standard = "rfc3986"` path profile (RURL-gjltzwmp). Reserved and
# non-ASCII percent-triplets (`%2F`, `%3F`, `%23`, `%C3`, ...) are left
# encoded -- this is deliberately not a full percent-decode. Any triplet left
# encoded has its hex digits canonicalized to uppercase, so `%2f`/`%2F`
# compare equal in canonical keys.
.rfc_unreserved_normalize <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }
  m <- gregexpr("%[0-9A-Fa-f]{2}", path, perl = TRUE)
  matches <- regmatches(path, m)[[1]]
  if (length(matches) == 0L) {
    return(path)
  }
  codes <- strtoi(substring(matches, 2L, .Machine$integer.max), base = 16L)
  is_unreserved <- (codes >= 65L & codes <= 90L) | # A-Z
    (codes >= 97L & codes <= 122L) | # a-z
    (codes >= 48L & codes <= 57L) | # 0-9
    codes %in% c(45L, 46L, 95L, 126L) # - . _ ~
  replacement <- ifelse(
    is_unreserved,
    vapply(codes, function(code) rawToChar(as.raw(code)), character(1)),
    .ascii_toupper(matches)
  )
  regmatches(path, m) <- list(replacement)
  path
}

# Internal helper: an atom-aware dot-segment remover for the
# `url_standard = "whatwg"` path profile (RURL-bbmuehsx, PRD S6.1). WHATWG
# preserves percent-encoded unreserved bytes in path identity -- it must NOT
# run a general percent-decode before dot-segment removal (unlike RFC mode).
# Instead this recognizes a WHATWG dot atom (literal "." or encoded "%2e"/
# "%2E") wherever the RFC 3986 S5.2.4 algorithm matches a literal "." or "..",
# so "%2e", ".%2e", "%2e.", and "%2e%2e" resolve exactly like their literal
# counterparts while any percent-triplet that is NOT part of a whole dot
# segment (e.g. "%2eb") is left untouched as ordinary path data. The walk is
# the one `._remove_dot_segments()` uses, and so is the vectorization.
._remove_dot_segments_whatwg <- function(path) {
  .drop_dot_segments(path, .WHATWG_DOT_ATOMS)
}

# Internal helper for the `url_standard = "whatwg"` path profile (RURL-bbmuehsx,
# PRD S6.1). Unlike the RFC mode's `.rfc_unreserved_normalize()`, this never
# decodes or canonicalizes percent-triplets: WHATWG preserves existing percent
# spellings in the path identity (`/%7e` stays `/%7e`).
.whatwg_preserve_normalize <- function(path) {
  path
}

# A path that ends in a dot segment ("." or ".."), for ._strip_index_page().
.DOT_SEGMENT_TAIL_RE <- "(^|/)\\.{1,2}\\z"

# Internal helper to strip index/default pages from the end of a path.
#
# Byte mode (ADR 0019). This was the ICU capture
# `(?i)^(.*)/(index|default)\.[^/]+/?$`, run behind a spliced "x" because
# stringi reads past a U+FEFF that starts its input (RURL-zxnxczsw). The page
# part is `.INDEX_PAGE_TAIL` (R/parse-phases.R): the letters as ASCII case
# classes (ICU folds no non-ASCII code point to them) and ICU's `$`. Its
# `[^/]+/?` admits no "/" but one just before the end, so at most one "/" in
# a path can start a match, and the unanchored search finds it in linear time
# with no `.*` to give bytes back. ICU's greedy `(.*)` took everything before
# that "/", and matched only when that stretch held no line terminator
# (ICU's `.` stops at LF, VT, FF, CR, U+0085, U+2028 and U+2029); the kept
# directory is that stretch, cut in bytes, and a terminator in it means no
# match, as before. A leading U+FEFF is data, so no splice is needed. The
# pattern is a constant held to `.bytes_check_pattern()` by
# test-offsets-query-accessors.R, so this per-row call runs base R directly.
._strip_index_page <- function(path) {
  if (is.na(path) || !nzchar(path)) {
    return(path)
  }
  .bytes_check_input(path)
  m <- regexpr(.INDEX_PAGE_TAIL, path, perl = TRUE, useBytes = TRUE)
  if (m < 1L) {
    return(path)
  }
  base <- .bytes_cut(path, 1L, m - 1L)
  # A terminator is LF, VT, FF or CR (0x0A-0x0D), or a sequence led by 0xC2
  # (U+0085) or 0xE2 (U+2028, U+2029); the regex runs only on a directory
  # holding one of those lead bytes, as compiling it costs more per row than
  # the page search.
  b <- charToRaw(base)
  if (any(b >= as.raw(0x0a) & b <= as.raw(0x0d)) ||
        (any(b == as.raw(0xc2) | b == as.raw(0xe2)) &&
           grepl(.ICU_TERMINATOR, base, perl = TRUE, useBytes = TRUE))) {
    return(path)
  }
  if (base == "") {
    return("/")
  }
  if (!startsWith(base, "/")) {
    base <- paste0("/", base)
  }
  # Dropping the terminal page can EXPOSE a dot segment the page name was
  # hiding -- `/a/../index.html` would otherwise emit `/a/..`, and
  # `/../index.html` a path that escapes above the document root. Resolve the
  # base when, and only when, the strip left a dot segment in final position:
  # dot segments that were already visible beforehand are the caller's
  # `path_normalization` choice to make, and "none" has to keep meaning none.
  # Under a selector this branch is unreachable -- both standard profiles set
  # `path_normalization = "dot_segments"`, which runs first (processing-order
  # step 2) and leaves no dot segment for the strip to expose. RURL-ogruzocw.
  #
  # The test is base R in byte mode (ADR 0019), inlined rather than through
  # .bytes_detect() because this runs once per row and the pattern is a
  # constant that test-stringi-bool-key-query.R holds to .bytes_check_pattern().
  # `base` is a byte cut declared UTF-8, never latin1 or bytes. The end anchor
  # is `\z`, not ICU's `$`, which also matched before a final CR, LF, U+0085,
  # U+2028 or U+2029; the two agree here, because the capture's ICU `.` stops
  # at those terminators, so `base` never holds one.
  if (grepl(.DOT_SEGMENT_TAIL_RE, base, perl = TRUE, useBytes = TRUE)) {
    base <- ._remove_dot_segments(base)
    if (!nzchar(base)) {
      return("/")
    }
  }
  base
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

# WHATWG percent-encode sets, as octet values beyond the C0-control set that
# every one of them shares. The query set is SP `"` `#` `<` `>`; the
# special-query set adds `'`; the path set adds `?` `^` `` ` `` `{` `}` to the
# query set; the userinfo set adds `/` `:` `;` `=` `@` `[` `\` `]` `|` to the
# path set; the fragment set is SP `"` `<` `>` `` ` ``.
.WHATWG_QUERY_ENCODE_SET <- c(0x20L, 0x22L, 0x23L, 0x3CL, 0x3EL)
.WHATWG_SPECIAL_QUERY_ENCODE_SET <- c(.WHATWG_QUERY_ENCODE_SET, 0x27L)
.WHATWG_PATH_ENCODE_SET <- c(
  .WHATWG_QUERY_ENCODE_SET, 0x3FL, 0x5EL, 0x60L, 0x7BL, 0x7DL
)
.WHATWG_USERINFO_ENCODE_SET <- c(
  .WHATWG_PATH_ENCODE_SET,
  0x2FL, 0x3AL, 0x3BL, 0x3DL, 0x40L, 0x5BL, 0x5CL, 0x5DL, 0x7CL
)
.WHATWG_FRAGMENT_ENCODE_SET <- c(0x20L, 0x22L, 0x3CL, 0x3EL, 0x60L)

# WHATWG path serializer for `url_standard = "whatwg"` +
# `path_encoding = "encode"`: uses the path percent-encode set -- the query set
# (SP `"` `#` `<` `>`) plus `?` `^` `` ` `` `{` `}`. `^` (U+005E) is a member:
# the set is the query set and "U+003F (?), U+005E (^), U+0060 (`), U+007B ({),
# and U+007D (})", which WPT pins (`foo://host/...^...` -> `%5E`). It is NOT a
# member of the C0-control set an OPAQUE path uses, so `^` stays literal there
# -- see `.whatwg_opaque_path_encode()`. Vectorized.
.whatwg_path_percent_encode <- function(path) {
  .whatwg_component_percent_encode(path, .WHATWG_PATH_ENCODE_SET)
}

# RFC 3986 path serializer for `path_encoding = "encode"` under
# `url_standard = "rfc3986"` (RURL-dbyavcjt). A path segment is
# `pchar`: unreserved, `pct-encoded`, sub-delims, `:` and `@` (section 3.3),
# with `/` between segments. Every other octet is escaped: the printable ASCII
# below, plus C0 controls, DEL and every octet >= 0x80, which
# `.whatwg_component_percent_encode()` escapes under every set. Nothing is
# decoded: a reserved character and its percent-encoded octet are not
# equivalent (section 2.2), so `%2F` stays `%2F` and `;` stays `;`, and an
# empty segment is a segment (section 3.3), so `/a//` stays `/a//`. A `%`
# that does not begin a triplet is not `pct-encoded`, so it becomes `%25`; a
# `%00` is a triplet and stays.
.RFC3986_PATH_ENCODE_SET <- c(
  0x20L, 0x22L, 0x23L, 0x3CL, 0x3EL, 0x3FL, 0x5BL, 0x5CL, 0x5DL, 0x5EL,
  0x60L, 0x7BL, 0x7CL, 0x7DL
)

.rfc3986_path_percent_encode <- function(path) {
  bare <- !is.na(path) & .bytes_detect(path, "%(?![0-9A-Fa-f]{2})")
  if (any(bare)) {
    path[bare] <- .bytes_replace(
      path[bare], "%(?![0-9A-Fa-f]{2})", "%25", all = TRUE
    )
  }
  .whatwg_component_percent_encode(path, .RFC3986_PATH_ENCODE_SET)
}

# WHATWG opaque-path serializer (#opaque-path-state). An opaque path is
# percent-encoded with the C0-control set only -- C0 controls, DEL and every
# non-ASCII byte -- so the printable ASCII a list path escapes (`^` `{` `}` ...)
# stays literal.
#
# `delimiter_follows` carries the one context the encode set cannot: WHATWG
# encodes a SPACE that sits immediately before the `?` or `#` that ends an
# opaque path, and leaves every other space literal. WPT pins all three cases:
# `non-special:opaque  x?hi` keeps both interior spaces,
# `non-special:opaque  ?hi` yields `opaque %20` (only the LAST space encoded),
# and a space at the very end of the input
# is removed by the parser's leading/trailing strip instead. The reason is
# round-tripping: a trailing space would otherwise be stripped when the
# serialized URL is re-parsed.
#
# Vectorized over `path`; `delimiter_follows` recycles, and only TRUE counts.
# The C0-control set leaves a space literal and the encoder maps octets one to
# one, so the encoded row still ends in that space; rewriting the final output
# character is the same as encoding all but the last octet and appending `%20`.
.whatwg_opaque_path_encode <- function(path, delimiter_follows) {
  out <- .whatwg_component_percent_encode(path, integer(0))
  delimiter_follows <- rep_len(as.logical(delimiter_follows), length(path))
  trailing <- which(
    !is.na(out) & !is.na(delimiter_follows) & delimiter_follows &
      endsWith(out, " ")
  )
  if (length(trailing) > 0L) {
    out[trailing] <- paste0(
      substr(out[trailing], 1L, nchar(out[trailing]) - 1L), "%20"
    )
  }
  out
}

# WHATWG query serializer: the special-query percent-encode set (`" # < > '`
# plus C0/non-ASCII) under a special scheme, the query set otherwise -- a
# non-special scheme leaves the apostrophe literal. Vectorized over `query`;
# `scheme` has length 1 or `length(query)`; NA reads as non-special.
.whatwg_query_percent_encode <- function(query, scheme = NA_character_) {
  if (!length(scheme) %in% c(1L, length(query))) {
    stop("`scheme` must have length 1 or the length of `query`.",
         call. = FALSE)
  }
  scheme <- rep_len(as.character(scheme), length(query))
  special <- !is.na(scheme) &
    .ascii_tolower(scheme) %in% .WHATWG_SPECIAL_SCHEMES
  out <- query
  if (any(special)) {
    out[special] <- .whatwg_component_percent_encode(
      query[special], .WHATWG_SPECIAL_QUERY_ENCODE_SET
    )
  }
  if (!all(special)) {
    out[!special] <- .whatwg_component_percent_encode(
      query[!special], .WHATWG_QUERY_ENCODE_SET
    )
  }
  out
}

# WHATWG userinfo serializer (#userinfo-percent-encode-set): the path
# percent-encode set (SP `"` `#` `<` `>` `?` `^` `` ` `` `{` `}`) plus `/` `:`
# `;` `=` `@` `[` `\` `]` `|`. WHATWG's host parser fills the username and
# password buffers by percent-encoding each code point with this set, so the
# PARSED credential values it stores are already escaped -- unlike rurl's
# `raw_user` / `raw_password`, which keep the source spelling.
#
# Reusing `.whatwg_component_percent_encode()` is what makes this idempotent:
# `%` and the hex digits pass through, so an existing percent triplet is
# re-emitted verbatim -- `u%40ser` stays `u%40ser` and `%25DOMAIN` stays
# `%25DOMAIN` rather than becoming `%2525DOMAIN`. It also encodes every C0
# control, DEL and non-ASCII byte, so a non-ASCII userinfo gains escapes too
# (WHATWG-correct). Vectorized.
.whatwg_userinfo_percent_encode <- function(x) {
  .whatwg_component_percent_encode(x, .WHATWG_USERINFO_ENCODE_SET)
}

# WHATWG fragment serializer: uses the fragment percent-encode set
# (`" < > ` plus C0/non-ASCII). Vectorized.
.whatwg_fragment_percent_encode <- function(fragment) {
  .whatwg_component_percent_encode(fragment, .WHATWG_FRAGMENT_ENCODE_SET)
}

# Internal helper to parse query strings into a list.
#
# Linear in the number of pairs: the former version grew the result list with a
# per-pair `result[[key]] <- c(result[[key]], value)` plus an `%in% names()`
# membership scan, which is O(k^2) in the pair count. This splits once, decodes
# each side with a single vectorized .pct_unescape(), and groups by key with
# split(), preserving first-seen key order and per-key value order.
#
# Byte-for-byte compatible with the old parser: the "=" split keeps
# strsplit(fixed = TRUE) semantics (trailing empties dropped, so "x=" and "x=="
# both yield an empty value; "a=b=c" and "a==b" re-join the tail with "="), and
# empty inter-"&" segments are skipped.
#
# Both splits run in bytes (`.bytes_split_fixed()`, ADR 0019) with ADR 0005's
# strsplit() reading (`keep_trailing_empty = FALSE`). A character-mode
# strsplit() returned NA for a query that is not valid UTF-8, after a warning,
# and the caller's next `if ()` stopped the whole vectorized call
# (RURL-kzbqvxpk). "&" and "=" are ASCII, so on valid UTF-8 the byte split is
# the character split.
._parse_query_string <- function(query, decode = TRUE) {
  if (is.na(query) || !nzchar(query)) {
    return(list())
  }
  parts <- .bytes_split_fixed(query, "&", keep_trailing_empty = FALSE)[[1L]]
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) {
    return(list())
  }

  kv <- .bytes_split_fixed(parts, "=", keep_trailing_empty = FALSE)
  keys <- vapply(kv, function(p) p[1L], character(1), USE.NAMES = FALSE)
  values <- vapply(
    kv,
    function(p) if (length(p) > 1L) paste(p[-1L], collapse = "=") else "",
    character(1),
    USE.NAMES = FALSE
  )

  if (decode) {
    keys <- .query_unescape(keys)
    values <- .query_unescape(values)
  }

  .group_query_pairs(keys, values)
}

# Group parallel key/value vectors into a named list, one entry per distinct
# key (first-seen order), each holding its values in occurrence order. split()
# over a factor with first-seen levels keeps each group's original order, so
# repeated keys collect their values exactly as a c() accumulation would.
# Shared by ._parse_query_string() and get_query()'s filtered list output.
.group_query_pairs <- function(keys, values) {
  first_seen <- keys[!duplicated(keys)]
  grouped <- split(values, factor(keys, levels = first_seen))
  lapply(grouped, unname)
}

# Percent-decode a character vector in one vectorized .pct_unescape() call,
# falling back to the raw input if the call errors (mirrors the former
# per-element tryCatch guard).
.query_unescape <- function(x) {
  tryCatch(.pct_unescape(x), error = function(e) x)
}

# --- Query-filter engine (query_handling) -----------------------------------
# Ordered (key, value) substrate + the filter/canonicalization engine feeding
# clean_url and get_query(). Unlike ._parse_query_string() (grouped and
# order-lossy) this keeps original order and duplicate positions, which the
# filter and stable-sort contracts require. The raw `query` result field is
# never touched by any of this -- it stays the faithful original; filtering is a
# derived view.

# Split a raw query string into ordered (key, value) pairs: on '&' (literal),
# then each pair on the FIRST '=' (literal). Empty inter-'&' segments are
# skipped (matching ._parse_query_string). Keys/values are RAW (percent-encoded)
# here; decoding happens in the engine. A bare "a" (no '=') yields value "" --
# v1 does not distinguish "?a" from "?a=". Returns list(key=<chr>, value=<chr>).
#
# The split, the "=" search and the cuts run in bytes (R/strings-base.R), so a
# query that is not valid UTF-8 gives its own pairs rather than NA, which
# stopped the whole vectorized call (RURL-kzbqvxpk; see
# ._parse_query_string()). The delimiters are ASCII, so a byte offset never
# falls inside a multibyte character.
._parse_query_pairs <- function(query) {
  empty <- list(key = character(0), value = character(0))
  if (is.na(query) || !nzchar(query)) {
    return(empty)
  }
  parts <- .bytes_split_fixed(query, "&", keep_trailing_empty = FALSE)[[1L]]
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) {
    return(empty)
  }
  eq <- .bytes_locate(parts, "=", fixed = TRUE)[, "start"]
  has_eq <- !is.na(eq)
  key <- parts
  value <- rep("", length(parts))
  if (any(has_eq)) {
    at <- eq[has_eq]
    key[has_eq] <- .bytes_cut(parts[has_eq], 1L, at - 1L)
    value[has_eq] <- .bytes_cut(parts[has_eq], at + 1L, .Machine$integer.max)
  }
  list(key = key, value = value)
}

# TRUE where a token is malformed-opaque: it contains a '%' NOT followed by two
# hex digits. Opaque tokens are used as-is for matching and emitted byte-for-
# byte on output (their '%' is never turned into '%25'). Vectorized.
# Byte mode (ADR 0019): the pattern is ASCII, so the answer on valid UTF-8 is
# the one stringi gave, and a token that is not valid UTF-8 gets its own answer
# where stringi gave NA (RURL-kzbqvxpk).
# A `%` not followed by two hex digits. A constant byte-mode pattern, checked
# by .bytes_check_pattern() in a test, so the per-call check is skipped: this
# runs twice per query row on the filter path (RURL-oahhlnvf review).
.TOKEN_OPAQUE_RE <- "%(?![0-9A-Fa-f]{2})"

# A token holding `%00` is opaque too (RURL-fpujlvoq): an R string cannot
# hold the NUL it decodes to, so the token is matched and emitted as written,
# and `%00` stays apart from a decoded `%2500`.
.token_is_opaque <- function(x) {
  out <- grepl(.TOKEN_OPAQUE_RE, x, perl = TRUE, useBytes = TRUE) |
    grepl("%00", x, fixed = TRUE, useBytes = TRUE)
  out[is.na(x)] <- NA
  out
}

# Decode non-opaque tokens (opaque ones pass through unchanged). decode_plus
# applies to VALUES only: '+' -> space before percent-decoding. The '+'
# rewrite runs in bytes, so a token that is not valid UTF-8 does not stop the
# call (RURL-kzbqvxpk).
.decode_query_tokens <- function(tokens, opaque, is_value, decode_plus) {
  out <- tokens
  live <- !opaque
  if (any(live)) {
    x <- tokens[live]
    if (is_value && decode_plus) {
      x <- .bytes_replace(x, "+", " ", all = TRUE, fixed = TRUE)
    }
    out[live] <- .query_unescape(x)
  }
  out
}

# Compile a set of glob patterns into a single case-aware matcher, or NULL when
# there is nothing to match. Each pattern is anchored via .glob_to_regex() and
# the anchored alternatives are OR-joined.
# A latin1 pattern is spelled in UTF-8 first (.latin1_input_to_utf8()), so it
# matches the UTF-8 name it names; the compiled regex is declared UTF-8.
# The case-sensitive arm runs the regex in byte mode, so it is checked here,
# once, against the constructs the byte layer refuses (.bytes_check_pattern()),
# rather than on every .param_matches() call.
.compile_param_matcher <- function(patterns, case_sensitive) {
  patterns <- patterns[!is.na(patterns) & nzchar(patterns)]
  if (length(patterns) == 0L) {
    return(NULL)
  }
  regexes <- .glob_to_regex(unname(.latin1_input_to_utf8(patterns)))
  regex <- paste(regexes, collapse = "|")
  if (case_sensitive) {
    .bytes_check_pattern(regex, fixed = FALSE)
  }
  list(regex = regex, case_sensitive = case_sensitive)
}

# Apply a compiled matcher to decoded param names. NULL matcher matches nothing.
# Both arms read the names declared UTF-8 (latin1 converted, unknown declared),
# never by the session locale (RURL-yyeohqah, ADR 0019).
#
#   * Case-sensitive: base R in byte mode. The regex is ASCII structure around
#     literal octets, so a match in bytes is a match in code points, and an
#     undecodable name gets its own answer ('*' matches it).
#   * Case-insensitive: stays in stringi, a declared ADR 0019 exception, for
#     ICU's caseless matching, which uses Unicode full case folding ("SS"
#     matches U+00DF, "k" matches U+212A KELVIN SIGN) and does not follow the
#     ICU default locale (no Turkish dotless-i fold). Base R has no Unicode
#     case folding. ICU counts a leading U+FEFF in the subject here, so no
#     splice is needed: "utm_*" does not match U+FEFF "utm_source".
.param_matches <- function(names, matcher) {
  if (is.null(matcher) || length(names) == 0L) {
    return(logical(length(names)))
  }
  names <- .latin1_input_to_utf8(names)
  unknown <- Encoding(names) == "unknown"
  if (any(unknown)) {
    Encoding(names[unknown]) <- "UTF-8"
  }
  if (matcher$case_sensitive) {
    # .bytes_detect() inlined: its pattern check already ran once, in
    # .compile_param_matcher(), and is interpreted code that would otherwise
    # rerun on every call. The input check and NA rule are kept as
    # .bytes_detect() applies them; the result is logical, so there is no
    # output encoding to declare.
    .bytes_check_input(names)
    out <- grepl(matcher$regex, names, perl = TRUE, useBytes = TRUE)
    out[is.na(names)] <- NA
    return(out)
  }
  stringi::stri_detect_regex(names, matcher$regex, case_insensitive = TRUE)
}

# Decide, per decoded pair, which survive under the given mode. Returns a
# logical over the pairs. filter precedence (highest first): params_keep rescue
# > empty-drop > params_drop/built-in denylist > keep.
._select_params <- function(dec_key, dec_val, query_handling, params_keep,
                            params_drop, params_case_sensitive,
                            empty_param_handling, denylist_source) {
  n <- length(dec_key)
  is_empty <- !nzchar(dec_val)
  drop_empty <- identical(empty_param_handling, "drop")
  keep_hit <- .param_matches(
    dec_key, .compile_param_matcher(params_keep, params_case_sensitive)
  )

  if (identical(query_handling, "keep")) {
    surv <- rep(TRUE, n)
    if (drop_empty) surv <- surv & !is_empty
    return(surv)
  }
  if (identical(query_handling, "allow")) {
    # params_keep is the inclusion criterion only, NOT an empty-rescue: empty
    # allowed params still drop under empty_param_handling = "drop".
    surv <- keep_hit
    if (drop_empty) surv <- surv & !is_empty
    return(surv)
  }
  # filter: drop built-in denylist + params_drop, minus params_keep rescues.
  drop_patterns <- c(.resolve_query_denylist(denylist_source), params_drop)
  drop_hit <- .param_matches(
    dec_key, .compile_param_matcher(drop_patterns, params_case_sensitive)
  )
  surv <- !drop_hit
  if (drop_empty) surv <- surv & !is_empty
  # params_keep rescues over BOTH the denylist and empty-drop.
  surv | keep_hit
}

# The parameter occurrences of one raw query, in the order written, each with
# the decision the filter args make on it: parallel vectors holding the raw and
# decoded key and value, whether each token is opaque, and `survives`. NULL
# where the query holds no pair. This is the one place the filter args are
# applied to a query. The cleaner, and get_query() where a filter arg is active,
# take the survivors (._query_surviving_pairs()); query_param_summary() reports
# every occurrence.
# Which URLs the filter applies to is not decided here: a scheme it leaves alone
# is a row fact (.row_facts_vec()).
._query_occurrences <- function(query,
                                query_handling,
                                params_keep,
                                params_drop,
                                params_case_sensitive,
                                empty_param_handling,
                                decode_plus,
                                denylist_source = "builtin") {
  pairs <- ._parse_query_pairs(query)
  if (length(pairs$key) == 0L) {
    return(NULL)
  }
  key_opaque <- .token_is_opaque(pairs$key)
  val_opaque <- .token_is_opaque(pairs$value)
  dec_key <- .decode_query_tokens(pairs$key, key_opaque, FALSE, decode_plus)
  dec_val <- .decode_query_tokens(pairs$value, val_opaque, TRUE, decode_plus)
  list(
    raw_key = pairs$key, raw_value = pairs$value,
    dec_key = dec_key, dec_value = dec_val,
    key_opaque = key_opaque, val_opaque = val_opaque,
    survives = ._select_params(
      dec_key, dec_val, query_handling, params_keep, params_drop,
      params_case_sensitive, empty_param_handling, denylist_source
    )
  )
}

# The occurrences of one raw query that survive the filter args, in output
# order: as written, or stably sorted by decoded key. The columns are those of
# ._query_occurrences() without the decision; NULL when there is no query or
# nothing survives. Shared by ._filter_query_params() (canonical render) and
# get_query() (decoded / list render). Callers must handle
# query_handling = "drop" themselves (it never reaches here).
._query_surviving_pairs <- function(query,
                                    query_handling,
                                    params_keep,
                                    params_drop,
                                    params_case_sensitive,
                                    sort_params,
                                    empty_param_handling,
                                    decode_plus,
                                    denylist_source) {
  occurrences <- ._query_occurrences(
    query, query_handling, params_keep, params_drop, params_case_sensitive,
    empty_param_handling, decode_plus, denylist_source
  )
  if (is.null(occurrences)) {
    return(NULL)
  }
  idx <- which(occurrences$survives)
  if (length(idx) == 0L) {
    return(NULL)
  }
  if (sort_params) {
    # Stable sort by decoded key (radix is stable, so repeated keys keep their
    # original relative order).
    idx <- idx[order(occurrences$dec_key[idx], method = "radix")]
  }
  occurrences$survives <- NULL
  lapply(occurrences, `[`, idx)
}

# Filter + canonicalize one raw query string's pairs per query_handling and
# return a canonical (re-encoded) query WITHOUT the leading '?', or "" when
# nothing survives. Scalar (one query in, one query out); the vector engine
# maps it over the queries of the unique URLs. The canonical form always
# re-encodes (uppercase hex, %20 for space, %26/%3D for embedded delimiters,
# empty value -> "key="); opaque tokens pass through byte-for-byte. This is NOT
# the faithful original -- that lives untouched on the `query` result field.
._filter_query_params <- function(query,
                                  query_handling = "keep",
                                  params_keep = NULL,
                                  params_drop = NULL,
                                  params_case_sensitive = FALSE,
                                  sort_params = FALSE,
                                  empty_param_handling = "keep",
                                  decode_plus = FALSE,
                                  denylist_source = "builtin") {
  if (identical(query_handling, "drop")) {
    return("")
  }
  sp <- ._query_surviving_pairs(
    query, query_handling, params_keep, params_drop, params_case_sensitive,
    sort_params, empty_param_handling, decode_plus, denylist_source
  )
  if (is.null(sp)) {
    return("")
  }

  # Re-encode key and value separately. Opaque tokens emit their raw bytes; the
  # .pct_escape() of an opaque token is computed but discarded by ifelse().
  enc_key <- ifelse(sp$key_opaque, sp$raw_key, .pct_escape(sp$dec_key))
  enc_val <- ifelse(
    sp$val_opaque, sp$raw_value, .pct_escape(sp$dec_value)
  )
  paste(paste0(enc_key, "=", enc_val), collapse = "&")
}
