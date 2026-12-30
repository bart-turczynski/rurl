# Package-wide utilities and global-variable declarations.

# `x`, or `default` when `x` is NULL. Only NULL counts as missing: a
# zero-length or NA `x` is returned as it is. A named helper, not base R's
# NULL-default operator, which exists only from R 4.4.0 (RURL-xtekskxl).
.if_null <- function(x, default) if (is.null(x)) default else x

# --- byte-indexed string slicing (RURL-kmpnbvdl) -----------------------------
#
# Authority seams must cut by POSITION on BYTES. `substring()`/`substr()` index
# NATIVE characters and THROW `invalid multibyte string` on a string that is
# DECLARED UTF-8 but holds invalid octets -- and that is not a hypothetical
# input here: `stringi::stri_match_first_regex()` marks every capture UTF-8
# unconditionally, so slicing an authority captured out of `http://<80>/p`
# aborted the whole vectorized call, losing every good row in the same batch.
#
# Byte indexing also removes the second half of the problem: `gregexpr()` and
# `stri_locate_*()` report positions in different units from `substring()` once
# a string is multi-byte and unmarked, so a position taken from one and applied
# to the other mis-slices under `LC_ALL=C`. Locating and cutting in the SAME
# unit -- bytes -- is invariant by construction.
#
# The cut and the first-match locate are the byte layer's `.bytes_cut()` and
# `.bytes_locate()` (R/strings-base.R), which declare the result UTF-8; the old
# `.byte_substring*()` and `.first_byte_index*()` were folded into them
# (ADR 0019 decision 5, RURL-dddxutjf). What stays here measures and scans
# bytes for them.

# 1-based byte index of the last occurrence of a single-byte literal `ch` in
# `s`, or 0L when absent. `s` is one non-NA string and `ch` one byte; anything
# else is an internal error. The scan compares raw octets, so an invalid UTF-8
# row is read as its bytes and warns about nothing. A fixed `gregexpr()`
# listed every match, quadratic in their number: 8e5 "@" took about 7 s
# (RURL-rweowcfz).
.last_byte_index <- function(s, ch) {
  if (is.na(s) || nchar(ch, type = "bytes") != 1L) {
    stop("internal: `s` must not be NA and `ch` must be one byte",
         call. = FALSE)
  }
  pos <- which(charToRaw(s) == charToRaw(ch))
  if (length(pos) == 0L) 0L else pos[length(pos)]
}

# Octet count of each element, NA where the element is NA. `nchar(type =
# "bytes")` counts without decoding, so unlike `stringi::stri_length()` -- which
# THROWS `invalid UTF-8 byte sequence detected` -- it is total over declared-
# UTF-8 elements holding invalid octets. Use it whenever a length feeds a
# `.bytes_cut()` offset, so the measuring and the cutting share one unit.
.byte_length <- function(s) {
  out <- rep(NA_integer_, length(s))
  ok <- !is.na(s)
  out[ok] <- nchar(s[ok], type = "bytes")
  out
}

# `grepl()` on an UNDECODABLE element: FALSE, quietly and in every locale.
#
# A host sliced out of a `stri_match_first_regex()` capture is DECLARED UTF-8
# whatever its octets. `grepl(perl = TRUE)` on such a string warns
# ("input string 1 is invalid UTF-8") and yields NA -- which every caller here
# already folds to FALSE. Skipping those rows keeps that answer and drops the
# warning, and it also removes a latent locale dependency: on an "unknown"-
# marked element the same call yields NA under a UTF-8 locale but MATCHES ON
# BYTES under `LC_ALL=C`, so the fold was only accidentally agreeing.
#
# Deliberately NOT `useBytes = TRUE`, which would be the obvious-looking fix
# and is the wrong one: it would let an ASCII pattern match INSIDE an
# undecodable host (`%41` in a host that also holds a stray `<80>`), routing
# that row into percent-decoding and past a rejection it currently gets. At a
# host seam that is an acceptance WIDENING, which is the one thing this seam
# must never do silently.
#
# "latin1" is exempt because every octet sequence is valid latin1: those
# elements decode, so they match normally.
.grepl_decodable <- function(pattern, x, ...) {
  out <- rep(FALSE, length(x))
  ok <- !is.na(x) & (validUTF8(x) | Encoding(x) == "latin1")
  if (any(ok)) {
    out[ok] <- grepl(pattern, x[ok], ...)
  }
  out
}

# `gsub()` on an UNDECODABLE element: returned BYTE-IDENTICAL, quietly and in
# every locale. The substitution counterpart of `.grepl_decodable()`, and needed
# for the same reason -- `gsub()` THROWS `input string 1 is invalid UTF-8` on a
# declared-UTF-8 element holding invalid octets, with `fixed = TRUE` no less
# than `perl = TRUE`, and one such element aborts the whole vectorized call.
#
# Leaving the bytes alone rather than substituting on them is the conservative
# half of the choice, and it is deliberate. `useBytes = TRUE` would also stop
# the throw, and for an ASCII-only pattern it is even byte-exact (UTF-8 is
# self-synchronizing, so an ASCII octet never occurs inside a multi-byte
# sequence) -- but it REWRITES an undecodable element, and every caller here
# feeds its output back into masks that later decide acceptance. An undecodable
# row is already bound for rejection; returning it unchanged keeps it there,
# whereas rewriting it can only change what a downstream predicate sees. Same
# rule as the host-charset greps: at these seams, do not touch what you cannot
# read.
.gsub_decodable <- function(pattern, replacement, x, ...) {
  out <- x
  ok <- !is.na(x) & (validUTF8(x) | Encoding(x) == "latin1")
  if (any(ok)) {
    out[ok] <- gsub(pattern, replacement, x[ok], ...)
  }
  out
}

# Single source of truth for the WHATWG standard-posture toggle (ADR 0012
# Layer 0, RURL-dztjlfkc). Every posture-dependent branch tests membership in
# the WHATWG profile through this predicate instead of an inline
# `identical(url_standard, "whatwg")`, so later layers add posture-dependent
# behavior in one place rather than scattering more identity checks. Returns a
# length-1 logical -- identical truthiness to the inline check it replaces, so
# it composes unchanged in negations and scalar-vs-vector `&`/`&&`/`||` uses.
.is_whatwg <- function(url_standard) {
  identical(url_standard, "whatwg")
}

# The five schemes admitted by the explicit web policy (also used by SEO).
# General admission has no scheme allowlist.
.SUPPORTED_SCHEMES <- c("http", "https", "ftp", "ftps", "file")

# The WHATWG "special scheme" set (PRD v2 D7, RURL-jlvyjwog; file added by
# RURL-rutsdflg; ws/wss added by RURL-qluqkdwl / ADR 0012 Layer 1). WHATWG
# defines http/https/ftp/ws/wss/file as special, and all six are registered
# here. The web allowlist excludes ws/wss and includes ftps (FTP-over-TLS),
# which is not a WHATWG special scheme.
.WHATWG_SPECIAL_SCHEMES <- c("http", "https", "ftp", "ws", "wss", "file")

# Special schemes whose WHATWG no-slash authority recovery is shared by this
# parser's authority-based URL model. `file` has a separate state machine and is
# intentionally left to the existing file:// slice.
.SPECIAL_AUTHORITY_SCHEMES <- c("http", "https", "ftp", "ws", "wss")

# WHATWG forbidden host/domain code points (RURL-jfuqpwvh) that can survive to a
# resolved reg-name host and must fail the host parse under url_standard =
# "whatwg". An ICU regex character class covering: C0 controls U+0001-U+001F and
# DEL U+007F, and the printable forbidden bytes space # % / : < > ? @ [ ] \ ^ |.
# NUL (U+0000) is excluded (an R string cannot hold it); tab/LF/CR are already
# stripped upstream (.strip_whatwg_control_chars_vec, RURL-tyetpjym). Hyphen and
# underscore are LEGAL and deliberately absent. Applied only to non-IP hosts
# (IPv6 literals legitimately contain "[" "]" ":"). See ADR 0004/0007.
.WHATWG_FORBIDDEN_HOST_CP <- "[\\u0001-\\u001f\\u007f #%/:<>?@\\[\\]\\\\^|]"

# WHATWG forbidden HOST code points (ADR 0012 L4b, RURL-yutinyhb). CORRECTNESS
# TRAP: this is the OPAQUE-HOST set, deliberately DISTINCT from the stricter
# forbidden-DOMAIN set above (`.WHATWG_FORBIDDEN_HOST_CP`). The domain set also
# forbids `%`, all C0 controls (U+0001-U+001F), and DEL (U+007F); an opaque host
# does NOT forbid those -- `%` is legal (and malformed `%` is a validation-error
# fact for L5, never a parse failure), C0/DEL are percent-encoded by the C0
# encoder rather than rejected, and NUL cannot occur in an R string. WHATWG's
# full 17-member forbidden-host set is NUL TAB LF CR SP # / : < > ? @ [ \ ] ^ |;
# TAB/LF/CR are already stripped upstream (.strip_whatwg_control_chars_vec) and
# NUL is unrepresentable, so the effective reject class is the 13 printable code
# points space # / : < > ? @ [ \ ] ^ | (backslash IS forbidden -- it is only
# rewritten to `/` for SPECIAL schemes, never for the non-special/opaque hosts
# this set gates). Applied ONLY to non-bracketed opaque hosts: a bracketed
# IPv6 literal legitimately carries `[` `]` `:` and is checked separately.
.WHATWG_FORBIDDEN_HOST_ONLY_CP <- "[\\u0020#/:<>?@\\[\\]\\\\^|]"

# The two host-charset code point classes that lived here -- the 15 WHATWG gap
# code points (RURL-dxwxeamq, ADR 0009) and the 11 RFC 3986 reg-name sub-delims
# (RURL-dnddogce) -- are gone with the pre-parse shim that consumed them
# (RURL-ezhzpkhg deletion 1, ADR 0013). They now exist as BYTE sets in the
# parser that judges them, `.WEB_HOST_GAP_BYTES` and
# `.WEB_HOST_SUBDELIM_BYTES` in R/parse-web.R. The change of unit is the point:
# an ICU class only matches a string stringi will accept, and a host token may
# be declared UTF-8 while holding invalid octets (RURL-kmpnbvdl).

# Default ports for rurl's WHATWG-special schemes (PRD v2 D1, RURL-qdlvldts;
# ws/wss added by RURL-qluqkdwl / ADR 0012 Layer 1). WHATWG defines defaults
# for http/https/ftp/ws/wss (80/443/21/80/443), all registered here. ws/wss are
# inert: absent from .SUPPORTED_SCHEMES, no ws/wss row survives to consult this
# table until the Layer 2 acceptance axis lands. ftps (rurl's own FTP-over-TLS
# addition, not a WHATWG special scheme per D2) has none, so a port on ftps
# never matches this table -- it is never elided under port_handling = "keep"
# and always registers as the non-default-port diagnostic fact, regardless of
# url_standard.
.SCHEME_DEFAULT_PORTS <- c(
  http = 80L, https = 443L, ftp = 21L, ws = 80L, wss = 443L
)

# Bare single-label hosts (no dot) accepted from scheme-less input. Only
# `localhost` is a genuine resolvable single-label host; other RFC 6761/2606
# reserved names are dotted suffixes handled by the normal path (.onion/.arpa
# are in the PSL; .local/.test/.invalid/.example -> warning-invalid-tld).
.SPECIAL_SINGLE_LABEL_HOSTS <- "localhost"

# Convert a glob to an anchored regex where ONLY '*' is special (matches any
# run of characters). Every other character -- including '.', '?', '[' -- is
# escaped to a literal, so a query param named "a.b" or "a[0]" matches only
# itself and a literal '*' in a pattern is unsupported (documented). Used to
# compile the built-in denylist and user params_keep/params_drop into matchers.
#
# Base R in byte mode (RURL-yyeohqah, ADR 0019), vectorized over `glob`, which
# must be UTF-8 or unknown-marked (.compile_param_matcher() converts latin1).
# Only ASCII punctuation other than '*' and '_' is escaped, with a backslash,
# which both PCRE and ICU read as that literal character. A non-ASCII
# character passes through as its own octets: escaping each octet of a
# multibyte character would corrupt it, and none of them is a metacharacter.
# A leading U+FEFF is an ordinary literal. '*' becomes `(?s:.*)`, any run of
# characters including line terminators, and the end anchor is `\z`, not `$`
# (ICU's `$` also matches before a final line terminator, ICU's `.` stops at
# CR, LF, U+0085, U+2028 and U+2029, and PCRE's at LF only). The result reads
# the same in PCRE and in ICU, so both arms of .param_matches() take it.
#
# Every '*' but the last goes with the fixed part behind it into an atomic
# group, `(?>(?s:.*?)part)`: the part is found at the first place that has it,
# and that place is final. The first place is as good as any later one, and
# giving nothing back keeps the time linear in the name, whatever the pattern.
.glob_to_regex <- function(glob) {
  escaped <- .bytes_replace(glob, "([!-)+-/:-@\\[-\\^`{-~])", "\\\\\\1",
                            all = TRUE)
  escaped <- .bytes_replace(escaped, "\\*+", "*", all = TRUE)
  escaped <- .bytes_replace(escaped, "\\*([^*]+)(?=\\*)", "(?>(?s:.*?)\\1)",
                            all = TRUE)
  escaped <- .bytes_replace(escaped, "\\*([^*]*)\\z", "(?s:.*)\\1")
  paste0("^", escaped, "\\z")
}

# ASCII-only case mapping for URL SYNTAX (RURL-ugfpuotu). Scheme and host case
# normalization is defined over an ASCII grammar -- RFC 3986 section 6.2.2.1
# ("scheme and host are case-insensitive and are therefore normalized to
# lowercase", over the ASCII production) and the WHATWG URL Standard, which
# says "ASCII lowercase" explicitly. Neither asks for LINGUISTIC, locale-
# tailored folding.
#
# `stringi::stri_trans_tolower()` without `locale=` inherits the R session's
# locale via `stri_locale_get()`. Under a Turkish/Azeri session (`tr`, `az`;
# Lithuanian `lt` is a milder variant) ICU CORRECTLY maps "I" -> "ı" (dotless
# i) -- correct orthography, catastrophic for URL syntax: "WIKI.example.com"
# became "wıkı.example.com" (a different domain) and "FILE://" stopped matching
# `.SUPPORTED_SCHEMES`. This is the classic Turkish-I hazard (cf. Java's
# `toLowerCase()` without `Locale.ROOT`).
#
# Using `chartr()` over the two 26-letter ASCII alphabets removes ICU from the
# syntax path entirely: no locale, no ICU version, no Unicode version. Non-ASCII
# code points are passed through untouched, which is exactly what "ASCII
# lowercase" specifies. This is a deliberate base-R string exception in the
# sense of ADR 0005, not an unfinished stringi migration.
#
# NA and zero-length inputs propagate unchanged, matching `stri_trans_*`.
#
# `chartr()` is the fast path but it routes through `utf8towcs()`, which rejects
# a few code points some platforms refuse to widen (e.g. the U+FFFF
# noncharacter, which reaches this code from the hostile-input corpora). Those
# rows must survive the parse exactly as they did under stringi, so the fallback
# does the same 26 ASCII substitutions as literal byte replacements
# (case-sensitive literal matching -- no case folding, hence still no locale and
# no ICU case tables). Sequential A->a ... Z->z cannot cascade because every
# replacement is lowercase and every pattern uppercase.
#
# A string of more than 1,000 octets that is not ASCII goes octet by octet
# instead (`.ascii_case_octets()`), so that the time grows with the length.
.ASCII_UPPER <- "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
.ASCII_LOWER <- "abcdefghijklmnopqrstuvwxyz"

.ascii_tolower <- function(x) {
  long <- .which_long_non_ascii(x)
  if (length(long) > 0L) {
    x[-long] <- .ascii_tolower(x[-long])
    x[long] <- .ascii_case_octets(x[long], "A")
    return(x)
  }
  .catch_error(
    chartr(.ASCII_UPPER, .ASCII_LOWER, x),
    function(e) .ascii_case_fallback(x, LETTERS, letters)
  )
}

.ascii_toupper <- function(x) {
  long <- .which_long_non_ascii(x)
  if (length(long) > 0L) {
    x[-long] <- .ascii_toupper(x[-long])
    x[long] <- .ascii_case_octets(x[long], "a")
    return(x)
  }
  .catch_error(
    chartr(.ASCII_LOWER, .ASCII_UPPER, x),
    function(e) .ascii_case_fallback(x, letters, LETTERS)
  )
}

# The places of the elements `.ascii_case_octets()` takes. Shorter ones are
# faster in `chartr()`, and so is ASCII of any length.
.which_long_non_ascii <- function(x) {
  if (!is.character(x)) {
    return(integer())
  }
  long <- which(nchar(x, type = "bytes") > 1000L)
  if (length(long) == 0L) {
    return(long)
  }
  long[grepl(.NON_ASCII_BYTE, x[long], perl = TRUE, useBytes = TRUE)]
}

# Each element with the 26 ASCII letters from `first` on ("A" or "a") in the
# other case and every other octet as it is. An ASCII letter never occurs inside
# a multibyte UTF-8 sequence. The encoding mark stays, "latin1" and "bytes" too.
.ascii_case_octets <- function(x, first) {
  first <- charToRaw(first)
  last <- as.raw(as.integer(first) + 25L)
  out <- vapply(x, function(s) {
    octets <- charToRaw(s)
    letter <- octets >= first & octets <= last
    octets[letter] <- xor(octets[letter], as.raw(0x20))
    rawToChar(octets)
  }, "", USE.NAMES = FALSE)
  Encoding(out) <- Encoding(x)
  out
}

# A pattern with each ASCII letter outside a class as the class of its two
# cases: "do" gives "[Dd][Oo]". For a constant pattern: `(?i)` asks the
# session's locale, where Turkish folds "I" in its own way.
.either_case <- function(pattern) {
  piece <- strsplit(pattern, "", fixed = TRUE)[[1L]]
  at <- match(piece, letters)
  letter <- !is.na(at)
  piece[letter] <- paste0("[", LETTERS[at], letters[at], "]")[letter]
  paste(piece, collapse = "")
}

# The fallback above, for a vector `chartr()` rejected. `chartr()` throws for
# the whole vector, so EVERY element lands here, not only the one it refused,
# and each element's value must come back exactly as `chartr()` would have
# returned it (RURL-bqhfznkg). (Names are not: they are dropped, as the
# stringi call this replaced always dropped them.)
#
# Each letter is a literal replacement in bytes (`.bytes_replace()`, ADR
# 0019). An ASCII letter never occurs inside a multibyte UTF-8 sequence, so the
# byte rewrite is the character rewrite; an element that is not valid UTF-8
# keeps its other bytes as they were; and byte mode counts a U+FEFF that starts
# an element, so the mark needs no guard. The former `stringi` fixed replacer
# read past such a mark, and the "0" splice that guarded it (RURL-bqhfznkg)
# went with it. A latin1 element is spelled in UTF-8 first, as stringi read
# it. The byte layer takes no "bytes" element either, so that one goes octet by
# octet and keeps its mark.
.ascii_case_fallback <- function(x, from, to) {
  out <- .latin1_input_to_utf8(unname(x))
  marked <- Encoding(out) == "bytes"
  text <- out[!marked]
  for (i in seq_along(from)) {
    text <- .bytes_replace(text, from[i], to[i], all = TRUE, fixed = TRUE)
  }
  out[!marked] <- text
  if (any(marked)) {
    out[marked] <- .ascii_case_octets(out[marked], from[1L])
  }
  out
}

# Explicit non-tailoring ICU locale for the sites where the user has asked for
# a PRESENTATION transform of text that may legitimately be non-ASCII, rather
# than for protocol-syntax normalization: `case_handling` applied to the PATH,
# and `case_handling = "upper"` applied to the HOST (both in
# `.apply_case_policy_vec()`; no standard ever uppercases a host, so that
# direction is presentation, not syntax). Unicode case mapping is wanted at
# those sites; locale tailoring is not.
#
# TRAP (verified empirically under `LC_ALL=tr_TR.UTF-8`): the two values a
# reviewer reaches for first, `locale = "root"` and `locale = "und"`, DO NOT
# override the ambient locale in stringi -- both still yield "wıkı". Only a
# concrete non-Turkish locale id does; "en_US_POSIX" is the POSIX/invariant
# locale and is verified to yield "wiki" under a Turkish session. Do not
# "simplify" this to "root"/"und": the obvious fix silently does nothing.
.ASCII_SAFE_ICU_LOCALE <- "en_US_POSIX"

# Coerce present-but-empty ("") raw components to NA, vectorized. This dates
# from the external parse engine, whose treatment of a present-but-empty
# component (e.g. the query of "https://example.com/?") varied by VERSION:
# older builds returned NULL (-> NA via .if_null()), newer ones "". Normalizing
# "" -> NA made rurl's raw query/fragment/userinfo output deterministic
# regardless. The engine is in-tree now and emits NULL for an empty component
# by contract, so this no longer papers over anything -- it is simply where
# the long-shipped "empty component == absent" behavior is enforced.
.blank_to_na <- function(x) {
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

# Field spec for safe_parse_urls() result columns. Single source of truth that
# keeps the empty-frame template, the per-row error fallback, and the populated
# frame in sync with safe_parse_url()'s result fields. Each entry carries the
# column name, the default used when a field is absent, and a length-1 vapply
# type template (its zero-length form `template[0]` types the empty frame).
.spu_result_fields <- list(
  list(name = "original_url", default = NA_character_, template = character(1)),
  list(name = "scheme", default = NA_character_, template = character(1)),
  list(name = "host", default = NA_character_, template = character(1)),
  list(name = "port", default = NA_integer_, template = integer(1)),
  list(name = "path", default = NA_character_, template = character(1)),
  list(name = "query", default = NA_character_, template = character(1)),
  list(name = "fragment", default = NA_character_, template = character(1)),
  list(name = "user", default = NA_character_, template = character(1)),
  list(name = "password", default = NA_character_, template = character(1)),
  list(name = "domain", default = NA_character_, template = character(1)),
  list(name = "tld", default = NA_character_, template = character(1)),
  # Encoding-independent identity spellings (RURL-owrdsivt): the registrable
  # domain / public suffix in BOTH canonical spellings, regardless of
  # host_encoding. `domain`/`tld` above still follow host_encoding (a rendering
  # choice); these four are stable identity keys so a Unicode host and its
  # A-label share one domain_ascii (and one domain_unicode) without re-parsing.
  list(name = "domain_ascii", default = NA_character_, template = character(1)),
  list(
    name = "domain_unicode", default = NA_character_, template = character(1)
  ),
  list(name = "tld_ascii", default = NA_character_, template = character(1)),
  list(name = "tld_unicode", default = NA_character_, template = character(1)),
  list(name = "is_ip_host", default = NA, template = logical(1)),
  list(name = "clean_url", default = NA_character_, template = character(1)),
  list(name = "parse_status", default = "error", template = character(1))
)

# Field spec for the option-INDEPENDENT parse core (Stage A) that the full_parse
# cache stores (RURL-dkwrebdt). One entry per cached column, in the order the
# unnamed per-row cache value packs them, with the vapply type template used to
# gather cache hits (mirrors .spu_result_fields). Stage A holds the expensive,
# presentation-independent work -- raw components, IP detection, the parsed
# host, and the PSL decomposition in BOTH spellings (so host_encoding stays a
# Stage-B choice). Stage B (._parse_stage_b_vec) derives every remaining column
# from these plus the presentation options and is never cached.
.spu_stage_a_fields <- list(
  # The scheme clean_url PRESENTS under `protocol_handling` (ADR 0010). It
  # reaches clean_url assembly and nothing else (RURL-uxkksgtu): the record,
  # the verdicts and every parse-path classifier read `raw_scheme`; the
  # serialize seam reads this field but always runs with
  # protocol_handling = "keep", where it equals `raw_scheme`. Cached because
  # the Stage-A key already carries `protocol_handling`.
  list(name = "final_scheme", default = NA_character_, template = character(1)),
  # The `source_*` fields hold how the source SPELLED a part, where that is not
  # what the parsed column beside it says, and NA everywhere else (#44): `HTTP`
  # for `http`, `%68.com` for `h.com`, `u:` for the user `u`. Read them through
  # `.as_spelled()` only. RFC 3986 sec 6.2.2 makes these folds normalizations,
  # which the `source` serializer form must not apply (RUL-007). A port's
  # spelling is in `parse_state`.
  list(
    name = "source_scheme", default = NA_character_, template = character(1)
  ),
  # The scheme the PARSE settled on, before `protocol_handling` rewrites it
  # into `final_scheme` (RUL-016): a port's default-ness is a fact about the
  # parsed scheme (RFC 3986 sec 6.2.3; WHATWG port state), never about the
  # scheme the projection renders, so Stage B keys the default-port table off
  # this column. So do the `scheme` column, the verdicts, the general
  # eligibility masks and the WHATWG query encode set (RURL-uxkksgtu).
  # Cached: a parse fact.
  list(name = "raw_scheme", default = NA_character_, template = character(1)),
  list(name = "final_host", default = NA_character_, template = character(1)),
  list(name = "source_host", default = NA_character_, template = character(1)),
  list(name = "is_ip_host", default = NA, template = logical(1)),
  list(name = "raw_path", default = NA_character_, template = character(1)),
  list(name = "raw_query", default = NA_character_, template = character(1)),
  list(name = "raw_fragment", default = NA_character_, template = character(1)),
  list(name = "raw_user", default = NA_character_, template = character(1)),
  list(name = "raw_password", default = NA_character_, template = character(1)),
  list(
    name = "source_userinfo", default = NA_character_, template = character(1)
  ),
  list(name = "raw_port", default = NA_integer_, template = integer(1)),
  list(name = "domain_ascii", default = NA_character_, template = character(1)),
  list(
    name = "domain_unicode", default = NA_character_, template = character(1)
  ),
  list(name = "tld_ascii", default = NA_character_, template = character(1)),
  list(name = "tld_unicode", default = NA_character_, template = character(1)),
  list(name = "host_is_ace", default = FALSE, template = logical(1)),
  list(name = "looks_like_protocol", default = FALSE, template = logical(1)),
  # Which parser got the row (`.ROUTE`, R/route.R), or why none did
  # (`.REFUSAL`): one of the two is NA. By the refusal the verdict layers tell a
  # scheme the settings refuse from a syntax failure. The route is known for a
  # row its parser failed too, where `parse_state` is NA.
  list(name = "route", default = NA_character_, template = character(1)),
  list(name = "refusal", default = NA_character_, template = character(1)),
  list(name = "is_scheme_relative", default = FALSE, template = logical(1)),
  # host:port input (RURL-aldwnots): matches the scheme regex but reads as a
  # bare host and port under scheme inference. The host diagnostics ask.
  list(name = "looks_like_host_port", default = FALSE, template = logical(1)),
  # The parser read the row behind an `http://` that inference supplied. Keys
  # and joins frame it (`.url_key_scheme_presence()`).
  list(name = "scheme_inferred", default = FALSE, template = logical(1)),
  # Scheme-less input carrying userinfo (D5): drives the warning-userinfo status
  # and the NA clean_url in Stage B. Cached with the rest of Stage A.
  list(name = "scheme_less_userinfo", default = FALSE, template = logical(1)),
  # Whether this row's userinfo was actually SPLIT into a username and a
  # password (RURL-ovpguvva). Stage B keys the WHATWG userinfo percent-encode
  # set off it, because encoding an UNDIVIDED userinfo would render its
  # structural ":" as "%3A". Cached with the rest of Stage A: it is a fact
  # about the parse, not a presentation choice.
  list(name = "general_userinfo_split", default = FALSE, template = logical(1)),
  # Whether the PARSED authority carried a userinfo delimiter at all
  # (RUL-001, ADR 0017 row 12). Distinct from `raw_user`/`raw_password`, which
  # `.blank_to_na()` empties for `http://@host/` and `http://:@host/`: the
  # delimiter is a parse fact the `credential_handling = "reject"` dial in
  # Stage B keys off, so it must survive a cache hit like the other facts.
  list(name = "authority_userinfo", default = FALSE, template = logical(1)),
  # What the parser that owned the row knew and the columns above cannot say:
  # the route, empty against absent, the path and host kinds, the `//`, and the
  # port's spelling. Packed in one string by `.pack_parse_state()` and read
  # through `.unpack_parse_state()` or, for one part's presence,
  # `.recorded_presence()` (R/parse-state.R). NA for a null row.
  list(name = "parse_state", default = NA_character_, template = character(1)),
  # These six and `route` serve the diagnostics alone (#40), cached so that
  # they parse nothing a second time: the host token as written, which of
  # WHATWG's input steps changed the row, whether its backslash step decides
  # which host the row names (#77), and whether a WHATWG host holds a code point
  # of `.WEB_HOST_GAP_BYTES`. No public column shows them.
  list(name = "input_host", default = NA_character_, template = character(1)),
  list(name = "backslash_rewritten", default = FALSE, template = logical(1)),
  list(name = "host_in_doubt", default = FALSE, template = logical(1)),
  list(name = "control_char_stripped", default = FALSE, template = logical(1)),
  list(
    name = "leading_trailing_stripped", default = FALSE, template = logical(1)
  ),
  list(name = "host_charset_shimmed", default = FALSE, template = logical(1)),
  # Whether Stage A produced NO usable parse for this row (a refusal or a parse
  # failure). Cached WITH the other fields rather than signaled by caching a
  # NULL value, so a null row's `refusal`, which is what distinguishes an
  # admission REJECTION from a syntax FAILURE, survives a cache hit instead of
  # reverting to its default. Without this the layered verdicts (R/verdicts.R)
  # would depend on cache warmth, which P1.1 §2 forbids.
  list(name = "null_row", default = TRUE, template = logical(1))
)
