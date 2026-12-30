# Email / userinfo diagnostic vocabulary (PRD
# design/prd/email-userinfo-diagnostics.md; RURL-zyoahfpv).
#
# First slice: the per-recipient companion helper get_mailto_recipients() for
# the positional `to` of a mailto: URL. Structural FACTS only, never a gate
# (ADR 0012 D5) and never a new safe_parse_url column (ADR 0006). Each fact
# names the grammar it was judged against; the same source is projected as
# RFC 6068 mailto vocabulary (mailto_*) AND, independently, as an SMTP RFC 5321
# candidate (smtp_*). PSL knowledge is separate and explicitly non-validating.
#
# The SMTP wire-projection tier (octet lengths, SMTPUTF8, wire domain form) and
# the scheme-less `userinfo-form` URL-level fact are DEFERRED follow-up slices
# per the PRD's default-on/opt-in tiering.
#
# Provenance-preserving contract (PRD "Model"): the positional `to` arrives RAW
# (still percent-encoded) as the general-parser path; we tokenize BEFORE
# decoding so a `%2C` is never a recipient separator and an encoded quote/
# bracket (`%22`/`%5B`/`%5D`) still protects a raw comma, then percent-decode
# each field EXACTLY ONCE and classify the decoded token. We never decode the
# whole string first (that would turn `%2C` data into delimiters).

# --- Grammar character sets --------------------------------------------------

# RFC 5322 atext (obs excluded), shared by RFC 6068 dot-atom-text.
.EMAIL_ATEXT_CHARS <- c(
  LETTERS, letters, as.character(0:9),
  "!", "#", "$", "%", "&", "'", "*", "+", "-", "/",
  "=", "?", "^", "_", "`", "{", "|", "}", "~"
)

# --- Small structural predicates ---------------------------------------------

# A byte outside ASCII, in byte mode (ADR 0019). In valid UTF-8 a non-ASCII
# code point is exactly a run of such bytes, so this reads as the code-point
# class `[^\u0000-\u007F]` did; stringi read a stray octet as U+FFFD, which is
# non-ASCII too.
.email_has_non_ascii <- function(x) {
  # Base grepl() in byte mode, not .bytes_detect(): that layer refuses latin1,
  # and a latin1 byte above 0x7F is non-ASCII as well. The pattern is a
  # constant ASCII class, so the layer's pattern check has nothing to refuse.
  out <- grepl("[^\\x00-\\x7f]", x, perl = TRUE, useBytes = TRUE)
  out[is.na(x)] <- NA
  out
}

# Whether `x` has something on both sides of every dot: not empty, and no
# leading, trailing or double dot.
.email_dots_separate <- function(x) {
  nzchar(x) && !startsWith(x, ".") && !endsWith(x, ".") &&
    !grepl("..", x, fixed = TRUE)
}

# dot-atom-text = 1*atext *("." 1*atext): no leading/trailing/double dot, every
# non-dot character an atext.
.email_valid_dot_atom_text <- function(x) {
  if (!.email_dots_separate(x)) {
    return(FALSE)
  }
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  all(ch %in% c(".", .EMAIL_ATEXT_CHARS)) && all(ch[ch != "."] %in%
    .EMAIL_ATEXT_CHARS)
}

# Quoted content without its surrounding quotes. RFC 6068 section 2 items
# 2 and 3 exclude NO-WS-CTL and whitespace, even after a backslash. Only
# escaped NUL survives from RFC 5322 section 4.1's obs-qp (RURL-mxsyzrho).
# RFC 5321 section 4.1.2 admits space in both qtextSMTP and quoted-pairSMTP.
# RFC 6531 section 3.3 extends only qtextSMTP here with UTF8-non-ascii.
#
# `code` is the content as integer code points, NUL included as 0L: an R string
# cannot hold the NUL an obs-qp may escape, so the caller hands code points.
.email_valid_quoted_codes <- function(code, smtp) {
  if (anyNA(code)) {
    return(FALSE)
  }
  n <- length(code)
  escaped <- .email_escaped_codes(code)
  if (escaped[n + 1L]) {
    return(FALSE) # dangling escape
  }
  escaped <- escaped[seq_len(n)]
  lower <- if (smtp) 32L else 33L
  ok <- code >= lower & code <= 126L & (escaped | code != 34L)
  all(ok | if (smtp) code >= 128L & !escaped else code == 0L & escaped)
}

# Which code points a backslash escapes, for the content's positions and the
# one after its end (TRUE there: a last backslash with nothing to escape).
.email_escaped_codes <- function(code) {
  escaped <- logical(length(code) + 1L)
  for (i in which(code == 92L)) {
    # A backslash that is itself escaped escapes nothing.
    escaped[i + 1L] <- !escaped[i]
  }
  escaped
}

# The string form of the check above. Percent-decoded mailto content is UTF-8
# (RFC 6068), and utf8ToInt() reads the bytes as UTF-8 whatever the string's
# mark and the session locale (RURL-iwtrwayz), so no enc2utf8() transcode from
# the locale is involved. Octets that are not UTF-8 give NA, hence FALSE.
.email_valid_quoted_content <- function(inner) {
  .email_valid_quoted_codes(utf8ToInt(inner), smtp = TRUE)
}

# SMTPUTF8 dot-atom: like dot-atom-text but non-ASCII scalar values are admitted
# alongside ASCII atext (RFC 6531 extends atext with UTF8-non-ascii).
.email_valid_smtputf8_dot_atom <- function(x) {
  if (!.email_dots_separate(x)) {
    return(FALSE)
  }
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  non_dot <- ch[ch != "."]
  all(non_dot %in% .EMAIL_ATEXT_CHARS | .email_has_non_ascii(non_dot))
}

# RFC 5321 sub-domain labels: Let-dig [*Ldh-str Let-dig], ASCII, no
# leading/trailing hyphen, dot-separated.
.email_valid_smtp_domain <- function(x) {
  if (isTRUE(.email_has_non_ascii(x)) || !.email_dots_separate(x)) {
    return(FALSE)
  }
  labels <- strsplit(x, ".", fixed = TRUE)[[1L]]
  all(grepl("^[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?$", labels))
}

# RFC 5321 address-literal body (surrounding brackets already stripped), section
# 4.1.3: an IPv4 dotted-quad, or an IPv6 address behind the tag "IPv6:", which
# ABNF reads in any letter case (RFC 5234 section 2.3).
.email_valid_address_literal <- function(inner) {
  if (.bytes_detect(inner, "^[Ii][Pp][Vv]6:")) {
    return(.email_valid_ipv6(.bytes_cut(inner, 6L, .Machine$integer.max)))
  }
  .email_valid_ipv4(inner)
}

# `Snum 3("." Snum)`: four numbers up to 255, zeros in front allowed. The dots
# separate them and never end them, which strsplit() alone does not see (#115).
.email_valid_ipv4 <- function(x) {
  oct <- .bytes_split_fixed(x, ".", keep_trailing_empty = TRUE)[[1L]]
  length(oct) == 4L && all(grepl("^[0-9]{1,3}$", oct)) &&
    all(as.integer(oct) <= 255L)
}

# `IPv6-addr` differs from the address in a URL (`.web_ipv6_valid()`) in two
# points. An IPv4 tail may have zeros in front, and "::" stands for two groups
# at least, so that no more than six are written beside it (#119).
.email_valid_ipv6 <- function(x) {
  tail <- .bytes_cut(x, .last_byte_index(x, ":") + 1L, .Machine$integer.max)
  if (grepl(".", tail, fixed = TRUE)) {
    if (!.email_valid_ipv4(tail)) {
      return(FALSE)
    }
    x <- paste0(.bytes_cut(x, 1L, .last_byte_index(x, ":")), "0:0")
  }
  groups <- .bytes_split_fixed(x, ":", keep_trailing_empty = TRUE)[[1L]]
  .web_ipv6_valid(x) &&
    (!grepl("::", x, fixed = TRUE) || sum(nzchar(groups)) <= 6L)
}

# --- The provenance-preserving lexer -----------------------------------------

# Explode a raw string into UNITS, where a `%XX` percent-triplet is one unit
# and every other character is its own unit. Classification and separator
# detection then operate on units so an encoded delimiter is a single,
# recognizable token.
#
# Linear in the input (RURL-tnlbvcpl): the triplets are found in one vectorized
# pass rather than by appending units one at a time. A hex digit is never `%`,
# so two triplet starts can never overlap and the left-to-right scan this
# replaces found exactly these starts. Mode: exact string equality on
# the characters `strsplit(fixed = TRUE)` returns; no pattern, no locale table.
.EMAIL_HEX_DIGITS <- c(as.character(0:9), LETTERS[1:6], letters[1:6])

.email_units <- function(s) {
  ch <- strsplit(s, "", fixed = TRUE)[[1L]]
  n <- length(ch)
  if (n < 3L) {
    return(ch)
  }
  hex <- ch %in% .EMAIL_HEX_DIGITS
  lead <- seq_len(n - 2L)
  start <- which(ch[lead] == "%" & hex[lead + 1L] & hex[lead + 2L])
  if (length(start) == 0L) {
    return(ch)
  }
  keep <- rep(TRUE, n)
  keep[c(start + 1L, start + 2L)] <- FALSE
  units <- ch[keep]
  units[cumsum(keep)[start]] <-
    paste0(ch[start], ch[start + 1L], ch[start + 2L])
  units
}

# Structural role of each unit (vectorized). A RAW delimiter and its
# percent-encoded spelling share a role (so `%22`/`%5B`/`%5D`/`%5C` protect
# commas just like raw ones); `%2C`/`%40` are DATA (role "other") and never act
# as separators. A triplet's hex digits fold ASCII-only: both spellings are
# listed, so no case mapping (and no locale) is involved.
.EMAIL_UNIT_ROLES <- c(
  "\"" = "quote", "%22" = "quote",
  "[" = "bopen", "%5B" = "bopen", "%5b" = "bopen",
  "]" = "bclose", "%5D" = "bclose", "%5d" = "bclose",
  "\\" = "bslash", "%5C" = "bslash", "%5c" = "bslash",
  "," = "comma",
  "@" = "at"
)

.email_unit_role <- function(u) {
  role <- unname(.EMAIL_UNIT_ROLES[match(u, names(.EMAIL_UNIT_ROLES))])
  role[is.na(role)] <- "other"
  role
}

# The context after each structural role that stands outside both contexts, and
# the role that ends each context. A bracket inside quotes and a quote inside
# brackets are text.
.EMAIL_CONTEXT_OPENED <- c(
  quote = "quotes", bopen = "brackets", bclose = "outside",
  bslash = "outside", comma = "outside", at = "outside"
)
.EMAIL_CONTEXT_CLOSER <- c(quotes = "quote", brackets = "bclose")

# Positions of the units with role `target` ("comma" or "at") that stand
# outside quote and bracket context. Inside quotes a backslash escapes the next
# unit, whatever its role. Only structural units can change the context, so the
# loop visits those alone and the scan stays linear in the input.
.email_structural_positions <- function(units, target) {
  role <- .email_unit_role(units)
  idx <- which(role != "other")
  hit <- logical(length(idx))
  context <- "outside"
  escaped <- 0L
  for (k in seq_along(idx)) {
    i <- idx[k]
    if (i == escaped) {
      next
    }
    r <- role[i]
    if (context == "outside") {
      hit[k] <- r == target
      context <- .EMAIL_CONTEXT_OPENED[[r]]
    } else if (r == .EMAIL_CONTEXT_CLOSER[[context]]) {
      context <- "outside"
    } else if (r == "bslash" && context == "quotes") {
      escaped <- i + 1L
    }
  }
  idx[hit]
}

# Split a raw positional `to` into raw recipient tokens on separator commas
# (raw comma outside quote and bracket context). Returns character(0) for an
# empty/NA `to`. A trailing separator yields a trailing empty token (an empty
# addr-spec, later classified invalid) -- we never silently drop recipients.
.email_split_recipients <- function(raw_to) {
  if (is.na(raw_to) || !nzchar(raw_to)) {
    return(character(0))
  }
  units <- .email_units(raw_to)
  cuts <- .email_structural_positions(units, "comma")
  if (length(cuts) == 0L) {
    return(paste(units, collapse = ""))
  }
  is_sep <- logical(length(units))
  is_sep[cuts] <- TRUE
  # Token k holds the units after separator k - 1; a factor with every level
  # keeps the empty tokens that adjacent or edge separators delimit.
  token <- factor(cumsum(is_sep)[!is_sep], levels = 0:length(cuts))
  parts <- split(units[!is_sep], token)
  vapply(parts, paste, character(1L), collapse = "", USE.NAMES = FALSE)
}

# Split a raw recipient into (raw local-part, raw domain) at the STRUCTURAL `@`
# (a raw `@` outside quote and bracket context). Exactly one such `@` is a
# well-formed addr-spec; zero or many -> $ok = FALSE (malformed, still a
# resolved recipient). Never splits at an encoded `%40` or a quoted `@`.
.email_split_addr_spec <- function(raw_recipient) {
  units <- .email_units(raw_recipient)
  at_positions <- .email_structural_positions(units, "at")
  if (length(at_positions) != 1L) {
    return(list(ok = FALSE, local = NA_character_, domain = NA_character_))
  }
  p <- at_positions[1L]
  n <- length(units)
  list(
    ok = TRUE,
    local = paste(units[seq_len(p - 1L)], collapse = ""),
    domain = paste(units[seq_len(n - p) + p], collapse = "")
  )
}

# --- Field decode (the ONE decode of an addr-spec half) ----------------------

# Percent-decode one raw addr-spec half exactly once. RFC 6068 section 2 has
# every non-ASCII character of a mailto URI encoded as UTF-8 and then
# percent-encoded, so decoded octets that are not valid UTF-8 (`a%E9`, a
# truncated `%C3`) spell no addr-spec part: the half is NA, and those octets
# never leave the parser (RURL-otrpfhmq) -- not into the classifiers, which
# read NA as "invalid". validUTF8() is a byte test: the same in every locale.
#
# A `%00` triplet is NA too (RURL-rujjbahq). An R string cannot hold the
# NUL it decodes to. .pct_unescape() used to stop there, handing on only the
# prefix (`a%00zz` read as `a`, `evil.com%00.good.com` as `evil.com`); it now
# keeps the triplet as written (RURL-fpujlvoq), which the classifiers would
# judge as three addr-spec characters. NUL is neither atext (RFC 5322 section
# 3.2.3) nor RFC 6068's dtext-no-obs, so a domain holding one is invalid. A
# local part admits one only as RFC 5322's obsolete quoted-pair (section 4.1,
# obs-qp: `"\<NUL>"`), so the local-part form is judged on the code points
# .email_local_codes() gives, NUL included, never on this NA (RURL-mxsyzrho);
# the decoded local part itself stays NA. `%00` has no hex
# letter, so the fixed match covers every case spelling, and no other triplet
# can overlap it.
.email_decode_field <- function(raw) {
  if (!is.na(raw) && grepl("%00", raw, fixed = TRUE, useBytes = TRUE)) {
    return(NA_character_)
  }
  dec <- .pct_unescape(raw)
  if (is.na(dec) || !validUTF8(dec)) NA_character_ else dec
}

# --- Classifiers (operate on the ONCE-decoded field) -------------------------

# A decoded field the classifiers can judge: present, non-empty, and valid
# UTF-8. RFC 6068 section 2 has every non-ASCII character of a mailto URI
# encoded as UTF-8 and then percent-encoded octet by octet, so a field whose
# decoded octets are not UTF-8 (`a%E9`, a truncated `%C3`) is no RFC 6068
# addr-spec part: the recipient's own "invalid", never the "invalid multibyte
# string" throw nchar() and strsplit() raise on it, which stopped the whole
# vectorized call (RURL-lotjvpnt). .email_decode_field() already turns such a
# field into NA, so for its callers the validUTF8() here is a second line of
# defense for any caller that decodes on its own. validUTF8() is a byte test,
# so the verdict is the same under every locale.
.email_decoded_ok <- function(dec) {
  !is.na(dec) && nzchar(dec) && validUTF8(dec)
}

# The once-decoded code points of a raw local part, a `%00` triplet read as the
# NUL (0L) it encodes, or NULL when a stretch between `%00` triplets does not
# decode to UTF-8 (RFC 6068 section 2). An R string cannot hold NUL, so the
# stretches are decoded by .email_decode_field() one by one and joined with 0L;
# a UTF-8 sequence never holds a 0x00 octet, so cutting at one splits no
# character. `%00` is a single unit of .email_units(), so `%2500` holds none.
.email_local_codes <- function(raw) {
  if (is.na(raw)) {
    return(NULL)
  }
  units <- .email_units(raw)
  is_nul <- units == "%00"
  stretch <- factor(cumsum(is_nul)[!is_nul], levels = 0:sum(is_nul))
  parts <- split(units[!is_nul], stretch)
  codes <- vector("list", length(parts))
  for (k in seq_along(parts)) {
    dec <- .email_decode_field(paste(parts[[k]], collapse = ""))
    if (is.na(dec) || !validUTF8(dec)) {
      return(NULL)
    }
    codes[[k]] <- c(if (k > 1L) 0L, utf8ToInt(dec))
  }
  unlist(codes, use.names = FALSE)
}

# RFC 6068 local-part form of the code points .email_local_codes() gives. A
# quoted-string admits RFC 5322 section 4.1's obs-qp before a null octet, the
# one obsolete form RFC 6068 section 2 does not forbid (items 2 and 3 forbid
# <NO-WS-CTL> and whitespace), so `"\<NUL>"` is a "quoted-string"
# (RURL-mxsyzrho). dot-atom-text has no obsolete form here (item 2 forbids
# RFC 5322's obs-local-part).
.email_classify_local_codes <- function(code) {
  if (length(code) == 0L || anyNA(code)) {
    return("invalid")
  }
  if (.email_codes_quoted(code)) {
    content <- code[-c(1L, length(code))]
    form <- "quoted-string"
    ok <- .email_valid_quoted_codes(content, smtp = FALSE)
  } else {
    form <- "dot-atom-text"
    ok <- !any(code == 0L) && .email_valid_dot_atom_text(intToUtf8(code))
  }
  if (ok) form else "invalid"
}

# Whether the code points stand between double quotes.
.email_codes_quoted <- function(code) {
  n <- length(code)
  n >= 2L && code[1L] == 34L && code[n] == 34L
}

.email_classify_mailto_domain <- function(dec) {
  if (!.email_decoded_ok(dec)) {
    return("invalid")
  }
  if (startsWith(dec, "[") && endsWith(dec, "]")) {
    # RFC 6068 section 2: "[" *dtext-no-obs "]", printable ASCII without the
    # brackets and the backslash.
    code <- utf8ToInt(substring(dec, 2L, nchar(dec) - 1L))
    ok <- all(code %in% c(33:90, 94:126))
    return(if (ok) "bracketed-domain" else "invalid")
  }
  if (isTRUE(.email_has_non_ascii(dec))) {
    return(if (isTRUE(.validate_idna_domain_vec(dec))) "idna2008-domain" else
      "invalid")
  }
  if (.email_valid_dot_atom_text(dec)) "ascii-dot-atom-text" else "invalid"
}

.email_classify_smtp_rhs <- function(dec) {
  if (!.email_decoded_ok(dec)) {
    return("invalid")
  }
  if (startsWith(dec, "[") && endsWith(dec, "]")) {
    inner <- substring(dec, 2L, nchar(dec) - 1L)
    return(if (.email_valid_address_literal(inner)) "address-literal" else
      "invalid")
  }
  if (.email_valid_smtp_domain(dec)) "domain" else "invalid"
}

# --- SMTP wire-projection facts (opt-in tier) --------------------------------
#
# These require an ACTUAL serialized wire projection of the address (RFC 5321
# transport, RFC 6531 SMTPUTF8), not just syntax. Octet counts are measured on
# the UTF-8 wire bytes, never on decoded character length. All are computed only
# when the caller opts in with `smtp_wire = TRUE`; otherwise the columns carry
# the "unavailable"/NA sentinel (see the helper).

# The domain's wire form. `dd` is the once-decoded domain; `dform`/`sform` are
# the already-computed mailto/SMTP-syntax classifications.
.email_smtp_domain_wire_form <- function(dd, dform, sform) {
  if (identical(sform, "address-literal")) {
    "address-literal"
  } else if (identical(dform, "idna2008-domain")) {
    # A non-ASCII domain that punycoder accepts projects to Unicode U-labels on
    # the wire (which requires SMTPUTF8); its A-label projection would avoid it.
    "u-label-domain"
  } else if (identical(dform, "ascii-dot-atom-text") &&
    identical(sform, "domain")) {
    if (.host_is_ace(dd)) "a-label-domain" else "ascii-domain"
  } else {
    "unavailable"
  }
}

# SMTP local-part wire mode, judged as an RFC 5321 / RFC 6531 mailbox local-part
# (Dot-string / Quoted-string, optionally UTF8-extended) -- DELIBERATELY
# independent of the RFC 6068 `mailto_local_part_form` verdict, since a bare
# non-ASCII local-part is invalid RFC 6068 syntax yet is precisely the SMTPUTF8
# trigger. Returns "ascii", "smtputf8", or "unavailable".
#
# RFC 5321 section 4.1.2 has no obsolete forms (qtextSMTP and quoted-pairSMTP
# are %d32-126 only), so a local part that is an RFC 6068 quoted-string only by
# RFC 5322's obs-qp before a null octet has no wire projection: "unavailable"
# (RURL-mxsyzrho). It reaches here as the NA .email_decode_field() gives.
.email_smtp_localpart_mode <- function(ld) {
  # Octets that are not UTF-8 have no SMTPUTF8 (RFC 6531) projection either.
  if (!.email_decoded_ok(ld)) {
    return("unavailable")
  }
  ok <- if (nchar(ld) >= 2L && startsWith(ld, "\"") && endsWith(ld, "\"")) {
    .email_valid_quoted_content(substring(ld, 2L, nchar(ld) - 1L))
  } else {
    .email_valid_smtputf8_dot_atom(ld)
  }
  if (!isTRUE(ok)) {
    "unavailable"
  } else if (isTRUE(.email_has_non_ascii(ld))) {
    "smtputf8"
  } else {
    "ascii"
  }
}

# Envelope wire mode for the whole address. SMTPUTF8 is required by a non-ASCII
# local-part alone, OR by a domain sent as U-labels (RFC 6531 sections 3.4/3.2;
# RFC 6530 section 4.2).
.email_smtp_envelope_wire_mode <- function(local_mode, domain_wire_form) {
  if (identical(domain_wire_form, "unavailable") ||
    identical(local_mode, "unavailable")) {
    "unavailable"
  } else if (identical(local_mode, "smtputf8") ||
    identical(domain_wire_form, "u-label-domain")) {
    "smtputf8"
  } else {
    "ascii"
  }
}

.email_octet_length <- function(x) {
  sum(nchar(x, type = "bytes"))
}

# --- Public helper -----------------------------------------------------------

# A `mailto:` scheme as either standard can find it: behind leading C0 controls
# or spaces, and with tabs and newlines between its letters, which WHATWG step 1
# removes. It lets through more than either accepts; the router decides.
.MAILTO_SPELLING <- paste0(
  "\\A[\\x00-\\x20]*+[Mm]",
  paste0("[\\t\\n\\r]*+", c("[Aa]", "[Ii]", "[Ll]", "[Tt]", "[Oo]", ":"),
         collapse = "")
)

#' List the recipients of mailto: links
#'
#' One row per recipient, with the two halves of the address and what kind each
#' is. For most uses \code{mailto_local_part_raw} (before the \code{@@}) and
#' \code{mailto_domain_raw} (after it) are enough.
#'
#' In detail, it reports structural, per-recipient \emph{facts} about the
#' recipients in the positional \code{to} of a
#' \code{mailto:} URL --- the comma-separated \code{addr-spec} list before the
#' \code{?} (RFC 6068 section 2). Recipients carried in \code{to}/\code{cc}/
#' \code{bcc} \emph{hfields} are RFC 5322 address-lists and are deliberately
#' \strong{out of scope}; only the positional list is analyzed.
#'
#' Each fact \strong{names the grammar it was judged against}. The left of the
#' \code{addr-spec} is classified as an RFC 6068 \code{local-part} and,
#' independently, the right is classified both as RFC 6068 \code{mailto} domain
#' vocabulary and as an SMTP (RFC 5321) mailbox right-hand side --- these are
#' distinct grammars, so no single column spans them. Public-suffix knowledge is
#' reported separately and is explicitly \strong{non-validating}: a known suffix
#' is not mailbox validity.
#'
#' @section Facts, not a gate: These are \strong{selected structural facts}, not
#'   a conformance oracle and never a validator. A recipient's classification
#'   never turns a parse into an error, and the absence of an \code{invalid}
#'   value does not imply the address is deliverable or fully RFC-conformant.
#'   No DNS resolution or deliverability check is performed.
#'
#' @section The URL's own verdict: The recipients are read from the
#'   \code{mailto:} path whether or not the URL parses under
#'   \code{url_standard}, so a URL the standard rejects still yields its
#'   recipients, for diagnosis. Each row says whether the URL itself parsed:
#'   \code{parse_status} is the URL's \code{\link{safe_parse_urls}} status and
#'   \code{url_diagnostics} its \code{\link{get_url_diagnostics}} tokens,
#'   under the same \code{url_standard}, \code{missing_scheme} and
#'   \code{scheme_acceptance}. Under \code{"rfc3986"}, \code{mailto:a@bücher.de}
#'   yields a recipient whose domain is \code{"idna2008-domain"}, with
#'   \code{parse_status} \code{"error"} and the token
#'   \code{"unicode-outside-rfc3986-uri"}: RFC 3986 (sections 2, 2.5) and
#'   RFC 6068 (section 2) write a non-ASCII character only percent-encoded as
#'   UTF-8, and \code{mailto:a@b\%C3\%BCcher.de} parses. Filter on
#'   \code{parse_status} to keep only the recipients of URLs that parse.
#'
#' @section SMTP wire-projection facts (opt-in): Set \code{smtp_wire = TRUE} to
#'   additionally compute the SMTP transport facts that require an actual
#'   serialized wire projection of the address (octet-length limits per RFC 5321
#'   section 4.5.3.1, and the SMTPUTF8 envelope mode per RFC 6531/6530). These
#'   are octet facts on the UTF-8 wire bytes, distinct from the syntax
#'   classifications above and from DNS. When \code{smtp_wire = FALSE} (the
#'   default) the five \code{smtp_*} wire columns are still present but carry
#'   the \code{"unavailable"}/\code{NA} sentinel; the same sentinel is used for
#'   a recipient whose address cannot be projected (an invalid mailbox).
#'
#' @section Provenance-preserving parse: The positional list is tokenized on the
#'   \strong{raw} (still percent-encoded) source before decoding, so an encoded
#'   comma (\code{\%2C}) is never a recipient separator and an encoded quote or
#'   bracket (\code{\%22}, \code{\%5B}/\code{\%5D}) still protects a raw comma;
#'   each field is then percent-decoded exactly once and classified. A field
#'   whose decoded octets are not valid UTF-8 is classified \code{"invalid"},
#'   and so is a domain holding \code{\%00} (a null octet). A local-part
#'   admits a null octet only as RFC 5322's obsolete quoted-pair (section
#'   4.1, \code{obs-qp}), inside a quoted-string: the local-part of
#'   \code{mailto:\%22\%5C\%00\%22@b.com} is a \code{"quoted-string"}, while
#'   \code{a\%00zz} and \code{\%22\%00\%22} are \code{"invalid"}.
#'
#' @section Recipients are not the URL's host or user: A \code{mailto:} URL
#'   with no \code{//} is an opaque path and has no host (WHATWG URL Standard;
#'   RFC 3986 section 3), so \code{\link{get_host}}, \code{\link{get_user}},
#'   \code{\link{get_domain}} and \code{\link{get_host_type}} report none for
#'   it. Its recipients, each one's local-part and domain, are read here.
#'
#' @param url A character vector of URLs, or a factor. Non-\code{mailto:} URLs
#'   (and, under \code{scheme_acceptance = "web"}, all \code{mailto:} URLs,
#'   which the web allowlist does not accept) contribute no rows.
#' @param ... Rarely needed: \code{scheme_acceptance}, by its full name. See
#'   \code{\link{rurl_options}}.
#' @param url_standard Standard profile passed to the general parser. A
#'   \code{mailto:} path is opaque, so this does not affect the recipient
#'   classification; it decides \code{parse_status} and
#'   \code{url_diagnostics}. It defaults to \code{"rfc3986"}, the generic
#'   syntax RFC 6068 builds on; \code{NULL} means \code{"whatwg"}, as it does
#'   everywhere else, so \code{url_standard = NULL} is not the same as omitting
#'   the argument here.
#' @param smtp_wire Logical; when \code{TRUE}, compute the opt-in SMTP
#'   wire-projection columns (see the corresponding section). Defaults to
#'   \code{FALSE}.
#' @inheritParams safe_parse_url
#' @return A \code{data.frame} (always, including for length-1 or all-empty
#'   input) with one row per positional-\code{to} recipient and columns:
#'   \describe{
#'     \item{\code{url}}{the source URL the recipient came from.}
#'     \item{\code{recipient_index}}{1-based index of the recipient within that
#'       URL's positional list.}
#'     \item{\code{mailto_local_part_raw}}{the recipient's local-part as it
#'       stands in the URL's path, before any percent-decoding
#'       (\code{"a\%00zz"}), so a local-part classified \code{"invalid"} is
#'       still at hand. Under \code{"rfc3986"} that is the input's own
#'       spelling; under \code{"whatwg"} it is the spelling the standard's
#'       parse gives the path (a non-ASCII character is percent-encoded as
#'       UTF-8, and a tab or newline is removed). \code{NA}
#'       when the recipient has no single structural \code{@}.}
#'     \item{\code{mailto_local_part_form}}{RFC 6068 local-part form:
#'       \code{"dot-atom-text"}, \code{"quoted-string"} or
#'       \code{"invalid"}. RFC 6068 section 2 forbids RFC 5322's
#'       \code{obs-local-part} and \code{NO-WS-CTL} (a C0 control other
#'       than a null octet, tab, line feed or carriage return, or U+007F) and
#'       whitespace in a local-part, so of RFC 5322's obsolete forms (section
#'       4.1) only \code{obs-qp} before a null octet, a backslash then
#'       \code{\%00} inside the quotes, is a \code{"quoted-string"}; RFC 5321
#'       (section 4.1.2) has no obsolete forms, so such a local-part has no
#'       SMTP wire projection (\code{"unavailable"}).}
#'     \item{\code{mailto_domain_raw}}{the recipient's domain (the right of
#'       the \code{addr-spec}) as it stands in the URL's path, before any
#'       percent-decoding, on the same terms as
#'       \code{mailto_local_part_raw}; \code{NA} exactly where that column is.
#'       This is where a recipient's domain is read: a \code{mailto:} URL has
#'       no host, so \code{\link{get_host}} gives \code{NA} for it.}
#'     \item{\code{mailto_domain_form}}{RFC 6068 domain form:
#'       \code{"ascii-dot-atom-text"}, \code{"idna2008-domain"},
#'       \code{"bracketed-domain"} or \code{"invalid"}.
#'       \code{"idna2008-domain"} is a domain with a non-ASCII character that
#'       \code{punycoder::validate_domain(strict = TRUE)} accepts. That call
#'       checks the form of the name and its length, not whether IDNA2008
#'       (RFC 5892) allows each character, so a domain with a symbol, such as
#'       U+2603, has this form too.}
#'     \item{\code{smtp_mailbox_rhs_syntax_form}}{RFC 5321 mailbox RHS form,
#'       independent of the mailto grammar and of DNS: \code{"domain"},
#'       \code{"address-literal"} or \code{"invalid"}.}
#'     \item{\code{public_suffix_known}}{\code{TRUE}/\code{FALSE} whether the
#'       domain's public suffix is known to the PSL (non-validating);
#'       \code{NA} when the RHS is not a domain form.}
#'     \item{\code{smtp_domain_wire_form}}{(opt-in) \code{"ascii-domain"},
#'       \code{"a-label-domain"}, \code{"u-label-domain"},
#'       \code{"address-literal"}, or \code{"unavailable"}.}
#'     \item{\code{smtp_envelope_wire_mode}}{(opt-in) \code{"ascii"},
#'       \code{"smtputf8"}, or \code{"unavailable"}.}
#'     \item{\code{smtp_envelope_address_requires_smtputf8}}{(opt-in) logical;
#'       \code{NA} when no wire projection could be made.}
#'     \item{\code{smtp_local_part_length_ok}}{(opt-in) logical, serialized
#'       local-part at most 64 octets; \code{NA} when unavailable.}
#'     \item{\code{smtp_direct_forward_path_fits}}{(opt-in) logical, the octet
#'       length of \code{"<" + Mailbox + ">"} is at most 256; \code{NA} when
#'       unavailable. The familiar 254 is the RFC 3696 EID 1690 derivation of
#'       this path limit, not a standalone production.}
#'     \item{\code{parse_status}}{the source URL's parse status, as
#'       \code{\link{safe_parse_urls}} reports it (see the corresponding
#'       section); the same for every recipient of that URL.}
#'     \item{\code{url_diagnostics}}{a list-column whose element is the
#'       character vector of the source URL's
#'       \code{\link{get_url_diagnostics}} tokens (\code{character(0)} when
#'       none). A token is a fact, not always a fault: a \code{mailto:} URL
#'       that parses usually carries
#'       \code{"transform-skipped-ineligible-scheme"}, so select on
#'       \code{parse_status}, not on an empty list.}
#'   }
#' @seealso \code{\link{get_url_diagnostics}}, \code{\link{safe_parse_url}}
#' @export
#' @examples
#' get_mailto_recipients("mailto:jane@example.com")
#' get_mailto_recipients("mailto:a@example.com,\"b,c\"@example.org")
#' # opt-in SMTP wire-projection facts
#' get_mailto_recipients("mailto:a@xn--mnchen-3ya.de", smtp_wire = TRUE)
get_mailto_recipients <- function(url,
                                  ...,
                                  smtp_wire = FALSE,
                                  missing_scheme = NULL,
                                  url_standard = "rfc3986") {
  smtp_wire <- .validate_flag(smtp_wire, "smtp_wire")
  opts <- .call_options(
    "get_mailto_recipients", list(...), missing_scheme = missing_scheme,
    url_standard = url_standard
  )
  url <- unname(.url_vector(url))

  empty <- data.frame(
    url = character(0),
    recipient_index = integer(0),
    mailto_local_part_raw = character(0),
    mailto_local_part_form = character(0),
    mailto_domain_raw = character(0),
    mailto_domain_form = character(0),
    smtp_mailbox_rhs_syntax_form = character(0),
    public_suffix_known = logical(0),
    smtp_domain_wire_form = character(0),
    smtp_envelope_wire_mode = character(0),
    smtp_envelope_address_requires_smtputf8 = logical(0),
    smtp_local_part_length_ok = logical(0),
    smtp_direct_forward_path_fits = logical(0),
    parse_status = character(0),
    stringsAsFactors = FALSE
  )
  empty$url_diagnostics <- list()
  if (length(url) == 0L) {
    return(empty)
  }

  # Parsed directly, not through safe_parse_urls()'s input seams, so the
  # input boundary is here (RURL-cwzickqy): a bytes-marked element is a row
  # with no recipients, where it used to throw out of the whole call. The
  # `url` column below still echoes the caller's element.
  # The general route's own input step (the WHATWG step 1 strip under
  # "whatwg"), so the recipients are split from the string the verdict below
  # is decided on: `mailto:a@b\t.de` is `mailto:a@b.de` there.
  # Only rows spelled like a `mailto:` are read, so a column of links costs one
  # scan and no parse.
  prepared <- .prepare_url_input(url)$url
  spelled <- which(.bytes_detect(prepared, .MAILTO_SPELLING))
  if (length(spelled) == 0L) {
    return(empty)
  }
  read <- .read_components(prepared[spelled], opts)
  is_mailto <- .is(read$route, "general") &
    .is(.ascii_tolower(read$scheme), "mailto")

  # The recipients are split from the general parser's path whatever the URL
  # parse verdict, so each row also carries that verdict and its diagnostics
  # (maintainer ruling 2026-10-25, RUL-031): a recipient of a URL the selected
  # standard rejects is a diagnostic fact, never a validity claim. Both come
  # from the same entry points the caller would use, so they cannot drift.
  mailto_idx <- spelled[is_mailto]
  path <- rep(NA_character_, length(url))
  path[spelled] <- read$path
  verdict <- rep(NA_character_, length(url))
  diags <- vector("list", length(url))
  if (length(mailto_idx) > 0L) {
    verdict[mailto_idx] <- .extract_from_urls(
      url[mailto_idx], "parse_status", opts, null_value = "error"
    )
    diags[mailto_idx] <- ._url_metadata_vec(url[mailto_idx], opts)$diagnostics
  }

  rows <- vector("list", length(url))
  for (i in mailto_idx) {
    recips <- .email_split_recipients(path[i])
    if (length(recips) == 0L) {
      next
    }
    per <- lapply(recips, .email_recipient_facts, smtp_wire = smtp_wire)
    rows[[i]] <- data.frame(
      url = url[i],
      recipient_index = seq_along(recips),
      do.call(rbind.data.frame, c(per, list(
        stringsAsFactors = FALSE, make.row.names = FALSE
      ))),
      parse_status = verdict[i],
      stringsAsFactors = FALSE
    )
    rows[[i]]$url_diagnostics <- rep(list(diags[[i]]), length(recips))
  }
  rows <- rows[!vapply(rows, is.null, logical(1L))]
  if (length(rows) == 0L) {
    return(empty)
  }
  do.call(rbind, c(rows, list(make.row.names = FALSE)))
}

# Classify one raw recipient token into the per-recipient fact columns (without
# `url`/`recipient_index`, which the caller adds). Returns a one-row-ready named
# list. The five smtp_* wire facts carry the "unavailable"/NA sentinel unless
# `smtp_wire` is TRUE and the address projects.
.email_recipient_facts <- function(raw_recipient, smtp_wire) {
  out <- list(
    mailto_local_part_raw = NA_character_,
    mailto_local_part_form = "invalid",
    mailto_domain_raw = NA_character_,
    mailto_domain_form = "invalid",
    smtp_mailbox_rhs_syntax_form = "invalid",
    public_suffix_known = NA,
    smtp_domain_wire_form = "unavailable",
    smtp_envelope_wire_mode = "unavailable",
    smtp_envelope_address_requires_smtputf8 = NA,
    smtp_local_part_length_ok = NA,
    smtp_direct_forward_path_fits = NA
  )
  split <- .email_split_addr_spec(raw_recipient)
  if (!split$ok) {
    return(out)
  }
  out$mailto_local_part_raw <- split$local
  out$mailto_domain_raw <- split$domain
  ld <- .email_decode_field(split$local)
  dd <- .email_decode_field(split$domain)
  out$mailto_local_part_form <-
    .email_classify_local_codes(.email_local_codes(split$local))
  out$mailto_domain_form <- .email_classify_mailto_domain(dd)
  out$smtp_mailbox_rhs_syntax_form <- .email_classify_smtp_rhs(dd)
  out$public_suffix_known <- if (out$mailto_domain_form %in%
    c("ascii-dot-atom-text", "idna2008-domain")) {
    !is.na(.psl_public_suffix(dd))
  } else {
    NA
  }
  if (!smtp_wire) {
    return(out)
  }

  local_mode <- .email_smtp_localpart_mode(ld)
  dwf <- .email_smtp_domain_wire_form(
    dd, out$mailto_domain_form, out$smtp_mailbox_rhs_syntax_form
  )
  wire_mode <- .email_smtp_envelope_wire_mode(local_mode, dwf)
  out$smtp_domain_wire_form <- dwf
  out$smtp_envelope_wire_mode <- wire_mode
  out$smtp_envelope_address_requires_smtputf8 <- if (
    identical(wire_mode, "unavailable")) {
    NA
  } else {
    identical(wire_mode, "smtputf8")
  }
  if (!identical(local_mode, "unavailable")) {
    out$smtp_local_part_length_ok <- .email_octet_length(ld) <= 64L
  }
  if (!identical(wire_mode, "unavailable")) {
    path <- paste0("<", ld, "@", dd, ">")
    out$smtp_direct_forward_path_fits <- .email_octet_length(path) <= 256L
  }
  out
}
