# Output surface (e) -- the v3 comparison key: the engine, plus the two exported
# wrappers at the foot of the file.
#
# `registers/verification-deferrals.md` VD-001 probes this surface with
# `export:get_url_key;...;export:url_anti_join`, and deferral-gate D3 fires the
# moment ANY of those eight names appears in NAMESPACE -- at which point all 51
# of VD-001's cells must be covered in the same change (P0.5 failure condition
# 3). That is why the engine landed unexported first and why the eight exports
# then landed together, with `verification/key-join-discharge.md` claiming
# `DISCHARGED[VD-001]` in the same change. Output surface (b) did the same:
# VD-002 records `.serialize_whatwg_full_vec` / `.serialize_rfc_full_vec`
# shipping in `df00da8` while the public `serialize_url()` waited for P2.5, and
# D3 stayed green throughout because the probe named only the export.
#
# Surface discipline (design/work/url-v3/contracts/key-join-contracts.md):
#
#   * The key is derived from the CANONICAL IDENTITY STATE -- after standard
#     interpretation, before any cleaning or display transform -- and NEVER from
#     `clean_url` or any other presentation string (P3.1 D-A, C-06). It shares
#     `.fsss_record_vec()` and `.fsss_encode_record_vec()` with surface (b) for
#     exactly that reason: that builder is the only place the identity record
#     is assembled, and that step the only place its path and query are
#     encoded as the standard's URL record holds them.
#   * NO PRESENTATION DIAL reaches it (P3.1 D-A.3). The posture below pins every
#     cleaning/display knob to its identity value, so `path_encoding`,
#     `host_encoding`, `www_handling`, case, query cleaning, `port_handling`,
#     index/trailing-slash and every profile bundle are structurally incapable
#     of moving a key byte. This is the load-bearing non-interference
#     invariant.
#   * Framing is INJECTIVE, not delimiter concatenation (P3.1 D-A.2). Component
#     distinctness is guaranteed by construction, never hoped for by escaping.
#   * The key is NOT a URL and must never be rendered as one.

# Bumped when the key's byte layout changes; bumped when any default or rule
# changes what two URLs compare equal (P3.1 D-B). Both travel INSIDE the framed
# bytes, so a key minted under other semantics can never compare equal to one
# minted here -- "no release may silently reinterpret a persisted older key".
.URL_KEY_SCHEMA_VERSION <- 1L
.URL_KEY_POLICY_VERSION <- 2L

# Typed keyability reasons (P3.1 D-C). `NA` alone is forbidden: it would
# conflate missing input with an invalid parse, so every non-keyable row carries
# one of these instead.
.URL_KEY_REASONS <- c(
  "ok", "missing-input", "empty-input", "invalid-parse"
)

.URL_KEY_STANDARDS <- c("whatwg", "rfc3986")
.URL_KEY_SCHEME_EQUALITY <- c("exact", "http_https", "http_https_missing")

# The scheme family the relaxed modes collapse, and the token they collapse it
# to. The token is deliberately UNSPELLABLE as a scheme: `/` is outside RFC
# 3986's `scheme` production (`[A-Za-z][A-Za-z0-9+.-]*`), so no input can
# present a real scheme that forges membership in the collapsed class. A token
# like `http+https` would be forgeable, since `+` IS in the production.
.URL_KEY_COLLAPSED_SCHEMES <- c("http", "https")
.URL_KEY_COLLAPSED_SCHEME_TOKEN <- "http/https"

# The comparison-key policy. ONE immutable, symmetric, versioned object shared
# by both sides of any comparison or join -- side-specific rules are prohibited
# because equality must stay symmetric and transitive
# (`contracts/key-join-contracts.md:66`).
#
# `standard` defaults to "whatwg" per P3.2 D-A: the key surface was new in v3,
# with no persisted keys and no back-compat debt, so it anchors to a standard's
# identity semantics rather than to `parse_url()`'s `NULL` infer-a-scheme
# heuristic. `NULL` is deliberately NOT accepted -- an unnamed standard cannot
# freeze key bytes, which is the whole point of KJ-O1.
#
# `url_key_policy()` at the foot of this file is the exported wrapper. Its
# `url_standard = NULL` names one, "whatwg" (ADR 0020 D4).
.url_key_policy_spec <- function(standard = "whatwg",
                                 scheme_equality = "exact") {
  standard <- match.arg(standard, .URL_KEY_STANDARDS)
  scheme_equality <- match.arg(scheme_equality, .URL_KEY_SCHEME_EQUALITY)

  # `http_https` was blocked with `http_https_missing` until the owner ruled on
  # RURL-ixlultql. The clash was real: rows 1, 2 and 7 of the scheme/port truth
  # table force `HTTP:80 ~ HTTPS:443` under transitive closure, while row 6
  # declared that pair `distinct` in both relaxed columns, and equality is
  # contractually an equivalence relation (`:66`). The ruling amends row 6's
  # relaxed cells to `equal`, which is exactly the closure, so the mode became
  # implementable without picking a side. The contract TEXT still reads
  # `distinct` on purpose -- that edit rides the cp-snapshot-3 seal
  # (RURL-isbsbrry); this code ships against a PROPOSED record, as
  # `serialize_url()` did against P2.5.
  #
  # `http_https_missing` stays refused for a DIFFERENT reason, so the citation
  # moves with it. Row 8 declares `missing scheme/no port` == `HTTP/no port`,
  # which collapsing scheme + presence cannot deliver: the pair also differs on
  # `authority_delimiter_present`, which P1.2 D-A frames as independent
  # identity. Satisfying row 8 needs a third collapse reaching into a SETTLED
  # contract, and row 11's scheme-relative branch is defective on top of that
  # (RURL-kmkyicpt). Tracked as RURL-ixxvjjwj.
  if (identical(scheme_equality, "http_https_missing")) {
    stop(
      "`scheme_equality = \"http_https_missing\"` is not available yet. ",
      "Use \"exact\" or \"http_https\".",
      call. = FALSE
    )
  }

  structure(
    list(
      standard = standard,
      scheme_equality = scheme_equality,
      key_version = .URL_KEY_POLICY_VERSION,
      schema_version = .URL_KEY_SCHEMA_VERSION
    ),
    class = "rurl_url_key_policy"
  )
}

# The versions of a policy are part of every key made with it. One that another
# version of rurl saved would write that version's number into keys that this
# version frames, and those can differ from the keys it was saved with. NULL for
# a policy of this version, else the message for the error.
.url_key_policy_outdated <- function(policy) {
  versions <- function(p) {
    as.character(c(p[["key_version"]], p[["schema_version"]]))
  }
  current <- .url_key_policy_spec()
  if (identical(versions(policy), versions(current))) {
    return(NULL)
  }
  paste0(
    "`policy` comes from another version of rurl, whose keys differ. Make a ",
    "new one with `url_key_policy()`, and make the keys you stored again from ",
    "their URLs."
  )
}

# The key's own parse posture. Two axes differ from the serializer's
# (`.standard_parse_options()`), and both are forced by the contract, not by
# preference:
#
#   * `scheme_policy = "infer"` -- unlike the serializer, the key needs
#     missing-scheme rows to be KEYABLE and distinguishable ("missing scheme/no
#     port" vs "HTTP/no port", `:112-115`), and `http_https_missing` exists only
#     to collapse them, which a never-match NA could not express. Presence is
#     framed separately (`.url_key_scheme_presence()`), so inference informs the
#     effective scheme WITHOUT erasing the fact that none was written -- exactly
#     what `:80` requires: "inference never exists only to erase missing".
#   * `scheme_acceptance = "general"` -- the key must cover opaque and
#     non-web schemes, not just the web set.
#
# Every remaining knob is the standard's own identity posture, from the profile
# the serializer uses. Nothing here is a caller-visible dial.
.url_key_parse_options <- function(policy, engine = NULL) {
  .standard_parse_options(
    policy$standard, engine,
    scheme_policy = "infer", scheme_acceptance = "general"
  )
}

# Scheme SOURCE state, framed independently of the effective scheme (`:80`),
# from what the router recorded about a parsed row (`.route_scheme()`,
# R/route.R).
#
# `//host` is scheme-relative, an unresolved-reference kind that ratification Q4
# pins as DISTINCT from "missing" and therefore never collapsed by
# `http_https_missing`.
#
# `scheme_inferred` is the router's reading, not the shape of the text, which
# cannot tell a scheme from a host:port: `h.com` satisfies RFC 3986's `scheme`
# production. Under `whatwg` the key's inference reads `h.com:80/` as host
# `h.com`, port 80, and the truth table calls it "missing scheme `:80`" (row 9).
# Under `rfc3986` inference does not reach the shape, which parses as the
# written scheme `h.com` and the path `80/` (RFC 3986 section 3.1; RUL-014,
# RUL-038). Calling that scheme inferred also split `tel:1` from `tel:1#f`,
# although a fragment is no part of the key (#60).
#
# Getting this wrong was NOT harmless. Misreading presence as `explicit` also
# makes `.url_key_port()` eligible to normalize the row's `:80` away under the
# INFERRED http scheme, which ratification Q4 forbids. Under `exact` the two
# errors cancel -- the wrong presence keeps `h.com:80/` distinct from `h.com/`,
# masking the wrong port -- and a relaxed mode that collapses presence removes
# the compensation, making `h.com:80/` == `h.com/`. Verified by measurement, and
# pinned by tests over both modes.
.url_key_scheme_presence <- function(scheme_relative, scheme_inferred) {
  out <- rep("explicit", length(scheme_relative))
  out[scheme_inferred] <- "inferred"
  out[scheme_relative] <- "scheme-relative"
  out
}

# The key's port rule (`port` row). The default port of the row's OWN EXPLICIT
# scheme is no port, for the five schemes that have one: `http`, `https`, `ftp`,
# `ws` and `wss` (WHATWG URL section 4.2; RFC 3986 section 6.2.3). Until RUL-044
# that was `http` and `https` alone (ratification Q8). Everything else stays:
#
#   * an INFERRED scheme normalizes nothing, so `h.com:80/x` != `http://h.com/x`
#     (ratification Q4: no effective-scheme guessing). That is why this reads
#     `syntactic_port` and not the record's `port`, whose WHATWG elision does
#     not ask who supplied the scheme.
#   * another scheme's default stays significant, so `https://h:80/` keeps `80`.
.url_key_port <- function(scheme, syntactic_port, presence) {
  out <- syntactic_port
  at <- which(
    presence == "explicit" & out == .scheme_default_port_vec(scheme)
  )
  out[at] <- NA_character_
  out
}

# The authority fields of the record, for the key. WHATWG's file state gives
# `file:/x` and `file:x` the empty host of `file:///x` (URL Standard section
# 4.4), and its serializer writes the three alike, so they frame alike
# (RUL-044). RFC 3986 tells a missing authority from an empty one.
.url_key_authority <- function(rec, standard) {
  out <- rec[c("authority_delimiter_present", "host_kind", "host")]
  if (.is_whatwg(standard)) {
    file <- which(.is(rec$scheme, "file"))
    out$authority_delimiter_present[file] <- TRUE
    hostless <- file[is.na(rec$host[file])]
    out$host_kind[hostless] <- "empty"
    out$host[hostless] <- ""
  }
  out
}

# The relaxed scheme collapse (key-policy `:81`, truth-table rows 6-7 as
# amended). Applied to the framed scheme field ONLY, and only for the two named
# web schemes -- "every other valid scheme remains exact", so the ws/wss pair,
# which shares http/https's default ports, is untouched.
#
# MUST run after `.url_key_port()`, and must never be fed to it. The contract
# opens the truth table with the sequencing rule (`:99`): default-port
# normalization happens BEFORE collapsing and uses "each row's own explicit
# recognized scheme". Feed the collapsed token to the port rule and neither
# `scheme == "http"` nor `scheme == "https"` matches, so rows 1-2 stop
# normalizing; collapse the scheme first and instead `https://h.com:80/` would
# lose its `:80`, breaking row 4. Only this order satisfies both.
#
# Transitivity is structural rather than argued: the collapse is a FUNCTION of
# the field, so key equality stays equality of a projection -- an equivalence
# relation by construction, whatever the table says.
.url_key_scheme_collapse <- function(scheme, scheme_equality) {
  if (identical(scheme_equality, "exact")) {
    return(scheme)
  }
  out <- scheme
  hit <- !is.na(out) & out %in% .URL_KEY_COLLAPSED_SCHEMES
  out[hit] <- .URL_KEY_COLLAPSED_SCHEME_TOKEN
  out
}

# Injective length-prefixed framing (P3.1 D-A.2). Each field emits
# `<nbytes>:<utf8 bytes>`, and `NA` emits the digit-free sentinel `-:`. A
# decoder reads the length, then exactly that many bytes, so no component value
# -- however many separators, control bytes or `:`s it carries -- can be
# mistaken for a field boundary. That is what makes collision a structural
# impossibility rather than an escaping problem.
#
# Byte counts come from `nchar(type = "bytes")` over an explicitly UTF-8
# transcoded value, so the frame is identical under every locale. It counts
# octets as `stri_numbytes()` did (RURL-dddxutjf). Lengths are
# only ever COUNTED here, never used to slice a field, so the
# code-point/native-index does not arise.
#
# The transcode, `stri_enc_toutf8(validate = TRUE)`, is a declared ADR 0019
# exception (RURL-yyeohqah): it decodes an invalid sequence with one U+FFFD
# per maximal subpart, as the WHATWG Encoding Standard's UTF-8 decoder does,
# which base R has no call for. test-stringi-semantic-exceptions.R pins it on
# a fixture table of truncated, overlong, surrogate and above-U+10FFFF
# sequences.
#
# A field that starts with U+FEFF is transcoded with an ASCII `x` spliced on
# first, and that one byte is cut off after it. stri_enc_toutf8() reads a
# U+FEFF that starts its input as a byte-order mark and drops it, so
# `\ufeffh.example.com` framed as `13:h.example.com` and the key collided with
# its unmarked twin's. The mark is field data (ADR 0005), so it must reach the
# frame, and the byte count counts it. Only those rows are spliced: a splice
# on every row costs a paste per field, and
# paste0() translates a field that is not UTF-8 by the locale, which the
# transcode alone does not. A field led by the mark holds a code point latin1
# cannot spell, so it is UTF-8 or native already (RURL-dquaxcaz).
.url_key_frame <- function(fields) {
  n <- unique(lengths(fields))
  stopifnot(length(n) == 1L)
  if (n == 0L) {
    return(character(0))
  }
  pieces <- lapply(fields, function(x) {
    x <- as.character(x)
    enc <- stringi::stri_enc_toutf8(x, validate = TRUE)
    lead <- .starts_with_bom(x)
    if (any(lead)) {
      enc[lead] <- substring(
        stringi::stri_enc_toutf8(paste0("x", x[lead]), validate = TRUE),
        2L, .Machine$integer.max
      )
    }
    out <- paste0(nchar(enc, type = "bytes"), ":", enc)
    out[is.na(x)] <- "-:"
    out
  })
  do.call(paste0, pieces)
}

# The identity tuple, in a FIXED order. `fragment` and `userinfo` are absent by
# contract, not by omission: ratification Q5 makes both invisible to
# web-resource identity, and their structural state stays available for
# diagnostics on the parse side.
#
# `authority_delimiter_present` + `host_kind` carry the authority state (P1.2
# D-A). `authority_payload_kind` is deliberately NOT framed: the only
# distinction it adds over `host_kind` for a keyable row is a userinfo-only
# (`//user@/p` against `///p`), and that is precisely a userinfo distinction,
# which Q5 excludes from identity.
#
# The path and the query are read from `.fsss_encode_record_vec()`, the step
# `serialize_url()` reads too, so under `whatwg` each is framed as the URL
# record holds it -- percent-encoded by the standard's own sets -- and two URLs
# whose WHATWG serializations agree on them frame the same bytes: `http://h/p{`
# and `http://h/p%7B` both frame `/p%7B`, `foo:/p?<U+200B>q` and
# `foo:/p?%E2%80%8Bq` both frame `%E2%80%8Bq` (RURL-pjrqnqvb, RURL-ommuyaqi).
# Under `rfc3986` that step returns the record as written.
.url_key_state_vec <- function(url, policy, engine = NULL) {
  opts <- .url_key_parse_options(policy, engine)
  rec <- .fsss_encode_record_vec(
    .fsss_record_vec(url, policy$standard, engine, opts = opts),
    policy$standard
  )
  presence <- .url_key_scheme_presence(rec$scheme_relative, rec$scheme_inferred)
  # Order is load-bearing, see `.url_key_scheme_collapse()`: the port rule reads
  # the row's OWN scheme off the record, and only then is the framed scheme
  # field collapsed. `rec$scheme` is never overwritten, so no later reader can
  # pick up the token by accident.
  port <- .url_key_port(rec$scheme, rec$syntactic_port, presence)
  scheme <- .url_key_scheme_collapse(rec$scheme, policy$scheme_equality)
  authority <- .url_key_authority(rec, policy$standard)

  list(
    ok = rec$ok,
    fields = list(
      # Policy identity leads the tuple: a key minted under a different version,
      # standard or equality mode can then never collide with one minted here.
      key_version = rep(as.character(policy$key_version), length(url)),
      schema_version = rep(as.character(policy$schema_version), length(url)),
      standard = rep(policy$standard, length(url)),
      scheme_equality = rep(policy$scheme_equality, length(url)),
      scheme_presence = presence,
      scheme = scheme,
      authority_delimiter_present = ifelse(
        authority$authority_delimiter_present, "T", "F"
      ),
      host_kind = authority$host_kind,
      host = authority$host,
      port = port,
      path_kind = rec$path_kind,
      rfc_path_form = rec$rfc_path_form,
      path = rec$path,
      query_kind = rec$query_kind,
      query = rec$query
    )
  )
}

# Typed keyability, in precedence order (P3.1 D-C). Missing input and an invalid
# parse are separated by construction, which is the one thing D-C forbids
# conflating.
.url_key_reason_vec <- function(url, ok) {
  out <- rep("ok", length(url))
  out[!ok] <- "invalid-parse"
  empty <- !is.na(url) & !nzchar(url)
  out[empty & !ok] <- "empty-input"
  out[is.na(url)] <- "missing-input"
  out
}

# Constructor for the classed key. A classed CHARACTER vector, so `==`, `match`,
# `duplicated` and `%in%` -- everything the join family needs -- work on the
# framed bytes natively and cannot disagree with each other. Versions ride in
# attributes as the contract's "class metadata", and also inside the bytes.
.new_url_key <- function(value, policy, reason) {
  structure(
    value,
    key_version = policy$key_version,
    schema_version = policy$schema_version,
    standard = policy$standard,
    scheme_equality = policy$scheme_equality,
    keyability = reason,
    class = "rurl_url_key"
  )
}

# The comparison projection. Length-preserving and names-preserving; the policy
# is scalar and is never silently recycled.
.url_key_compute_vec <- function(url, policy = .url_key_policy_spec(),
                                 engine = NULL) {
  if (!inherits(policy, "rurl_url_key_policy")) {
    stop("`policy` must be a rurl_url_key_policy object.", call. = FALSE)
  }
  outdated <- .url_key_policy_outdated(policy)
  if (!is.null(outdated)) {
    stop(outdated, call. = FALSE)
  }
  nms <- names(url)
  if (is.factor(url)) {
    url <- as.character(url)
  }
  url <- unname(url)
  n <- length(url)
  if (n == 0L) {
    return(.new_url_key(character(0), policy, character(0)))
  }
  if (!is.character(url)) {
    url <- vapply(
      as.list(url),
      function(u) if (is.character(u) && length(u) == 1L) u else NA_character_,
      character(1)
    )
  }

  st <- .url_key_state_vec(url, policy, engine)
  # The reason reads the caller's element, not the prepared one: a
  # bytes-marked row prepares to NA, but the caller passed a value, so it is
  # an invalid parse rather than missing input.
  reason <- .url_key_reason_vec(url, st$ok)
  value <- rep(NA_character_, n)
  keep <- which(st$ok)
  if (length(keep) > 0L) {
    value[keep] <- .url_key_frame(lapply(st$fields, function(f) f[keep]))
  }
  names(value) <- nms
  .new_url_key(value, policy, reason)
}

# --- classed-key methods -----------------------------------------------------

# The policy prints as what it IS -- the four fields that decide equality --
# rather than as the bare list `str()` would show. Both versions are displayed
# because they are the fields that make a persisted key re-readable.
#' @export
print.rurl_url_key_policy <- function(x, ...) {
  cat(sprintf(
    paste0("<rurl_url_key_policy> standard=%s  scheme_equality=%s  ",
           "key_version=%d  schema_version=%d\n"),
    x$standard, x$scheme_equality, x$key_version, x$schema_version
  ))
  invisible(x)
}

# A checksum of each key: 8 hex digits, NA for NA. The bytes are the
# coefficients of a polynomial, taken modulo the largest prime below 2^32, so
# two keys of one length that differ in one byte never share a checksum. Others
# can, with a chance of about one in four billion for a pair.
#
# Every product stays below 2^53, where a double is exact: a weight is below
# 2^32, the base below 2^21 and a byte below 2^8. The sum is taken in two halves
# for the same reason.
.url_key_checksum <- function(v) {
  prime <- 4294967291
  uniq <- unique(v[!is.na(v)])
  if (length(uniq) == 0L) {
    return(rep(NA_character_, length(v)))
  }
  n <- max(nchar(uniq, type = "bytes"))
  weight <- Reduce(
    function(w, i) (w * 1664525) %% prime, seq_len(n), 1, accumulate = TRUE
  )
  sums <- vapply(uniq, function(key) {
    b <- as.integer(charToRaw(key))
    part <- (b * weight[seq_along(b) + 1L]) %% prime
    high <- sum(part %/% 65536) %% prime
    ((high * 65536) %% prime + sum(part %% 65536)) %% prime
  }, numeric(1), USE.NAMES = FALSE)
  hex <- sprintf("%04x%04x", as.integer(sums %/% 65536),
                 as.integer(sums %% 65536))
  hex[match(v, uniq)]
}

# Why each key is NA, "ok" for one that is not. NA where nobody knows: code that
# went around the methods below can leave reasons that no longer fit the keys.
.url_key_reasons <- function(x) {
  none <- is.na(unclass(x))
  reason <- attr(x, "keyability")
  if (length(reason) != length(none)) {
    reason <- rep(NA_character_, length(none))
  }
  reason[none & .is(reason, "ok")] <- NA_character_
  reason[!none] <- "ok"
  as.vector(reason)
}

# The printable form is DIAGNOSTICS ONLY (P3.1 D-A.2). It never round-trips and
# is never a URL: a checksum of the framed bytes tells two keys apart, and shows
# none of the bytes, which hold the whole path (`user:pw@host.example` is a
# scheme and a path).
#' @export
format.rurl_url_key <- function(x, ...) {
  v <- as.character(x)
  reason <- .url_key_reasons(x)
  out <- paste0("<url_key ", .url_key_checksum(v), ">")
  out[is.na(v)] <- paste0("<non-keyable: ", reason[is.na(v)], ">")
  out[is.na(reason)] <- "<non-keyable>"
  names(out) <- names(v)
  out
}

# What `order()` and `sort()` compare: the rank of the bytes. Without it base R
# compares the keys in pairs through `[`, which copies them all each time
# (#135), and as `rank()` does with or without it. The radix sort gives one
# order in every locale.
#' @export
xtfrm.rurl_url_key <- function(x) {
  v <- as.character(x)
  match(v, sort(unique(v), method = "radix"))
}

# As a column of `data.frame()`. The default method takes a vector with a class
# of its own in newer versions of R only.
#' @export
as.data.frame.rurl_url_key <- function(x, ...) {
  as.data.frame.vector(x, ...)
}

#' @export
print.rurl_url_key <- function(x, ...) {
  cat(sprintf(
    "<rurl_url_key> n=%d  standard=%s  scheme_equality=%s  key_version=%d\n",
    length(x), attr(x, "standard"), attr(x, "scheme_equality"),
    attr(x, "key_version")
  ))
  print(format(x), quote = FALSE)
  invisible(x)
}

# The four fields a key object names its policy with.
.url_key_policy_of <- function(x) {
  attributes(x)[c("key_version", "schema_version", "standard",
                  "scheme_equality")]
}

# Subsetting keeps the class, the policy metadata AND the per-row keyability
# reasons aligned with the rows that survived. Dropping the attributes here
# would make `key[i]` a bare character vector and silently lose the version the
# contract requires the key to carry. A row that is not there is missing.
#' @export
`[.rurl_url_key` <- function(x, i, ...) {
  v <- unclass(x)
  out <- v[i]
  at <- seq_along(v)
  names(at) <- names(v)
  at <- unname(at[i])
  reason <- attr(x, "keyability")
  if (length(reason) != length(v)) {
    reason <- .url_key_reasons(x)
  }
  reason <- reason[at]
  reason[is.na(at)] <- "missing-input"
  attributes(out) <- c(list(names = names(out)), .url_key_policy_of(x), list(
    keyability = reason, class = "rurl_url_key"
  ))
  out
}

# Putting keys together, and into each other, keeps the reasons too. `rbind()`
# assigns the rows of its second table into the first. An NA put in is a missing
# input. Anything else, a key of another policy included, is no key of `x`'s
# policy, and then the result is a plain character vector.
#' @export
c.rurl_url_key <- function(..., recursive = FALSE, use.names = TRUE) {
  parts <- list(...)
  policy <- .url_key_policy_of(parts[[1L]])
  values <- unlist(lapply(parts, .url_key_plain), use.names = use.names)
  if (!all(vapply(parts, .url_key_fits, NA, policy = policy))) {
    return(values)
  }
  .new_url_key(values, policy, unlist(lapply(parts, .url_key_reasons_of)))
}

#' @export
`[<-.rurl_url_key` <- function(x, i, value) {
  policy <- .url_key_policy_of(x)
  out <- as.character(x)
  out[i] <- .url_key_plain(value)
  if (!.url_key_fits(value, policy)) {
    return(out)
  }
  # The reasons take the same places, by name too, and a gap is missing.
  reason <- .url_key_reasons(x)
  names(reason) <- names(x)
  reason[i] <- .url_key_reasons_of(value)
  gap <- seq_along(out) > length(x) & is.na(out) & is.na(reason)
  reason[gap] <- "missing-input"
  .new_url_key(out, policy, unname(reason))
}

# Whether `value` can stand among the keys of `policy`: keys of that policy, or
# nothing but NA.
.url_key_fits <- function(value, policy) {
  if (inherits(value, "rurl_url_key")) {
    return(identical(.url_key_policy_of(value), policy))
  }
  is.null(value) || (is.atomic(value) && all(is.na(value)))
}

.url_key_plain <- function(value) {
  out <- as.character(value)
  names(out) <- names(value)
  out
}

.url_key_reasons_of <- function(value) {
  if (inherits(value, "rurl_url_key")) {
    return(.url_key_reasons(value))
  }
  rep("missing-input", length(value))
}

#' @export
as.character.rurl_url_key <- function(x, ...) {
  v <- unclass(x)
  attributes(v) <- NULL
  names(v) <- names(unclass(x))
  v
}

# --- the exported surface ----------------------------------------------------
#
# Two thin wrappers. They add no behavior on purpose: the engine above is what
# `tests/testthat/test-url-key.R` pins, and a wrapper that re-implemented any of
# it would give the public surface a second, unpinned notion of identity.
#
# NO `engine` ARGUMENT, deliberately, and it is not an oversight. The key frames
# no PSL-derived component, so a `pslr` engine cannot move a key byte -- that is
# asserted, not assumed (`test-url-key.R`). A public `engine =` here would
# therefore be a dial that provably does nothing. The six joins DO take one,
# because `warnings = "reject"` reads the L3 PSL annotation and a divergent
# suffix list can move eligibility: identity is engine-independent, eligibility
# is not, and the two signatures say so.

#' Set what counts as the same URL
#'
#' Two settings for [get_url_key()] and the [url_join] functions: the standard,
#' and whether `http` and `https` count as the same.
#'
#' Cleaning options are not among them, on purpose. They describe how a URL
#' should look, and would match pages that are different.
#'
#' @section What a key takes into account:
#' * The scheme, host, port, path and query count. So do the order of the
#'   query's parameters, a trailing slash, letter case in the path, and a bare
#'   `?`.
#' * The user name, password and fragment don't.
#' * Escapes count as written: `/%7Ea` and `/~a` are two URLs, and so are
#'   `/%c3%a9` and `/%C3%A9`.
#' * Under WHATWG, the letter case of the host doesn't count for http, https,
#'   ftp, ws, wss and file. It does for other schemes, such as ftps, and always
#'   under RFC 3986.
#' * The scheme's own port is the same as no port: `:80` under http and ws,
#'   `:443` under https and wss, `:21` under ftp. No other port is ignored.
#' * `file:/a`, `file:a` and `file:///a` are the same under WHATWG. Under
#'   RFC 3986 they are three URLs.
#' * A host without a scheme, such as `example.com`, gets a key too. It equals
#'   neither the key of `http://example.com` nor that of `https://example.com`.
#'
#' @section Keys you store:
#' A key holds the policy and a version number. If a later rurl compares URLs
#' differently, its keys don't match the old ones, so you can't mix them up. The
#' policy has that number too. One that you saved with another version of rurl
#' gives an error, so store its two settings and not the object.
#'
#' @param url_standard `"whatwg"` (default) or `"rfc3986"`.
#' @param scheme_equality `"exact"` (default) tells `http` and `https` apart.
#'   `"http_https"` treats them as one. All other schemes stay apart, `ws` and
#'   `wss` included. `"http_https_missing"` is reserved and gives an error.
#' @param ... Nothing. It makes you write the name of the next option.
#'
#' @return An object of class `rurl_url_key_policy`.
#'
#' @seealso [get_url_key()], [url_join]
#'
#' @examples
#' u <- c("http://example.com/", "https://example.com/")
#'
#' duplicated(get_url_key(u))
#'
#' either <- url_key_policy(scheme_equality = "http_https")
#' duplicated(get_url_key(u, either))
#'
#' @export
url_key_policy <- function(url_standard = "whatwg",
                           ...,
                           scheme_equality = c("exact", "http_https",
                                               "http_https_missing")) {
  standard <- .named_standard(
    "url_key_policy", list(...), url_standard, !missing(url_standard)
  )
  # `match.arg(NULL, choices)` quietly returns the first choice. A key's bytes
  # are frozen under the policy it names, so the mistake is refused.
  if (is.null(scheme_equality)) {
    stop(
      "`scheme_equality` must be named; NULL is not accepted. ",
      "Pass scheme_equality = \"exact\" or \"http_https\".",
      call. = FALSE
    )
  }
  .url_key_policy_spec(
    standard = standard,
    scheme_equality = match.arg(scheme_equality)
  )
}

#' Compare URLs and find duplicates
#'
#' Gives each URL a key. Two URLs have the same key if the standard reads them
#' as the same address: `HTTP://Example.com:80/a` and `http://example.com/a`.
#' Use keys to find duplicates, to group or to match.
#'
#' For two tables use [url_left_join()] and its siblings, which do this for you.
#'
#' By default these make no difference: letter case in the scheme and host, the
#' scheme's own port (`:80` on http, `:443` on https, `:21` on ftp), `.` and
#' `..` steps, the user name, the password and the `#fragment`. These do: `http`
#' or `https`, `/a` or `/a/`, and an escape such as `/%7Ea` for `/~a`.
#' [url_key_policy()] lists what counts, and can treat `http` and `https` as
#' one.
#'
#' @section URLs that can't be read:
#' Their key is `NA`, and `attr(key, "keyability")` says why: `"missing-input"`,
#' `"empty-input"` or `"invalid-parse"`. `example.com/a`, without a scheme, has
#' a key, but `//example.com/a` has one only with
#' `url_standard = "rfc3986"`.
#'
#' Digits after a colon are read as a port, as in `localhost:3000`. So
#' `tel:0123` and `tel:123` have one key, and `tel:5551234567` has none, since
#' no port is that high. If your list has phone links, take
#' `url_key_policy("rfc3986")`, which reads `tel:` as a scheme.
#'
#' Take care with [duplicated()], [match()] and `%in%`: base R treats all `NA`s
#' as equal, so two unreadable strings look like duplicates. Add `is.na()`, as
#' the example does. The [url_join] functions never match such rows.
#'
#' `[`, `c()` and `rbind()` of data frames keep the reasons, as long as all keys
#' were made with the same policy. `order()` and `sort()` are fast, and give one
#' order in every locale. `rank()` is slow and follows the locale: write
#' `rank(xtfrm(key))`.
#'
#' @section The key is not a URL:
#' Compare it, store it, sort and group by it, but don't show or parse it. Keep
#' the URL in another column. The text of a key holds the path and the query,
#' and so any password that the standard reads as a part of the path, as in
#' `user:pw@host.example`.
#'
#' A key prints as a short checksum, `<url_key 1b2f9a04>`. Equal keys have the
#' same one. Different keys nearly always differ in it, but not always, so
#' compare the keys and not what they print.
#'
#' @param url A character vector of URLs, or a factor.
#' @param policy The result of [url_key_policy()].
#'
#' @return A character vector of class `rurl_url_key`, with the names of `url`.
#'   `NA` for a URL that can't be read.
#'
#' @seealso [url_key_policy()], [url_join]. [get_clean_url()] merges more URLs,
#'   on the guess that they show the same page.
#'
#' @examples
#' u <- c(
#'   "HTTP://Example.com:80/a", "http://example.com/a#top",
#'   "http://example.com/a/", "not a url", "neither is this"
#' )
#' key <- get_url_key(u)
#'
#' # One row per address. Rows that can't be read are kept.
#' u[!duplicated(key) | is.na(key)]
#'
#' # Without them.
#' u[!duplicated(key) & !is.na(key)]
#'
#' # Why there is no key.
#' attr(key, "keyability")
#'
#' # http and https as one.
#' either <- url_key_policy(scheme_equality = "http_https")
#' key <- get_url_key(c("http://example.com/", "https://example.com/"), either)
#' key[1] == key[2]
#'
#' @export
get_url_key <- function(url, policy = url_key_policy()) {
  .url_key_compute_vec(url, policy)
}
