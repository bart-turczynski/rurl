# The R adapter for the portable URL cases in spec/ (wire version 1; format in
# spec/README.md). JSON request lines in, JSON response lines out, in order.
#
# It reports what rurl observed and nothing else. It is given requests only,
# it never reparses the input to fill a field in, and a field it cannot
# observe is left out, which the verifier reports as a failure.
#
# WHERE EACH FACT IS READ:
#   outcome           the public parse_status, or an NA serialization
#   query, fragment   whether each is null, empty or nonempty is what the
#                     parser that owned the row recorded in Stage A's
#                     `parse_state`. A nonempty value is the public column.
#   path              the public column, left out where that is NA
#   userinfo, host, port   the RFC record's source spellings
#   serialized        serialize_url()
#   resolved          resolve_url()
#
# Lives with the tests so that a built package's own suite can run it;
# tools/spec-adapter.R is the same adapter as a command.

.SPEC_WIRE <- 1L

# The exact R recipe for each profile (design/posture-card.md).
.SPEC_RECIPES <- list(
  whatwg.parse = list(op = "parse", profile = "whatwg"),
  whatwg.serialize = list(op = "serialize", standard = "whatwg",
                          form = "source"),
  rfc3986.syntax = list(op = "parse", profile = "rfc-syntax"),
  rfc3986.source = list(op = "serialize", standard = "rfc3986",
                        form = "source"),
  rfc3986.normalized = list(op = "serialize", standard = "rfc3986",
                            form = "normalized"),
  rfc3986.resolve = list(op = "resolve", standard = "rfc3986")
)

# An R string cannot hold U+0000, and jsonlite cuts the text there without a
# word, so the escape is looked for in the JSON text, before any parsing. An
# escaped backslash followed by "u0000" is not the escape.
.spec_has_nul <- function(line) {
  grepl("(?<!\\\\)(?:\\\\\\\\)*\\\\u0000", line, perl = TRUE)
}

# Presence as the parser that owned the row recorded it, or NULL for a row
# with no recorded state.
.spec_presence <- function(url, profile) {
  bundle <- rurl:::.URL_PROFILES[[profile]]
  opts <- rurl:::.parse_options(
    scheme_relative_handling = bundle$scheme_relative_handling,
    scheme_policy = bundle$scheme_policy,
    scheme_acceptance = bundle$scheme_acceptance,
    url_standard = bundle$url_standard
  )
  row <- rurl:::._parse_stage_a_vec(url, opts)
  if (is.na(row$parse_state)) {
    return(NULL)
  }
  state <- rurl:::.unpack_parse_state(row$parse_state, row$raw_port)
  list(route = if (state$general_routed) "general" else "web",
       query = state$query_kind, fragment = state$fragment_kind)
}

# One component as a one-element list: list(NULL) is JSON null, and an empty
# list leaves the field out. A disagreement between the parser and the public
# column stops the adapter: neither side is then an observation.
.spec_component <- function(kind, column, field) {
  if ((kind == "present") == is.na(column)) {
    stop("the parser and the public column disagree on ", field, call. = FALSE)
  }
  out <- list(switch(kind, absent = NULL, empty = "", present = column))
  names(out) <- field
  out
}

.spec_observe_parse <- function(url, recipe) {
  row <- rurl::safe_parse_urls(url, profile = recipe$profile)
  syntax <- recipe$profile == "rfc-syntax"
  if (row$parse_status == "error") {
    # #161: only an integer overflow is a representation gap.
    if (syntax && identical(
      rurl::get_url_diagnostics(url, url_standard = "rfc3986"),
      "port-out-of-integer-range"
    )) {
      return(list(outcome = "unsupported", note = "port-out-of-integer-range"))
    }
    return(list(outcome = "failure"))
  }
  kinds <- .spec_presence(url, recipe$profile)
  if (is.null(kinds)) {
    return(list(outcome = "unsupported",
                note = "no parser recorded presence for this row"))
  }
  if (syntax) {
    # This record keeps "" distinct from NA, even for an empty host.
    rec <- rurl:::.fsss_record_vec(url, "rfc3986")
  }
  list(
    outcome = "success",
    observed = c(.spec_component(kinds$query, row$query, "query"),
                 .spec_component(kinds$fragment, row$fragment, "fragment"),
                 if (!is.na(row$path)) list(path = row$path),
                 if (syntax) list(userinfo = rec$userinfo, host = rec$host,
                                  port = rec$source_port)),
    note = paste("route:", kinds$route)
  )
}

.spec_observe_serialize <- function(url, recipe) {
  text <- rurl::serialize_url(url, url_standard = recipe$standard,
                              form = recipe$form)
  if (is.na(text)) {
    return(list(outcome = "failure"))
  }
  list(outcome = "success", observed = list(serialized = text))
}

.spec_answer <- function(line) {
  nul <- .spec_has_nul(line)
  req <- jsonlite::fromJSON(line, simplifyVector = FALSE)
  if (!identical(as.integer(req$wire), .SPEC_WIRE)) {
    stop("this adapter speaks wire version ", .SPEC_WIRE, call. = FALSE)
  }
  recipe <- .SPEC_RECIPES[[req$profile]]
  body <- if (is.null(recipe)) {
    list(outcome = "unsupported", note = "unknown profile")
  } else if ((recipe$op == "resolve") != ("base" %in% names(req$input))) {
    stop("input.base must accompany resolve only", call. = FALSE)
  } else if (nul) {
    list(outcome = "unrepresentable",
         note = "an R string cannot hold U+0000")
  } else if (recipe$op == "parse") {
    .spec_observe_parse(req$input$url, recipe)
  } else if (recipe$op == "resolve") {
    if (!is.character(req$input$base) || length(req$input$base) != 1L) {
      stop("input.base must be a string", call. = FALSE)
    }
    text <- rurl::resolve_url(req$input$url, req$input$base,
                              url_standard = recipe$standard)
    if (is.na(text)) {
      list(outcome = "failure")
    } else {
      list(outcome = "success", observed = list(resolved = text))
    }
  } else {
    .spec_observe_serialize(req$input$url, recipe)
  }
  as.character(jsonlite::toJSON(
    c(list(wire = .SPEC_WIRE, id = req$id), body),
    auto_unbox = TRUE, null = "null", na = "null"
  ))
}

spec_r_adapter <- function(lines) {
  vapply(lines, .spec_answer, character(1), USE.NAMES = FALSE)
}

# The cases this adapter cannot answer, by ID. Each is reported as a gap and
# never as a pass; one that starts to answer fails until it leaves this list.
SPEC_R_KNOWN_GAPS <- c("parse-port-005",
                       "presence.whatwg.special.nul-after-delimiter")
