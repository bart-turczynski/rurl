# The R adapter for the portable URL cases in spec/ (wire version 1; format in
# spec/README.md). JSON request lines in, JSON response lines out, in order.
#
# It reports what rurl observed and nothing else. It is given requests only,
# it never reparses the input to fill a field in, and a field it cannot
# observe is left out, which the verifier reports as a failure.
#
# WHERE EACH FACT IS READ:
#   outcome           the public parse_status, or an NA serialization
#   query, fragment   whether each is null, empty or nonempty comes from the
#                     parser that owned the row: the general parser's
#                     `query_kind`/`fragment_kind`, or `.parse_web_url_one()`
#                     with `observe_presence`. A nonempty value is the public
#                     column. The serializer's lexer (`.fsss_source_lex()`)
#                     reads the source again, so it is no evidence of what the
#                     parser kept, and it is not used.
#   path              the public column, left out where that is NA
#   serialized        serialize_url()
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
                            form = "normalized")
)

# An R string cannot hold U+0000, and jsonlite cuts the text there without a
# word, so the escape is looked for in the JSON text, before any parsing. An
# escaped backslash followed by "u0000" is not the escape.
.spec_has_nul <- function(line) {
  grepl("(?<!\\\\)(?:\\\\\\\\)*\\\\u0000", line, perl = TRUE)
}

# Presence as the parser that owned the row recorded it, or NULL when neither
# observable parser owned it. The routing below is Stage A's
# (`._parse_stage_a_vec()`), one row at a time.
.spec_presence <- function(url, profile) {
  bundle <- rurl:::.URL_PROFILES[[profile]]
  std <- bundle$url_standard
  opts <- rurl:::.parse_options(
    scheme_relative_handling = bundle$scheme_relative_handling,
    scheme_policy = bundle$scheme_policy,
    scheme_acceptance = bundle$scheme_acceptance,
    url_standard = std
  )
  gen <- rurl:::.general_parse_vec(
    rurl:::.general_route_input_vec(url, opts), std,
    opts$scheme_acceptance, opts$scheme_policy
  )
  if (gen$general_parsed) {
    if (!gen$ok) {
      return(NULL)
    }
    return(list(route = "general", query = gen$query_kind,
                fragment = gen$fragment_kind))
  }
  prep <- rurl:::.prepare_urls_for_parse_vec(
    url, opts$protocol_handling, opts$scheme_relative_handling, std,
    opts$scheme_policy, opts$scheme_acceptance, opts$fixup_posture
  )
  if (prep$rejected || prep$whatwg_file || prep$rfc3986_path_rootless) {
    return(NULL)
  }
  web <- rurl:::.parse_web_url_one(
    prep$url_to_parse,
    last_at_userinfo = rurl:::.is_whatwg(std),
    host_pct = rurl:::.web_host_pct_policy(std),
    pqf_bytes = rurl:::.web_pqf_policy(std),
    host_charset = rurl:::.web_host_charset_policy(std),
    host_ipv4 = rurl:::.web_host_ipv4_policy(std),
    empty_path = rurl:::.web_empty_path_policy(std),
    host_pct_octets = rurl:::.web_host_pct_octets_policy(std),
    port_range = rurl:::.web_port_range_policy(std),
    pqf_source = rurl:::.web_pqf_source_policy(std),
    ip_future = rurl:::.web_ipvfuture_policy(std),
    observe_presence = TRUE
  )
  if (is.null(web)) {
    return(NULL)
  }
  list(route = "web", query = web$query_kind, fragment = web$fragment_kind)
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
  if (row$parse_status == "error") {
    return(list(outcome = "failure"))
  }
  kinds <- .spec_presence(url, recipe$profile)
  if (is.null(kinds)) {
    return(list(outcome = "unsupported",
                note = "no parser exposes presence for this route"))
  }
  list(
    outcome = "success",
    observed = c(.spec_component(kinds$query, row$query, "query"),
                 .spec_component(kinds$fragment, row$fragment, "fragment"),
                 if (!is.na(row$path)) list(path = row$path)),
    note = paste("route:", kinds$route)
  )
}

.spec_observe_serialize <- function(url, recipe) {
  text <- rurl::serialize_url(url, standard = recipe$standard,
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
  } else if (nul) {
    list(outcome = "unrepresentable",
         note = "an R string cannot hold U+0000")
  } else if (recipe$op == "parse") {
    .spec_observe_parse(req$input$url, recipe)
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
SPEC_R_KNOWN_GAPS <- "presence.whatwg.special.nul-after-delimiter"
