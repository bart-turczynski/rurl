# Invoked in a clean session by compare.py. Only JSON lines go to stdout.
args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(args[1], mustWork = TRUE)
stopifnot(l10n_info()[["UTF-8"]], !"rurl" %in% loadedNamespaces())
pkgload::load_all(root, export_all = FALSE, helpers = FALSE, compile = FALSE)
loaded <- normalizePath(getNamespaceInfo(asNamespace("rurl"), "path"))
stopifnot(identical(loaded, root), pkgload::is_dev_package("rurl"))

emit <- function(x) {
  cat(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", null = "null"), "\n")
}

packages <- c("rurl", "punycoder", "pslr", "raddr", "stringi", "jsonlite",
              "pkgload", "httr", "httr2", "curl", "urlparse", "adaR", "urltools",
              "xml2", "XML", "nanonext")
versions <- function(p) {
  if (!length(find.package(p, quiet = TRUE))) return(NULL)
  as.character(getNamespaceVersion(p))
}
profiles <- list(
  default = list(),
  whatwg = list(profile = "whatwg"),
  syntax = list(profile = "rfc-syntax"),
  normalized = list(url_standard = "rfc3986", scheme_policy = "require",
                    scheme_acceptance = "general")
)
forms <- list(
  default = list(),
  whatwg = list(standard = "whatwg"),
  syntax = list(standard = "rfc3986", form = "source"),
  normalized = list(standard = "rfc3986", form = "normalized")
)
libxml2 <- as.character(xml2:::libxml2_version())
emit(list(
  libxml2 = libxml2, xml2_dll = getLoadedDLLs()[["xml2"]][["path"]],
  loaded = loaded, R = R.version.string, platform = R.version$platform,
  locale = Sys.getlocale(), packages = lapply(setNames(packages, packages), versions),
  libcurl = curl::curl_version(), native = as.list(extSoftVersion()),
  stringi = stringi::stri_info()[c("ICU.version", "Unicode.version")],
  punycoder = punycoder::normalization_profile_info(FALSE, FALSE, FALSE),
  cap_label_length = "cap_label_length" %in% names(formals(punycoder::host_normalize)),
  parse = profiles, serialize = forms
))
if (length(args) == 1L) quit("no")
fault <- identical(args[2], "--fault")
cases <- if (identical(args[2], "--xml-fault")) {
  data.frame(id = as.character(1:4),
             input = c("http://a:0/", "http://[x", "", "http://u:p@c:81/a%2Fb"))
} else if (fault) {
  data.frame(id = as.character(1:3), input = c("http://a/", "http://b/", "http://c/"))
} else {
  jsonlite::read_json(args[2], simplifyVector = TRUE)
}
urls <- cases$input

# Never let JSON serialization silently replace undecodable octets.
scalar <- function(x) {
  if (is.null(x)) return(NULL)
  stopifnot(length(x) == 1L, is.atomic(x))
  if (is.na(x)) return(list(missing = "NA"))
  if (is.character(x) && !validUTF8(x)) {
    return(list(bytes = paste(as.character(charToRaw(x)), collapse = "")))
  }
  unname(x)
}

# Preserve duplicate names, ordering, empty lists and unnamed entries.
pairs <- function(x) {
  if (is.null(x)) return(NULL)
  lapply(seq_along(x), function(i) {
    list(key = scalar(names(x)[i]), value = scalar(x[[i]]))
  })
}
condition <- function(e) list(kind = class(e)[1], text = conditionMessage(e))
capture <- function(fn) {
  notes <- list()
  record <- function(e) {
    notes[[length(notes) + 1L]] <<- condition(e)
    if (inherits(e, "warning")) invokeRestart("muffleWarning")
    invokeRestart("muffleMessage")
  }
  value <- withCallingHandlers(fn(), warning = record, message = record)
  if (length(notes)) value$notes <- notes
  value
}
emit_row <- function(i, parser, fn) {
  result <- tryCatch(capture(fn), error = function(e) {
    list(status = "adapter_failure", error = condition(e))
  })
  emit(c(list(id = cases$id[i], input = urls[i], parser = parser), result))
}

# Each vector call must retain the full ordered input. Isolate a failing
# batch by splitting, so diagnostics still contain its neighboring rows.
run_rurl <- function(p, idx, batch_error = NULL, notes = list()) {
  record <- function(w) {
    # A vector warning belongs to the entire batch, not any particular URL.
    notes[[length(notes) + 1L]] <<- c(condition(w), list(rows = range(idx)))
    invokeRestart("muffleWarning")
  }
  batch <- tryCatch(withCallingHandlers({
    if (fault && length(idx) == 3L) warning("deliberate vector warning")
    if (fault && identical(idx, 1L)) warning("deliberate singleton warning")
    if (fault && 2L %in% idx) stop("deliberate row failure")
    d <- do.call(rurl::safe_parse_urls, c(list(urls[idx]), profiles[[p]]))
    s <- do.call(rurl::serialize_url, c(list(urls[idx]), forms[[p]]))
    stopifnot(identical(d$original_url, urls[idx]), length(s) == length(idx))
    d$serialization <- s
    d
  }, warning = record), error = identity)
  if (inherits(batch, "condition") && length(idx) > 1L) {
    k <- seq_len(length(idx) %/% 2L)
    # Keep vector-only errors visible even if both halves subsequently work.
    if (inherits(batch, "error")) batch_error <- condition(batch)
    run_rurl(p, idx[k], batch_error, notes)
    run_rurl(p, idx[-k], batch_error, notes)
    return(invisible(NULL))
  }
  fields <- c("scheme", "host", "user", "password", "port", "path", "query",
              "fragment", "serialization")
  for (j in seq_along(idx)) {
    emit_row(idx[j], p, function() {
      if (inherits(batch, "condition")) {
        return(list(status = "adapter_failure", error = condition(batch),
                    batch_notes = notes))
      }
      state <- batch$parse_status[j]
      row <- list(status = if (state == "error") "reject" else "ok",
                  parse_status = state, raw = lapply(batch[j, fields], scalar))
      row$batch_error <- batch_error
      if (length(notes)) row$batch_notes <- notes
      row
    })
  }
}
# xml2 1.6.0 skips all writes on a NULL xmlParseURI result. R initializes
# character slots to blanks, but the integer port slot can contain garbage.
# Force the lazy port argument only after a nonblank string proves a write.
xml_record <- function(text, port) {
  stopifnot(all(vapply(text, function(x) is.character(x) && length(x) == 1L &&
                         !is.na(x), logical(1))))
  if (!any(vapply(text, nzchar, logical(1)))) {
    return(list(status = "indeterminate", reason = "no_nonempty_text"))
  }
  stopifnot(is.integer(port), length(port) == 1L)
  list(status = "ok", raw = lapply(c(text, list(port = port)), scalar))
}
observe_xml <- function(u) {
  d <- xml2::url_parse(u)
  fields <- c("scheme", "server", "user", "path", "query", "fragment")
  stopifnot(is.data.frame(d), nrow(d) == 1L,
            setequal(names(d), c(fields, "port")), length(d) == 7L)
  text <- lapply(setNames(fields, fields), function(k) d[[k]])
  xml_record(text, d[["port"]])
}
if (identical(args[2], "--xml-fault")) {
  stopifnot(xml_record(list(""), stop("unsafe port read"))$status == "indeterminate")
  for (i in seq_along(urls)) emit_row(i, "xml2", function() observe_xml(urls[i]))
  quit("no")
}
if (fault) {
  run_rurl("default", seq_along(urls))
  quit("no")
}
for (p in names(profiles)) run_rurl(p, seq_along(urls))

parsers <- list(httr = httr::parse_url, httr2 = httr2::url_parse,
                curl = curl::curl_parse_url,
                curl_encoded = function(x) {
                  curl::curl_parse_url(x, decode = FALSE, params = FALSE)
                })
builders <- list(httr = httr::build_url, httr2 = httr2::url_build)
observe <- function(p, u) {
  parsed <- tryCatch(parsers[[p]](u), error = identity)
  if (inherits(parsed, "error")) {
    if (p != "httr" && startsWith(conditionMessage(parsed), "Failed to parse URL:")) {
      return(list(status = "reject", error = condition(parsed)))
    }
    # libcurl returns to curl's toupper_url_encoding() with undecodable
    # host bytes for %80 and %A0. Its gsub raises before the API returns.
    if (p != "httr" && identical(conditionMessage(parsed), "input string 1 is invalid UTF-8") &&
        identical(conditionCall(parsed)[[1]], quote(gsub))) {
      return(list(status = "peer_error", error = condition(parsed)))
    }
    stop(parsed)
  }
  stopifnot(is.list(parsed), "path" %in% names(parsed))
  raw <- unclass(parsed)
  key <- if (p == "curl") "params" else "query"
  if (p != "curl_encoded") raw[key] <- list(pairs(raw[[key]]))
  for (field in names(raw)) {
    if (p == "curl_encoded" || field != key) raw[field] <- list(scalar(raw[[field]]))
  }
  if (p %in% names(builders)) {
    built <- tryCatch(builders[[p]](parsed), error = identity)
    raw$serialization <- if (inherits(built, "error")) {
      list(build_error = condition(built))
    } else {
      scalar(built)
    }
  }
  list(status = "ok", raw = raw)
}
for (p in names(parsers)) {
  for (i in seq_along(urls)) emit_row(i, p, function() observe(p, urls[i]))
}
for (i in seq_along(urls)) emit_row(i, "xml2", function() observe_xml(urls[i]))
