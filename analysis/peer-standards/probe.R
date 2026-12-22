# One fresh Rscript --vanilla process. Inspect the 29 calls isolated by ledger.py plan.
# trace() affects this process only. No package files or shared settings change.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2, !file.exists(args[2]))
plan <- jsonlite::read_json(args[1])
pins <- plan$pins
versions <- lapply(names(pins$packages), function(x) as.character(packageVersion(x)))
names(versions) <- names(pins$packages)
lib <- curl::curl_version()
stopifnot(identical(versions, pins$packages), Sys.getlocale() == pins$locale,
          R.version.string == pins$R, R.version$platform == pins$platform,
          lib$version == pins$libcurl$version, lib$headers == pins$libcurl$headers,
          lib$host == pins$libcurl$host, lib$url_parser)
hex <- function(x) paste(as.character(charToRaw(x)), collapse = "")
bytes <- function(x) {
  if (is.list(x)) return(lapply(unclass(x), bytes))
  if (!is.character(x)) return(x)
  if (!is.null(names(x)) || !length(x)) return(lapply(as.list(x), bytes))
  stopifnot(length(x) == 1, !is.na(x))
  list(hex = hex(x), encoding = Encoding(x), valid = validUTF8(x))
}
# Inspect only the active exported curl frame during unwinding. Do not retry
# native operations or infer a parser result from the condition's text.
observe <- function(expr) {
  event <- NULL
  inspect <- function(e) {
    event <<- list(class = class(e), message = conditionMessage(e),
                   call = deparse1(conditionCall(e)))
    for (i in seq_len(sys.nframe())) {
      fun <- sys.function(i)
      frame <- sys.frame(i)
      if (identical(fun, curl:::toupper_url_encoding)) {
        event$uppercase <<- list(call = deparse1(sys.call(i)), x = bytes(frame$x))
      }
      if (identical(fun, curl::curl_parse_url)) {
        event$parse <<- list(decode = frame$decode, params = frame$params,
                             has_result = exists("result", frame, inherits = FALSE))
        if (event$parse$has_result) event$result <<- bytes(frame$result)
      }
      if (identical(fun, curl::curl_modify_url)) {
        event$modify <<- list(host = bytes(frame$host),
                              has_out = exists("out", frame, inherits = FALSE))
      }
    }
  }
  tryCatch(withCallingHandlers(list(value = force(expr)), error = inspect),
           error = function(e) {
             stopifnot(!is.null(event), identical(conditionMessage(e), event$message))
             list(error = event)
           })
}
parse_peer <- function(peer, input) switch(peer,
  curl = curl::curl_parse_url(input),
  curl_encoded = curl::curl_parse_url(input, decode = FALSE, params = FALSE),
  httr2 = httr2::url_parse(input), stop("unknown peer"))
run <- function(item) {
  record <- observe(parse_peer(item$peer, item$input))
  p <- record$value
  if (!is.null(p)) {
    record$value <- bytes(p)
    record$class <- class(p)
    if (item$peer == "httr2" && item$field != "status") {
      record$build <- observe(httr2::url_build(p))
      if (item$field == "serialization") {
        control <- p
        control$hostname <- "control.example"
        record$changed_host_only <- observe(httr2::url_build(control))
      }
    }
  }
  c(item, record)
}
controls <- list()
for (peer in c("curl", "curl_encoded", "httr2")) {
  for (input in c("https://[x]/", "https://example.com%C2%A0/")) {
    controls <- append(controls, list(list(input = input, peer = peer, field = "status")))
  }
}
for (peer in c("curl", "httr2")) {
  controls <- append(controls, list(list(input = "http://example.org/test?a#%ef",
                                         peer = peer, field = "fragment")))
}
tasks <- c(plan$tasks, controls)
baseline <- lapply(tasks, run)
# Trace only the fragment cases in this disposable process. The tracer reads
# the argument before curl_unescape. Require identical untraced observations.
fragments <- which(vapply(tasks, function(t) t$field == "fragment", logical(1)))
ns <- asNamespace("curl")
read_fragment <- function(i) {
  captured <<- list()
  check <- run(tasks[[i]])
  stopifnot(identical(check, baseline[[i]]), length(captured) == 1)
  c(tasks[[i]], captured[[1]])
}
invisible(trace("normalize_field", where = ns, print = FALSE, tracer = quote({
  if (identical(substitute(x), quote(result$fragment))) {
    captured <<- append(captured, list(list(before = bytes(x), decode = decode)))
  }
})))
traced <- tryCatch(lapply(fragments, read_fragment),
                   finally = untrace("normalize_field", where = ns))
jsonlite::write_json(list(pins = pins, libcurl = lib,
                          records = baseline, fragment_trace = traced),
                     args[2], auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE)
cat("PASS", length(plan$tasks), "peer calls,", length(controls),
    "controls,", length(traced), "matched fragment traces\n")
