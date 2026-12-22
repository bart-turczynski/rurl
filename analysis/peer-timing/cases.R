seed <- 221227L
fields <- c("status", "scheme", "host", "port", "path")

# Assemble the inputs from independent components. No parser builds its own key.
cases <- function() {
  set.seed(seed, kind = "Mersenne-Twister", sample.kind = "Rejection")
  batch <- function(name, i, kind = "ascii") {
    n <- length(i)
    host <- sprintf("h%04d.example.com", i)
    path <- sprintf("/items/%04d", i)
    raw_host <- host
    raw_path <- path
    if (kind == "escaped") {
      path <- raw_path <- paste0("/", strrep("abc%2F", 80), path)
    }
    if (kind == "unicode") {
      raw_host <- paste0("h", i, ".b\u00fccher.de")
      host <- paste0("h", i, ".xn--bcher-kva.de")
      raw_path <- paste0(path, "/caf\u00e9")
      path <- paste0(path, "/caf%C3%A9")
    }
    port <- ifelse(i %% 2L == 1L, "8080", NA_character_)
    suffix <- ifelse(is.na(port), "", paste0(":", port))
    bad <- kind == "malformed"
    if (bad) suffix <- ":70000"
    tail <- if (kind == "unicode_query") "?q=caf\u00e9#top" else "?q=a+b#top"
    url <- paste0("https://", raw_host, suffix, raw_path, tail)
    x <- data.frame(id = sprintf("pt-%s-%04d", name, seq_len(n)),
                    batch = name, kind, url, bytes = nchar(url, "bytes"), raw_host,
                    status = "ok", scheme = "https", host, port, path)
    if (bad) {
      x$status <- "reject"
      x[fields[-1]] <- NA_character_
    }
    x
  }
  rbind(batch("scalar", 1L), batch("small", c(1:10, 4L)),
        batch("unique", sample.int(1000L)),
        batch("repeat", sample(rep(1:10, 100L))),
        batch("escaped", 1:32, "escaped"),
        batch("unicode", 1:32, "unicode"),
        batch("query", 1:32, "unicode_query"),
        batch("invalid", 1:32, "malformed"))
}

inventory <- function(x) {
  do.call(rbind, lapply(split(x, x$batch), function(d) {
    data.frame(batch = d$batch[1], kind = d$kind[1], rows = nrow(d),
               urls = length(unique(d$url)), hosts = length(unique(d$raw_host)),
               min_bytes = min(d$bytes), median_bytes = median(d$bytes),
               max_bytes = max(d$bytes), total_bytes = sum(d$bytes))
  }))
}

# Raw API lanes are descriptive only. curl and httr2 share libcurl.
parse_raw <- function(api, urls) {
  if (api == "rurl") return(rurl::safe_parse_urls(urls, profile = "whatwg"))
  if (api == "xml2") return(xml2::url_parse(urls))
  parse_one <- switch(api, httr = httr::parse_url, httr2 = httr2::url_parse,
                      curl = function(s) curl::curl_parse_url(s, decode = FALSE, params = FALSE),
                      stop("unknown API"))
  one <- function(s) {
    tryCatch(parse_one(s), error = function(e) {
      if (api %in% c("curl", "httr2") && identical(conditionMessage(e),
          "Failed to parse URL: Port number was not a decimal number between 0 and 65535")) {
        return(NULL)
      }
      stop(e)
    })
  }
  if (length(urls) == 1L) list(one(urls)) else lapply(urls, one)
}

project <- function(api, raw) {
  if (api == "xml2") {
    # xmlParseURI failure leaves unwritten fields. Require positive evidence
    # on every absolute HTTPS row before touching the integer port vector.
    stopifnot(is.data.frame(raw), nrow(raw) > 0L)
    for (field in c("scheme", "server", "path")) {
      value <- raw[[field]]
      stopifnot(is.character(value), length(value) == nrow(raw),
                !anyNA(value), all(nzchar(value)))
    }
    stopifnot(is.integer(raw[["port"]]), length(raw[["port"]]) == nrow(raw))
    return(data.frame(status = "ok", scheme = raw$scheme, host = raw$server,
                      port = as.character(raw$port), path = raw$path))
  }
  if (api == "rurl") {
    status <- raw$parse_status
    status[status == "error"] <- "reject"
    return(data.frame(status, scheme = raw$scheme, host = raw$host,
                      port = as.character(raw$port), path = raw$path))
  }
  column <- function(key) {
    vapply(raw, function(row) {
      v <- row[[key]]
      if (is.null(v)) NA_character_ else as.character(v)
    }, character(1), USE.NAMES = FALSE)
  }
  path <- column("path")
  # All inputs have an authority and exactly one initial path slash.
  if (api == "httr") path[!is.na(path)] <- paste0("/", path[!is.na(path)])
  data.frame(status = ifelse(vapply(raw, is.null, logical(1)), "reject", "ok"),
             scheme = column("scheme"),
             host = column(if (api == "curl") "host" else "hostname"),
             port = column("port"), path)
}

# Touch each element, including deferred string conversions, in the timed task.
equal_task <- function(api, urls) {
  out <- project(api, parse_raw(api, urls))
  out[] <- lapply(out, function(x) vapply(x, identity, "", USE.NAMES = FALSE))
  out
}

differences <- function(d, out) {
  stopifnot(identical(names(out), fields), nrow(out) == nrow(d),
            all(vapply(out, is.character, logical(1))))
  do.call(rbind, lapply(fields, function(key) {
    a <- d[[key]]
    b <- out[[key]]
    bad <- which(xor(is.na(a), is.na(b)) | a != b)
    data.frame(id = d$id[bad], field = rep(key, length(bad)),
               expected = a[bad], observed = b[bad])
  }))
}

# Only ask xml2 to parse generated ASCII successes. In particular a returned
# frame for raw Unicode or a malformed URL would not prove acceptance.
candidates <- function(d, apis) {
  if (all(d$kind %in% c("ascii", "escaped"), d$status == "ok",
          nchar(d$url, "bytes") == nchar(d$url, "chars"))) apis else setdiff(apis, "xml2")
}

qualify <- function(batches, apis) {
  failures <- list()
  for (d in batches) for (api in candidates(d, apis)) {
    rurl::rurl_clear_caches()
    for (state in c("reset", "warm")) {
      delta <- differences(d, equal_task(api, d$url))
      if (nrow(delta)) {
        failures[[length(failures) + 1L]] <- data.frame(
          batch = d$batch[1], api, state, delta)
      }
    }
  }
  do.call(rbind, failures)
}

eligible <- function(d, apis, failures) {
  ok <- setdiff(candidates(d, apis), failures$api[failures$batch == d$batch[1]])
  if ("rurl" %in% ok && length(ok) >= 2L) ok else character()
}

dispositions <- function(batches, apis, failures) {
  do.call(rbind, lapply(batches, function(d) {
    batch <- d$batch[1]
    decision <- rep("no qualified pair", length(apis))
    decision[apis %in% eligible(d, apis, failures)] <- "qualified"
    decision[apis %in% failures$api[failures$batch == batch]] <- "component mismatch"
    decision[!apis %in% candidates(d, apis)] <- "skipped: no reliable failure signal"
    data.frame(batch, api = apis, decision)
  }))
}
