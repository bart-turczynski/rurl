# LF records with typed hex cells. No package outside the private library and base R.
lib <- normalizePath(commandArgs(TRUE)[1], mustWork = TRUE)
.libPaths(lib, include.site = FALSE)
stopifnot(identical(.libPaths(), c(lib, normalizePath(.Library))), l10n_info()[["UTF-8"]])
for (p in c("Rcpp", "triebeard", "urlparse", "adaR", "urltools", "XML", "nanonext")) {
  ns <- loadNamespace(p)
  stopifnot(getNamespaceInfo(ns, "path") == file.path(lib, p),
            getLoadedDLLs()[[p]][["path"]] == file.path(lib, p, "libs", paste0(p, ".so")))
  cat(p, as.character(getNamespaceVersion(p)), "\n", sep = "\t")
}
cat(R.version.string, R.version$platform, Sys.getlocale(), Sys.info()[["release"]],
    paste(unlist(XML::libxmlVersion()), collapse = "."), nanonext::nng_version(),
    "\n", sep = "\t")

peers <- list(urlparse = urlparse::url_parse, urlparse_v2 = urlparse::url_parse_v2,
              adaR = function(x) adaR::ada_url_parse(x, decode = FALSE),
              urltools = urltools::url_parse, XML = XML::parseURI,
              nanonext = nanonext::parse_url)
cell <- function(x) {
  stopifnot(length(x) == 1L, is.character(x) || is.integer(x))
  if (is.na(x)) return("N")
  if (is.integer(x)) return(paste0("I", x))
  paste0("S", paste(as.character(charToRaw(x)), collapse = ""))
}
observe <- function(p, x) {
  warnings <- character()
  f <- peers[[p]]
  result <- withCallingHandlers(
    tryCatch(f(x), error = identity),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  out <- c(p, cell(x), length(warnings), vapply(warnings, cell, ""))
  if (inherits(result, "error")) return(c(out, "error", cell(conditionMessage(result))))
  if (is.data.frame(result)) stopifnot(nrow(result) == 1L)
  result <- as.list(unclass(result))
  out <- c(out, "ok")
  for (k in names(result)) {
    v <- result[[k]]
    if (k == "query" && p == "urlparse") {
      stopifnot(is.list(v), length(names(v)) == length(v))
      out <- c(out, k, length(v))
      for (i in seq_along(v)) out <- c(out, cell(names(v)[i]), cell(v[[i]]))
    } else {
      out <- c(out, k, cell(v))
    }
  }
  out
}
for (line in readLines(file("stdin"))) {
  pos <- seq_len(nchar(line) %/% 2L) * 2L
  x <- if (length(pos)) rawToChar(as.raw(strtoi(substring(line, pos - 1L, pos), 16L))) else ""
  Encoding(x) <- "UTF-8"
  for (p in names(peers)) cat(paste(observe(p, x), collapse = "\t"), "\n", sep = "")
}
