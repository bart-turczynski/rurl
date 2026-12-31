# rurl.R LIBRARY CASES OUT [FAULTS.R]: one line per set of options. An error or a warning is written down as such, and is no answer.
v <- commandArgs(TRUE)
.libPaths(c(v[1], .libPaths()))
suppressPackageStartupMessages(library(rurl, lib.loc = if (v[1] != "-") v[1]))
if (length(v) > 3) source(v[4])
urls <- jsonlite::fromJSON(file.path(v[2], "urls.json"))
Encoding(urls) <- "UTF-8"
con <- file(file.path(v[2], "sets.jsonl"), encoding = "UTF-8")
out <- file(v[3], "w", encoding = "native.enc")
for (line in readLines(con)) {
  set <- jsonlite::fromJSON(line)
  problem <- NULL
  x <- withCallingHandlers(
    tryCatch(do.call(getExportedValue("rurl", "get_clean_url"), c(list(urls[set$urls + 1L]), set$opts)), error = function(e) { problem <<- c(problem, conditionMessage(e)); NULL }),
    warning = function(w) { problem <<- c(problem, paste("warning:", conditionMessage(w))); invokeRestart("muffleWarning") }
  )
  if (!is.null(x) && (!is.character(x) || length(x) != length(set$urls))) { problem <- c(problem, "not one text per URL"); x <- NULL }
  row <- list(id = jsonlite::unbox(set$id), problem = problem, answer = x)
  writeLines(enc2utf8(as.character(jsonlite::toJSON(row, na = "null", null = "null"))), out, useBytes = TRUE)
}
close(con); close(out)
invisible(file.copy(system.file("extdata", "public_suffix_list.dat", package = "pslr"), paste0(v[3], ".psl"), overwrite = TRUE))
cat("rurl", as.character(packageVersion("rurl")), "pslr", as.character(packageVersion("pslr")), "punycoder", as.character(packageVersion("punycoder")), "\n")
