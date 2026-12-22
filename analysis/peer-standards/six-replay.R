# Independent scalar calls against the private package library from #25.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
invisible(loadNamespace("jsonlite"))
.libPaths(c(normalizePath(args[1]), .Library), include.site = FALSE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))))
open_archive <- function(name) xzfile(file.path(here, name), "rt", encoding = "UTF-8")
read_record <- function(con) jsonlite::fromJSON(readLines(con, n = 1L), simplifyVector = FALSE)
parent <- open_archive("evidence.jsonl.xz")
cases <- read_record(parent)$cases
close(parent)
delta <- open_archive("six.jsonl.xz")
pins <- read_record(delta)$pins
stopifnot(identical(pins$runtime[1:3], list(R.version.string, R.version$platform, Sys.getlocale())))
for (pkg in names(pins$packages)) {
  stopifnot(identical(packageDescription(pkg, lib.loc = args[1], fields = "Version"),
                      pins$packages[[pkg]]$version))
}
calls <- list(urlparse = urlparse::url_parse, urlparse_v2 = urlparse::url_parse_v2,
              adaR = function(x) adaR::ada_url_parse(x, decode = FALSE),
              urltools = urltools::url_parse, XML = XML::parseURI, nanonext = nanonext::parse_url)
scalar <- function(x) {
  stopifnot(length(x) == 1L)
  if (is.na(x)) return(list(missing = "NA"))
  if (is.character(x) && !validUTF8(x)) {
    return(list(bytes = paste(as.character(charToRaw(x)), collapse = "")))
  }
  unname(x)
}
replay <- function(name, value, obs) {
  result <- tryCatch(calls[[name]](value), error = identity)
  if (inherits(result, "error")) {
    stopifnot(identical(conditionMessage(result), obs$error))
    return(invisible(NULL))
  }
  raw <- as.list(result)
  stopifnot(setequal(names(raw), names(obs$raw)))
  for (field in names(raw)) {
    x <- raw[[field]]
    actual <- if (name == "urlparse" && field == "query") {
      lapply(seq_along(x), function(i) list(names(x)[i], scalar(x[[i]])))
    } else scalar(x)
    if (!identical(actual, obs$raw[[field]])) stop(name, " ", field, " ", encodeString(value))
  }
}
options(warn = 2)
for (case in cases) {
  row <- read_record(delta)
  stopifnot(identical(case$id, row$id), setequal(names(calls), names(row$observations)))
  for (name in names(calls)) replay(name, case$input, row$observations[[name]])
}
stopifnot(length(readLines(delta, n = 1L)) == 0L)
close(delta)
x <- "https://u:p@EXAMPLE.com:81/a%2Fb?qux#x"
for (parse in calls[c("urlparse", "urlparse_v2")]) {
  y <- parse(x)
  stopifnot(y$path == "/a/b", y$raw_path == "/a%2Fb", y$raw_query == "qux=")
}
stopifnot(calls$urlparse_v2(x)$href == x, calls$adaR(x)$hostname == "example.com",
          calls$adaR(x)$pathname == "/a%2Fb", calls$urltools(x)$path == "a%2Fb",
          calls$XML(x)$user == "u:p", calls$nanonext(x)[["userinfo"]] == "u:p")
cat("Replayed", length(cases) * length(calls), "raw outcomes and mapping controls\n")
