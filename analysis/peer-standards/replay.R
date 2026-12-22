# Rscript --vanilla replay.R <checkout> <scratch-output>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, !file.exists(args[2]))
root <- normalizePath(args[1])
pkgload::load_all(root, helpers = FALSE, export_all = FALSE)
stopifnot(identical(normalizePath(getNamespaceInfo("rurl", "path")), root))
source(file.path(root, "tests/testthat/helper-rfc3986-abnf.R"))
archive <- xzfile(file.path(root, "analysis/peer-standards/evidence.jsonl.xz"), "rt")
header <- readLines(archive, n = 1L)
close(archive)
data <- jsonlite::fromJSON(header)
cases <- data$cases
bench <- data$bench
pins <- jsonlite::fromJSON(header, simplifyVector = FALSE)$pins$R
stopifnot(identical(pins$R, R.version.string), identical(pins$locale, Sys.getlocale()))
for (pkg in c("rurl", "pslr", "punycoder", "raddr", "stringi", "jsonlite")) {
  version <- as.character(getNamespaceVersion(loadNamespace(pkg)))
  stopifnot(identical(pins$packages[[pkg]], version))
}
profile <- punycoder::normalization_profile_info(FALSE, FALSE, FALSE)
active <- jsonlite::fromJSON(jsonlite::toJSON(profile, auto_unbox = TRUE),
                             simplifyVector = FALSE)
stopifnot(length(active) == 1L, setequal(names(active[[1]]), names(pins$punycoder[[1]])),
          identical(active[[1]][names(pins$punycoder[[1]])], pins$punycoder[[1]]),
          identical("cap_label_length" %in% names(formals(punycoder::host_normalize)),
                    pins$cap_label_length))
cat("IDNA", active[[1]]$backend, active[[1]]$unicode_version, active[[1]]$profile, "\n")
cat("Loaded", root, R.version.string, Sys.getlocale(), "\n")
out <- file(args[2], "wt", encoding = "UTF-8")
emit <- function(ids, urls, posture) {
  facts <- do.call(rurl::safe_parse_urls, c(list(urls), pins$parse[[posture]]))
  serial <- do.call(rurl::serialize_url, c(list(urls), pins$serialize[[posture]]))
  fields <- c("parse_status", "scheme", "host", "port", "path", "user", "password",
              "query", "fragment")
  stopifnot(nrow(facts) == length(ids), length(serial) == length(ids))
  data <- data.frame(id = ids, posture = posture, input = urls, facts[fields],
                     serialization = serial, uri = rfc3986_abnf_accepts(urls))
  data$port <- as.character(data$port)
  jsonlite::stream_out(data, out, verbose = FALSE, na = "null")
}
for (posture in names(pins$parse)) emit(cases$id, cases$input, posture)
emit(bench$id, bench$url, "whatwg")
close(out)

# Reduced host and path controls on the same calls, independent of the corpus.
x <- c("https://%61/", "https://a/", "https://%2f/", "foo://%61/",
       "file://%61/", "https://a/%61", "https://%43%7C/", "https://n.pr%2ee.gg")
print(data.frame(input = x, syntax = rurl::safe_parse_urls(x, profile = "rfc-syntax")$host,
                 source = rurl::serialize_url(x, standard = "rfc3986", form = "source"),
                 normalized = rurl::serialize_url(x, standard = "rfc3986", form = "normalized")))
