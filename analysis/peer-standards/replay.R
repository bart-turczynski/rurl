# Rscript --vanilla replay.R <checkout> <scratch-output>
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L || (length(args) == 3L && args[3] == "3081a39"),
          !file.exists(args[2]))
root <- normalizePath(args[1])
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
archive <- xzfile(file.path(dirname(normalizePath(script)), "evidence.jsonl.xz"), "rt")
header <- readLines(archive, n = 1L)
data <- jsonlite::fromJSON(header)
sha <- function(path) digest::digest(file = path, algo = "sha256")
# Reconstruct the comparison's package digest (sorted Python JSON object).
files <- c("DESCRIPTION", "NAMESPACE",
           file.path("R", list.files(file.path(root, "R"), pattern = "[.][Rr]$")))
files <- sort(files, method = "radix")
entries <- sprintf('"%s": "%s"', files, vapply(file.path(root, files), sha, ""))
payload <- paste0("{", paste(entries, collapse = ", "), "}")
package_pin <- if (length(args) == 3L) {
  "dea0908688839f97f8d10b79a593500daeb521b8c0f304a8ab84976dec53051f"
} else data$pins$package
stopifnot(identical(digest::digest(payload, algo = "sha256", serialize = FALSE),
                    package_pin))
pkgload::load_all(root, helpers = FALSE, export_all = FALSE, compile = FALSE)
stopifnot(identical(normalizePath(getNamespaceInfo("rurl", "path")), root))
source(file.path(root, "tests/testthat/helper-rfc3986-abnf.R"))
cases <- data$cases
bench <- data$bench
pins <- jsonlite::fromJSON(header, simplifyVector = FALSE)$pins$R
stopifnot(identical(pins$R, R.version.string), identical(pins$locale, Sys.getlocale()))
for (pkg in c("rurl", "pslr", "punycoder", "raddr", "stringi", "jsonlite", "pkgload", "xml2")) {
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
stopifnot(identical(as.character(xml2:::libxml2_version()), pins$libxml2),
          identical(sha(getLoadedDLLs()[["xml2"]][["path"]]), pins$xml2_sha256))

# Only text is initialized on every xml2 path. A blank record cannot
# establish even failure. In particular do not inspect its integer slot.
xml_record <- function(text, port) {
  stopifnot(is.character(text), !anyNA(text))
  if (!any(nchar(text, type = "bytes") > 0L)) return(NULL)
  stopifnot(is.integer(port), length(port) == 1L)
  raw <- lapply(text, function(x) {
    if (validUTF8(x)) return(x)
    list(bytes = paste(as.character(charToRaw(x)), collapse = ""))
  })
  raw$port <- if (is.na(port)) list(missing = "NA") else port
  raw
}
xml <- function(url) {
  x <- xml2::url_parse(url)
  keys <- c("scheme", "server", "user", "path", "query", "fragment")
  stopifnot(nrow(x) == 1L, setequal(names(x), c(keys, "port")))
  xml_record(vapply(x[keys], identity, ""), x[["port"]])
}
stopifnot(is.null(xml_record("", stop("unsafe port read"))),
          is.null(xml("http://[x")), is.null(xml("")),
          identical(xml("http://x/"), xml("http://x/?#")),
          identical(xml("http://x:0/")$port, list(missing = "NA")),
          xml("http://x:81/")$port == 81L,
          xml("http://u:p@x/a%2Fb")$user == "u:p",
          xml("http://u:p@x/a%2Fb")$path == "/a/b")
for (i in seq_along(cases$id)) {
  row <- jsonlite::fromJSON(readLines(archive, n = 1L), simplifyVector = FALSE)
  frozen <- row$observations$xml2
  actual <- xml(cases$input[i])
  stopifnot(identical(is.null(actual), frozen$status == "indeterminate"),
            identical(actual, frozen$raw[names(actual)]))
}
close(archive)
cat("Replayed 392 xml2 records, including blank, invalid and byte controls\n")
out <- file(args[2], "wt", encoding = "UTF-8")
emit <- function(ids, urls, posture) {
  facts <- do.call(rurl::safe_parse_urls, c(list(urls), pins$parse[[posture]]))
  serial <- do.call(rurl::serialize_url, c(list(urls), pins$serialize[[posture]]))
  fields <- c("parse_status", "scheme", "host", "port", "path", "user", "password",
              "query", "fragment")
  stopifnot(identical(facts$original_url, urls), nrow(facts) == length(ids),
            length(serial) == length(ids))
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
