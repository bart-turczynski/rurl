# Reduce already saved indexes to the portable replay input. No HTTP or package loading
# from the indexes. Only jsonlite is needed in addition to the local R installation.
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
raw <- function(name) file.path(args[1], name)
root <- args[2]
invisible(Sys.setlocale("LC_COLLATE", "C"))
manifest <- read.delim(file.path(root, "analysis", "peer-inventory", "sources.tsv"))
stopifnot(all(tools::sha256sum(raw(manifest$file)) == manifest$sha256))

# Fold ASCII case and separators, retaining substring hits including sparse and deparse.
keep <- function(x) {
  key <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
  key <- gsub("[._ -]", "", key)
  grepl("parse|split|url|uri|resolve|extract|normali[sz]e", key) |
    x %in% c("handle_find", "handle_reset", "download.file", "ada_get_host")
}

# One line per source/package. Preserve coverage even for zero hits.
record <- function(source, package, version, names, ref = "-") {
  names <- unique(as.character(names))
  found <- sort(names[keep(names)], method = "radix")
  stopifnot(!any(grepl("[;\t\r\n]", found)))
  paste(source, package, version, ref, length(names),
        if (length(found)) paste(found, collapse = ";") else "-", sep = "\t")
}

cran <- read.dcf(gzfile(raw("cran.gz")), fields = c("Package", "Version", "Imports"))
versions <- setNames(cran[, 2], cran[, 1])
peers <- c("adaR", "curl", "httr", "httr2", "nanonext", "rurl", "urlparse", "urltools", "XML", "xml2")
imports <- strsplit(ifelse(is.na(cran[, 3]), "", cran[, 3]), ",")
links <- vapply(imports, function(x) {
  hit <- intersect(peers, sub("[[:space:](].*", "", trimws(x)))
  if (length(hit)) paste(hit, collapse = ",") else "-"
}, "")
rows <- paste("CRAN", names(versions), versions, links, 0, "-", sep = "\t")

# rdrr exposes page names without versions. Retain the source page number.
page <- function(i) {
  con <- gzfile(raw(paste0("rd", i, ".gz")))
  on.exit(close(con))
  x <- readLines(con, warn = FALSE)
  stopifnot(tail(x, 1) == "</urlset>")
  prefix <- "    <loc>https://rdrr.io/cran/"
  x <- substring(x[startsWith(x, prefix)], nchar(prefix) + 1L)
  x <- grep("^[^/]+/man/[^/]+\\.html</loc>$", x, value = TRUE)
  p <- sub("/.*", "", x)
  x <- sub("\\.html</loc>$", "", sub("^[^/]+/man/", "", x))
  groups <- split(x[p %in% names(versions)], p[p %in% names(versions)])
  vapply(names(groups), function(pkg) {
    record("rdrr", pkg, "unknown", groups[[pkg]], i)
  }, "")
}
stopifnot(!length(page(7)), !length(page(44)))
rows <- c(rows, unlist(lapply(8:43, page)))

feed <- local({
  con <- gzfile(raw("metadata.gz"))
  lines <- readLines(con)
  close(con)
  lapply(lines, jsonlite::parse_json)
})
stopifnot(length(feed) < 40000)
for_package <- function(x) {
  if (!x$Package %in% names(versions) || !identical(x[["_type"]], "src")) return(NULL)
  add <- function(kind, symbols) {
    record(kind, x$Package, x$Version, symbols, x[["_commit"]]$id)
  }
  c(add("ru-export", x[["_exports"]]), add("ru-topic", unlist(x[["_help"]])))
}
rows <- c(rows, unlist(lapply(feed, for_package)))

# Base and recommended from R's own library. Supplement with exact version matches
# in the user library. Read installed help aliases and explicit namespace exports.
libraries <- function(lib, bundled) {
  p <- installed.packages(lib.loc = lib, noCache = TRUE)
  eligible <- if (bundled) p[, "Priority"] %in% c("base", "recommended") else
    p[, "Version"] == versions[rownames(p)]
  unlist(lapply(rownames(p)[which(eligible)], function(pkg) {
    file <- function(name) file.path(lib, pkg, "Meta", name)
    add <- function(kind, path, symbols) {
      record(kind, pkg, p[pkg, "Version"], symbols, tools::sha256sum(path))
    }
    rd <- file("Rd.rds")
    ns <- file("nsInfo.rds")
    origin <- if (bundled) p[pkg, "Priority"] else "local"
    c(add(paste0(origin, "-alias"), rd, unlist(readRDS(rd)$Aliases)),
      if (file.exists(ns)) add(paste0(origin, "-export"), ns, readRDS(ns)$exports))
  }))
}
rows <- c(rows, libraries(.Library, TRUE), libraries(.libPaths()[1], FALSE))

# Inspect top-level explicit exports as syntax. Never evaluate directives.
namespace <- function(source, pkg, path, version = versions[[pkg]]) {
  symbols <- unlist(lapply(parse(path, keep.source = FALSE), function(expr) {
    if (is.call(expr) && identical(expr[[1]], quote(export))) as.character(expr)[-1]
  }))
  record(source, pkg, version, symbols, tools::sha256sum(path))
}
for (pkg in c("adaR", "urlparse", "urltools", "XML", "nanonext", "rvest")) {
  rows <- c(rows, namespace("tag", pkg, raw(paste0(pkg, "-NAMESPACE"))))
}
rows <- c(rows,
          namespace("archive", "urlparse", raw("v010-NAMESPACE"), "0.1.0"),
          namespace("archive", "urlparse", raw("v020-NAMESPACE"), "0.2.0"),
          namespace("upstream", "urlparse", raw("dev-NAMESPACE"),
                    read.dcf(raw("dev-DESCRIPTION"))[1, "Version"]),
          namespace("worktree", "rurl", file.path(root, "NAMESPACE"),
                    read.dcf(file.path(root, "DESCRIPTION"))[1, "Version"]))

out <- gzfile(raw("metadata.tsv.gz"), "wb")
writeLines(c("source\tpackage\tversion\tref\tcount\thits", sort(rows, method = "radix")), out)
close(out)
