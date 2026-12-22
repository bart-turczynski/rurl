# Rebuild from the portable metadata alone. Never resolve a URL or load a peer.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L)
out <- args[[1]]
if (!dir.exists(out)) dir.create(out, recursive = TRUE)
script <- grep("^--file=", commandArgs(FALSE), value = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", script)))
read_input <- function(file) {
  read.delim(file.path(here, file), quote = "", colClasses = "character",
             na.strings = NULL, fileEncoding = "UTF-8")
}
save_table <- function(x, file) {
  write.table(x, file.path(out, file), sep = "\t", quote = FALSE, row.names = FALSE,
              fileEncoding = "UTF-8")
}
pin <- "fe512c16193359de842c1e60272fa07080d71e6278e20e148fef50b06e115534"
stopifnot(tools::sha256sum(file.path(here, "metadata.tsv.gz")) == pin)
m <- read_input("metadata.tsv.gz")
review <- read_input("curated.tsv")
sources <- read_input("sources.tsv")
urls <- setNames(sources$url, sources$file)
stopifnot(!anyDuplicated(sources$file), all(nchar(sources$sha256) == 64L))
cran <- unique(m[m$source == "CRAN", ])
stopifnot(nrow(cran) == 26154L, !anyDuplicated(cran$package))
versions <- setNames(cran$version, cran$package)

# Index provenance remains part of the key. An alias or a matching development
# version alone cannot satisfy the release export check.
key <- function(x) paste(x$source, x$package, x$version, x$symbol)
expand <- function(x) {
  x <- x[x$hits != "-", ]
  s <- strsplit(x$hits, ";", fixed = TRUE)
  ans <- x[rep(seq_along(s), lengths(s)), c("source", "package", "version", "ref")]
  ans$symbol <- unlist(s, use.names = FALSE)
  ans
}
validate <- function(x, hits) {
  pages <- as.character(8:43)
  if (!setequal(x$ref[x$source == "rdrr"], pages) ||
      !all(paste0("rd", pages, ".gz") %in% names(urls))) stop("missing index page")
  required <- review$source != "internal"
  if (!all(key(review[required, ]) %in% key(hits))) stop("missing indexed seed")
  prior <- hits[hits$source == "archive" & hits$parse_hit, ]
  stopifnot(setequal(paste(prior$version, prior$symbol),
                     c("0.1.0 url_parse", "0.2.0 url_parse", "0.2.0 url_parse_v2")),
            !anyDuplicated(key(review)))
}
hits <- expand(m)
name <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", hits$symbol)
hits$parse_hit <- grepl("parse", gsub("[._ -]", "", name))
validate(m, hits)
expect_error <- function(expr, expected) {
  result <- tryCatch({
    force(expr)
    "unexpected success"
  }, error = conditionMessage)
  stopifnot(identical(result, expected))
  message("Detected: ", result)
}
expect_error(validate(m[!(m$source == "rdrr" & m$ref == "19"), ], hits),
             "missing index page")
expect_error(validate(m, hits[!(hits$source == "tag" & hits$symbol == "ada_url_parse"), ]),
             "missing indexed seed")

# Keep every observation, including overlaps across indexes. Add the source-only
# internal helper separately, without treating it as a namespace export.
internal <- review[review$source == "internal", c("source", "package", "version", "symbol")]
internal$ref <- "-"
internal$parse_hit <- FALSE
hits <- rbind(hits, internal)
hits <- hits[order(hits$package, hits$version, hits$symbol, hits$source, method = "radix"), ]
hits$cran_version <- unname(versions[hits$package])
hits$visibility <- ifelse(grepl("export$|^(tag|archive|worktree|upstream)$", hits$source),
                          "export name", "help only")
hits$visibility[hits$source == "internal"] <- "internal"
hits$evidence <- paste0("https://cran.r-project.org/package=", hits$package)
rd <- hits$source == "rdrr"
hits$evidence[rd] <- paste0("https://rdrr.io/cran/", hits$package[rd], "/man/",
                            hits$symbol[rd], ".html")
ru <- startsWith(hits$source, "ru-")
hits$evidence[ru] <- urls["metadata.gz"]
bundle <- grepl("^(base|recommended)-", hits$source)
hits$evidence[bundle] <- paste0("https://stat.ethz.ch/R-manual/R-devel/library/",
                                hits$package[bundle], "/html/00Index.html")
hits$evidence[hits$source == "upstream"] <- urls["dev-NAMESPACE"]
base <- "https://gitlab.com/bart-turczynski/rurl/-/blob/6ecc01357e881a14309970adf2574a565fc7a630/"
hits$evidence[hits$source == "worktree"] <- paste0(base, "NAMESPACE")
tags <- hits$source %in% c("archive", "tag")
hits$evidence[tags] <- paste0("https://github.com/cran/", hits$package[tags],
                              "/blob/", hits$version[tags], "/NAMESPACE")

# Absence of a URL token is a triage rule, never proof of absence of parsing.
for (field in c("engine", "claim", "interface", "fields", "errors", "offline")) {
  hits[[field]] <- "unknown"
}
hits$role <- "unclassified"
hits$decision <- "exclude"
hits$reason <- "No URL or URI token and no reviewed parsing evidence"
name <- chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", hits$symbol)
name <- gsub("[._ -]", "", name)
lead <- grepl("url|uri", name)
hits$decision[lead] <- "unverified"
hits$reason[lead] <- "Name only, insufficient evidence of an offline component record"
hits$reason[rd & lead] <- "Unversioned help slug, export and behavior unknown"
old <- hits$source %in% c("archive", "upstream")
hits$decision[old] <- "exclude"
hits$reason[old] <- "Historical or upstream namespace, use CRAN release"
hits$role[old & hits$parse_hit] <- "parser name"

# Apply only to exact evidence keys. Preserve the separate help observations.
index <- match(key(hits), key(review))
matched <- !is.na(index)
for (field in setdiff(names(review), c("source", "package", "version", "symbol"))) {
  hits[[field]][matched] <- review[[field]][index[matched]]
}
path <- hits$evidence
local <- startsWith(path, "R/")
path[local] <- paste0(base, path[local])
file <- !startsWith(path, "https://")
path[file] <- urls[path[file]]
stopifnot(!anyNA(path), !anyDuplicated(key(hits)), sum(matched) == nrow(review))
hits$evidence <- path
save_table(hits, "catalog.tsv")
peers <- hits[hits$decision %in% c("scalar", "vector", "wrapper"), ]
stopifnot(nrow(peers) == 10L, all(peers$version == peers$cran_version),
          all(peers$offline == "yes"), all(peers$visibility == "export name"))
# The urltools help calls this query. The native frame and historical adapter
# use parameter (src/parsing.cpp:271 and inst/bench/parser-disagreement.R:217).
stopifnot(identical(peers$fields[peers$package == "urltools"],
                    "scheme domain port path parameter fragment"))
save_table(peers, "peers.tsv")

# Installed exact-version aliases, declared exports and R-universe records are
# separate from the unversioned help proxy. A zero-name list gives no coverage.
coverage <- data.frame(package = cran$package, version = cran$version, imports = cran$ref)
for (src in c("rdrr", "ru-export", "ru-topic", "local-export", "local-alias", "tag")) {
  part <- m[m$source == src & as.integer(m$count) > 0L, ]
  coverage[[src]] <- coverage$package %in% part$package
}
recommended <- m[m$source == "recommended-alias", ]
coverage$bundled_match <- coverage$package %in%
  recommended$package[recommended$version == versions[recommended$package]]
universe <- m[m$source == "ru-export", ]
coverage$ru_version <- universe$version[match(coverage$package, universe$package)]
coverage$unindexed <- rowSums(coverage[4:10]) == 0L
save_table(coverage, "coverage.tsv")
save_table(coverage[coverage$unindexed, ], "unindexed.tsv")
totals <- c(cran = nrow(coverage), colSums(coverage[4:10]),
            unindexed = sum(coverage$unindexed),
            ru_version_match = sum(coverage$version == coverage$ru_version, na.rm = TRUE),
            imports_peer = sum(coverage$imports != "-"),
            bundled = sum(m$source %in% c("base-alias", "recommended-alias")),
            observations = nrow(hits), parse_hits = sum(hits$parse_hit),
            curated = sum(matched), peers = nrow(peers))
save_table(data.frame(metric = names(totals), count = unname(totals)), "totals.tsv")
print(totals)
