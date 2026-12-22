# Rscript --vanilla /path/to/analysis/peer-timing/run.R MODE /absolute/scratch
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
here <- dirname(normalizePath(script, mustWork = TRUE))
root <- dirname(dirname(here))
for (file in c("cases.R", "measure.R", "report.R")) source(file.path(here, file))

self_test <- function() {
  x <- cases()
  inv <- inventory(x)
  stopifnot(identical(x, cases()), !anyDuplicated(x$id),
            identical(inv$urls, c(32L, 32L, 32L, 10L, 1L, 10L, 32L, 1000L)),
            identical(inv$hosts, inv$urls),
            all(inv$total_bytes[inv$rows == 1000L] == 48500L))
  batches <- split(x, x$batch)
  d <- batches$small
  out <- d[fields]
  out$path[4] <- "/wrong"
  bad <- differences(d, out)
  stopifnot(identical(bad$id, d$id[4]))
  f <- data.frame(batch = "small", api = "curl", bad)
  stopifnot(!length(eligible(d, c("rurl", "curl"), f)),
            !("curl" %in% eligible(d, apis, f)))
  # A partially written vector must stop projection before port conversion.
  raw <- data.frame(scheme = d$scheme, server = d$host, path = d$path,
                    port = as.integer(d$port))
  stopifnot(!nrow(differences(d, project("xml2", raw))))
  raw$server[2] <- ""
  stopifnot(inherits(try(project("xml2", raw), silent = TRUE), "try-error"))
  raw$server[2] <- NA_character_
  stopifnot(inherits(try(project("xml2", raw), silent = TRUE), "try-error"))
  f$api <- "xml2"
  plan <- schedule(batches, f, 1L, FALSE)
  xml <- plan[plan$api == "xml2", ]
  stopifnot(setequal(xml$batch, c("scalar", "escaped", "unique", "repeat")),
            setequal(xml$lane, c("native_adapter", "equal")),
            all(xml$batch != "small"))
  f$api <- "rurl"
  stopifnot(!length(eligible(d, apis, f)))

  # Synthetic elapsed data exercise pairing, order and incomplete-run rejection.
  fake <- function(i) {
    plan <- schedule(batches, f, i, FALSE)
    list(pid = i, mode = c("first", "second")[i], manifest = x, failures = f,
         samples = data.frame(plan, entries = 0, gc0 = 0, gc1 = 0, gc2 = 0,
                              threshold = 0, R_bytes = 0,
                              elapsed_s = (plan$iteration + i) * ifelse(plan$api == "rurl", 1, 2)))
  }
  a <- fake(1L)
  b <- fake(2L)
  tables <- summaries(a, b)
  stopifnot(all(tables$ratios$median_ratio == 2),
            !("small" %in% tables$stats$batch),
            identical(tables, summaries(a, b)))
  b$samples <- b$samples[-1, ]
  stopifnot(inherits(try(summaries(a, b), silent = TRUE), "try-error"))
  cat("Manifest, bad path, xml2 guards, eligibility, paired ratios and missing sample checks passed.\n")
}

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, startsWith(args[2], "/"), dir.exists(args[2]))
mode <- args[1]
if (mode == "report") {
  report(args[2])
} else {
  self_test()
  run_study(mode, file.path(args[2], mode), root)
}
