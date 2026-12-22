group_rows <- function(x, keys, fun) {
  parts <- split(x, x[keys], drop = TRUE)
  do.call(rbind, lapply(parts, function(d) cbind(d[1, keys, drop = FALSE], fun(d))))
}

summaries <- function(a, b) {
  stopifnot(a$mode == "first", b$mode == "second", a$pid != b$pid,
            identical(a$manifest, cases()), identical(a$manifest, b$manifest),
            identical(a$build, b$build), identical(a$failures, b$failures))
  batches <- split(a$manifest, a$manifest$batch)
  validate <- function(run, session) {
    plan <- schedule(batches, run$failures, session, FALSE)
    x <- run$samples
    stopifnot(identical(x[names(plan)], plan), all(is.finite(x$elapsed_s)),
              all(x$elapsed_s > 0), all(x$entries[x$state == "reset"] == 0),
              all(is.finite(x$R_bytes[x$iteration == 1L])))
  }
  validate(a, 1L)
  validate(b, 2L)
  x <- rbind(a$samples, b$samples)
  stats <- group_rows(x, c("batch", "state", "lane", "api"), function(d) {
    data.frame(samples = nrow(d), median_s = median(d$elapsed_s),
               iqr_s = IQR(d$elapsed_s), urls_s = d$n[1] / median(d$elapsed_s),
               threshold = d$threshold[1], R_bytes = median(d$R_bytes, na.rm = TRUE),
               gc0 = sum(d$gc0), gc1 = sum(d$gc1), gc2 = sum(d$gc2))
  })
  equal <- x[x$lane == "equal", ]
  keys <- c("batch", "state", "session", "iteration")
  ref <- equal[equal$api == "rurl", c(keys, "elapsed_s")]
  pairs <- merge(equal[equal$api != "rurl", ], ref, by = keys,
                 suffixes = c("_peer", "_rurl"))
  ratios <- group_rows(pairs, c("batch", "state", "api"), function(d) {
    stopifnot(nrow(d) == 8L)
    r <- d$elapsed_s_peer / d$elapsed_s_rurl
    by_session <- tapply(r, d$session, median)
    noisy <- IQR(r) / median(r) > 0.25 ||
      max(by_session) / min(by_session) > 1.25
    data.frame(pairs = length(r), median_ratio = median(r), iqr = IQR(r),
               first = by_session[[1]], second = by_session[[2]],
               low = min(r), high = max(r), noisy, conclusion = "inconclusive")
  })
  list(inventory = inventory(a$manifest), stats = stats, ratios = ratios)
}

report <- function(parent) {
  read_run <- function(name) readRDS(file.path(parent, name, "run.rds"))
  tables <- summaries(read_run("first"), read_run("second"))
  for (name in names(tables)) {
    write.csv(tables[[name]], file.path(parent, paste0(name, ".csv")), row.names = FALSE)
  }
  cat(nrow(tables$stats), "cells,", nrow(tables$ratios), "paired comparisons,",
      sum(tables$ratios$noisy), "noisy. All inconclusive with two sessions.\n")
}
