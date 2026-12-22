main_sha <- "6ecc01357e881a14309970adf2574a565fc7a630"
pins <- c(pkgload = "1.5.3", stringi = "1.8.9", pslr = "1.2.2.9000",
          punycoder = "1.3.0.9000", raddr = "0.1.2.9000",
          httr = "1.4.9", httr2 = "1.3.0", curl = "8.3.0", xml2 = "1.6.0")
vector_apis <- c("rurl", "xml2")
apis <- c(vector_apis, "httr", "httr2", "curl")

load_build <- function(root) {
  files <- c(file.path(root, c("DESCRIPTION", "NAMESPACE")),
             sort(list.files(file.path(root, "R"), full.names = TRUE), method = "radix"))
  sums <- tempfile()
  writeLines(unname(tools::md5sum(files)), sums)
  stopifnot(tools::md5sum(sums) == "564b8c90c9caf0955f1b55ebc992c3ba",
            getRversion() == "4.6.2", l10n_info()[["UTF-8"]], capabilities("profmem"))
  for (p in names(pins)) {
    stopifnot(as.character(getNamespaceVersion(loadNamespace(p))) == pins[[p]])
  }
  pkgload::load_all(root, export_all = FALSE, helpers = FALSE, quiet = TRUE)
  libxml2 <- as.character(getFromNamespace("libxml2_version", "xml2")())
  path <- function(p) normalizePath(getNamespaceInfo(asNamespace(p), "path"))
  stopifnot(path("rurl") == normalizePath(root),
            identical(libxml2, "2.14.4"),
            pslr::psl_version()$commit == "46ae48ceff01716409d78d38c2bbb36489cce68e",
            punycoder::normalization_profile_info()$backend == "fallback",
            curl::curl_version()$version == "8.14.1-DEV")
  packages <- c("rurl", names(pins))
  builds <- lapply(names(pins), function(p) {
    packageDescription(p, fields = c("Package", "Version", "Built", "RemoteSha"))
  })
  cpu <- if (Sys.info()[["sysname"]] == "Darwin") {
    system2("/usr/sbin/sysctl", c("-n", "machdep.cpu.brand_string"), stdout = TRUE)
  } else {
    stop("Record and review the CPU and native build before porting this study")
  }
  list(main = main_sha, seed = seed, cpu = cpu, os = Sys.info()[1:3],
       R = R.version.string, locale = Sys.getlocale(), builds = builds,
       paths = vapply(packages, path, ""), rurl = getNamespaceVersion("rurl"),
       libxml2 = libxml2, libcurl = curl::curl_version(),
       idna = punycoder::normalization_profile_info(),
       psl = pslr::psl_version(), icu = stringi::stri_info(), native = extSoftVersion(),
       cache = rurl::rurl_cache_info(),
       scripts = tools::md5sum(list.files(file.path(root, "analysis", "peer-timing"),
                                          pattern = "[.]R$", full.names = TRUE)))
}

# Mirrored blocks give each API both orders relative to every other API.
schedule <- function(batches, failures, session, pilot) {
  rows <- list()
  for (b in names(batches)) {
    ok <- eligible(batches[[b]], apis, failures)
    if (!length(ok)) next
    n <- nrow(batches[[b]])
    for (state in c("reset", "warm")) for (task in c("equal", "api")) {
      reps <- if (pilot) 1L else if (task == "equal") 4L else 2L
      for (i in seq_len(reps)) {
        order <- if ((i + session) %% 2L) rev(ok) else ok
        lane <- if (task == "equal") "equal" else ifelse(
          order %in% vector_apis | n == 1L, "native_adapter", "loop_adapter")
        rows[[length(rows) + 1L]] <- data.frame(
          session, batch = b, n, state, lane, iteration = i,
          position = seq_along(order), api = order)
      }
    }
  }
  do.call(rbind, rows)
}

# R prints cumulative per-generation counts, including the forced collection.
gc_counts <- function() {
  msg <- capture.output(invisible(gc(verbose = TRUE, full = TRUE)), type = "message")
  counts <- strsplit(sub(" .*", "", sub("^.* = ", "", msg[1])), "+", fixed = TRUE)[[1]]
  stopifnot(length(counts) == 3L, grepl("level 2", msg[1], fixed = TRUE))
  as.integer(counts)
}

measure_one <- function(row, d, outdir) {
  api <- row$api
  equal <- row$lane == "equal"
  fun <- if (equal) equal_task else parse_raw
  urls <- d$url
  validate <- function(result) {
    if (!equal) result <- project(api, result)
    stopifnot(!nrow(differences(d, result)))
  }
  prepare <- function() {
    rurl::rurl_clear_caches()
    if (row$state == "warm") validate(fun(api, urls))
    rurl::rurl_cache_info()$entries[1]
  }
  entries <- prepare()
  before <- gc_counts()
  start <- Sys.time()
  result <- fun(api, urls)
  end <- Sys.time()
  gc <- gc_counts() - before - c(0L, 0L, 1L)
  stopifnot(all(gc >= 0L))
  validate(result)

  # Separate diagnostic pass. Do not write full allocation traces for large batches.
  threshold <- if (row$n < 100) 0 else 4096
  bytes <- NA_real_
  if (row$iteration == 1L) {
    prepare()
    trace <- tempfile(tmpdir = outdir)
    utils::Rprofmem(trace, threshold = threshold)
    alloc <- tryCatch(fun(api, urls), finally = utils::Rprofmem(NULL))
    validate(alloc)
    lines <- readLines(trace)
    unlink(trace)
    bytes <- sum(as.numeric(sub(" .*", "", grep("^[0-9]+ ", lines, value = TRUE))))
  }
  data.frame(row, entries, elapsed_s = as.numeric(end - start, units = "secs"),
             gc0 = gc[1], gc1 = gc[2], gc2 = gc[3], threshold, R_bytes = bytes)
}

run_study <- function(mode, outdir, root) {
  pilot <- mode == "pilot"
  session <- switch(mode, first = 1L, second = 2L, 0L)
  stopifnot(mode %in% c("check", "pilot", "first", "second"),
            startsWith(outdir, "/"), !file.exists(outdir), dir.create(outdir))
  setTimeLimit(elapsed = if (pilot) 45 else 240, transient = TRUE)
  options(warn = 2)
  build <- load_build(root)
  x <- cases()
  batches <- split(x, x$batch)
  if (pilot) batches <- lapply(batches, head, 3L)
  if (pilot) x <- do.call(rbind, unname(batches))
  print(inventory(x))
  write.csv(x, file.path(outdir, "manifest.csv"), row.names = FALSE)
  f <- qualify(batches, apis)
  stopifnot(identical(inventory(x), inventory(do.call(rbind, unname(batches)))))
  write.csv(f, file.path(outdir, "mismatches.csv"), row.names = FALSE)
  write.csv(dispositions(batches, apis, f), file.path(outdir, "dispositions.csv"),
            row.names = FALSE)
  print(unique(f[c("batch", "api", "field")]))
  saveRDS(build, file.path(outdir, "build.rds"))
  writeLines(capture.output(print(build), sessionInfo()), file.path(outdir, "build.txt"))
  if (mode == "check") return(invisible(NULL))
  plan <- schedule(batches, f, session, pilot)
  stopifnot(nrow(plan) > 0L, nrow(plan) <= 384L)
  raw <- lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    measure_one(row, batches[[row$batch]], outdir)
  })
  samples <- do.call(rbind, raw)
  write.csv(samples, file.path(outdir, "samples.csv"), row.names = FALSE)
  saveRDS(list(build = build, mode = mode, pid = Sys.getpid(), manifest = x,
               failures = f, samples = samples), file.path(outdir, "run.rds"))
}
