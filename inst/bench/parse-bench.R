#!/usr/bin/env Rscript
# Repeatable parsing and serialization benchmark for rurl. Manual: not a test,
# not run on CRAN, and it sets no speed threshold. Base R 4.5 or later only.
#
# Install the build to measure into its own library, then run each session in
# a clean R process, one at a time, on an otherwise idle machine:
#
#   R CMD INSTALL --no-docs --library=LIB .
#   B=inst/bench/parse-bench.R
#   Rscript --vanilla $B check LIB            # untimed controls, seconds
#   Rscript --vanilla $B run LIB OUT 1        # session 1, about 90 seconds
#   Rscript --vanilla $B run LIB OUT 2        # session 2, and so on
#   Rscript --vanilla $B report OUT           # writes OUT/summary.csv
#   Rscript --vanilla $B compare OUT_A OUT_B  # same sessions, two builds
#
# LIB must hold rurl; its dependencies come from the usual library paths. OUT
# is an existing directory. To compare two builds, alternate their sessions
# (A1, B1, B2, A2, ...) so that drift in the machine hits both.
#
# What is measured, how to read it and the recorded baseline:
# design/parser-benchmark-baseline.md. Comparisons with other packages belong
# to analysis/peer-timing/.

seed <- 20L
iterations <- 3L

# --- Inputs -----------------------------------------------------------------

# Every generator is deterministic. The digest of each batch is stored with
# the samples, and `compare` refuses two runs whose inputs differ.
https_urls <- function(n, hosts = n) {
  i <- seq_len(n)
  sprintf(
    "https://www.site%d.example.co.uk/shop/item-%d?ref=%d&s=a%%20b#top",
    (i - 1L) %% hosts + 1L, i, i
  )
}

unicode_urls <- function(n) {
  i <- seq_len(n)
  shapes <- c(
    "https://b\u00fccher%d.example/stra\u00dfe/%d",
    "https://\u4f8b\u3048%d.example.jp/\u691c\u7d22?q=\u6771\u4eac%d",
    "https://xn--bcher-kva.site%d.example/caf%%C3%%A9/%d",
    "https://\u043f\u0440\u0438\u043c\u0435\u0440%d.example/#\u0430%d"
  )
  sprintf(rep_len(shapes, n), i, i)
}

malformed_urls <- function(n) {
  i <- seq_len(n)
  shapes <- c(
    "https://site%d.example:70000/%d", "https://a b%d.example/%d",
    "http://[::1%d/%d", "https://?%d#%d", "no scheme %d %d",
    "http://256.1.%d.999/%d", "https://bad^host%d.example/%d",
    "://missing%d/%d"
  )
  sprintf(rep_len(shapes, n), i, i)
}

long_urls <- function(n) {
  i <- seq_len(n)
  path <- strrep("segment%2Fpart/", 128L)
  query <- strrep("key=value%20x&", 128L)
  paste0("https://long", i, ".example.com/", path, i, "?", query, "id=", i)
}

mixed_urls <- function(n) {
  i <- seq_len(n)
  shapes <- c(
    "https://site%d.example.com/a/./b/../%d", "foo://host%d/p/%d?#",
    "foo:///x%d?%d", "mailto:user%d@example%d.org", "urn:isbn:%d-%d",
    "http://10.0.%d.1:8080/%d", "ws://socket%d.example.net/%d",
    "file:///srv/%d/%d.txt", "http://[2001:db8::%d]/%d",
    "https://user:pw@h%d.example.org:8443/%d"
  )
  sprintf(rep_len(shapes, n), (i - 1L) %% 250L + 1L, i)
}

# Two costs that `mixed_1000` blends, each alone: paths with dot segments, and
# schemes outside the WHATWG special set.
dot_urls <- function(n) {
  i <- seq_len(n)
  sprintf("https://www.site%d.example.co.uk/shop/./old/../item-%d", i, i)
}

general_urls <- function(n) {
  i <- seq_len(n)
  shapes <- c(
    "foo://host%d/p/%d?#", "foo:///x%d?%d", "mailto:user%d@example%d.org",
    "urn:isbn:%d-%d"
  )
  sprintf(rep_len(shapes, n), i, i)
}

corpus_urls <- function(root) {
  path <- file.path(root, "tests", "testthat", "fixtures", "parse-corpus.csv")
  if (!file.exists(path)) {
    stop("Run from a source checkout: ", path, " is missing.")
  }
  url <- utils::read.csv(
    path, colClasses = "character", na.strings = character(0),
    encoding = "UTF-8"
  )$url
  url[url == "@@NA@@"] <- NA_character_
  url[url == "@@EMPTY@@"] <- ""
  url
}

# `scalar` is twenty one-URL calls; every other batch is one vector call.
make_batches <- function(root) {
  set.seed(seed)
  list(
    scalar = https_urls(20L),
    unique_250 = https_urls(250L),
    unique_1000 = https_urls(1000L),
    unique_4000 = https_urls(4000L),
    hosts_1000 = https_urls(1000L, hosts = 20L),
    repeat_1000 = sample(rep_len(https_urls(25L), 1000L)),
    unicode_500 = unicode_urls(500L),
    malformed_500 = malformed_urls(500L),
    long_100 = long_urls(100L),
    dots_500 = dot_urls(500L),
    general_500 = general_urls(500L),
    mixed_1000 = mixed_urls(1000L),
    corpus = corpus_urls(root)
  )
}

inventory <- function(batches) {
  rows <- lapply(names(batches), function(name) {
    x <- batches[[name]]
    data.frame(
      batch = name, rows = length(x), distinct = length(unique(x)),
      cacheable = cacheable_count(x),
      bytes = sum(nchar(x[!is.na(x)], type = "bytes")),
      input_md5 = object_md5(x)
    )
  })
  do.call(rbind, rows)
}

# NA and "" never enter the full_parse cache.
cacheable_count <- function(x) {
  length(unique(x[!is.na(x) & nzchar(x)]))
}

# Version 2 writes values, attributes and string encoding marks, and expands
# ALTREP vectors, so equal digests mean equal results, marks included. The
# 14-byte header is dropped, because it names the R version that wrote it.
object_md5 <- function(x) {
  unname(tools::md5sum(bytes = serialize(x, NULL, version = 2L)[-(1:14)]))
}

# --- Operations -------------------------------------------------------------

# Each names its standard, so a changed default cannot change the workload.
# `accessors` reads five components of one vector, as an analysis script does.
# `profiles` asks for five presentations of it: they share one cached parse per
# URL, so an option that leaks into the cache key shows as a slower cold call.
operations <- function(ns) {
  f <- function(name) getExportedValue(ns, name)
  parse <- f("safe_parse_urls")
  serial <- f("serialize_url")
  getters <- list(
    f("get_scheme"), f("get_host"), f("get_path"), f("get_query"),
    f("get_domain")
  )
  whatwg <- function(name, ...) {
    getter <- f(name)
    function(x) getter(x, ..., url_standard = "whatwg")
  }
  profiles <- list(
    whatwg("get_host", host_encoding = "unicode"),
    whatwg("get_domain", host_encoding = "idna"),
    whatwg("get_tld"),
    whatwg("get_clean_url", case_handling = "upper",
           trailing_slash_handling = "strip"),
    whatwg("get_subdomain")
  )
  list(
    parse = function(x) parse(x, profile = "whatwg"),
    serialize = function(x) serial(x, standard = "whatwg"),
    serialize_rfc = function(x) {
      serial(x, standard = "rfc3986", form = "normalized")
    },
    accessors = function(x) {
      lapply(getters, function(g) g(x, url_standard = "whatwg"))
    },
    query = whatwg("get_query"),
    profiles = function(x) lapply(profiles, function(g) g(x))
  )
}

# The design's microbenchmark: how much of a duplicate-heavy batch is repeated
# work that deduplicating in the caller avoids? Not a proposed implementation.
dedup_probe <- function(op) {
  force(op)
  function(x) {
    u <- unique(x)
    op(u)[match(x, u)]
  }
}

# `only` names the batches an operation runs on; NULL means all of them. The
# limits keep a session under two minutes, so that several clean ones are cheap.
call_plan <- function(ops, batches) {
  pair <- c("unique_1000", "repeat_1000")
  small <- setdiff(batches, c("unique_4000", "dots_500", "general_500"))
  list(
    parse = list(run = ops$parse, only = NULL),
    serialize = list(run = ops$serialize, only = NULL),
    accessors = list(run = ops$accessors, only = small),
    serialize_rfc = list(
      run = ops$serialize_rfc, only = c("unique_1000", "unicode_500", "corpus")
    ),
    serialize_dedup = list(
      run = dedup_probe(ops$serialize), only = pair
    ),
    query = list(run = ops$query, only = pair),
    profiles = list(run = ops$profiles, only = "unique_1000")
  )
}

quiet_call <- function(run, x, scalar) {
  suppressWarnings(if (scalar) lapply(x, run) else run(x))
}

# --- Measurement ------------------------------------------------------------

# Operations that fill the parse cache with one entry per distinct URL in every
# build this script compares. The serialize operations fill it only since #33,
# so an older build would fail this check on them.
cached_ops <- c("parse", "accessors", "query", "profiles")

cache_entries <- function(cache) {
  info <- cache$info()
  stats::setNames(info$entries, info$cache)
}

# One cold call and, straight after it, the same call warm. Every sample
# proves its own cache state: a reset that did not reset, or a warm pass that
# was never primed, stops the run instead of printing a plausible number.
# The collection before each sample gives every one the same start, and keeps
# some of the garbage-collection cost outside the clock.
measure_pair <- function(run, x, op, scalar, cache, expected) {
  cache$clear()
  out <- vector("list", 2L)
  for (state in c("cold", "warm")) {
    invisible(gc())
    entries <- cache_entries(cache)
    if (state == "cold" && any(entries != 0L)) {
      stop("Cache reset failed before a cold ", op, " sample.")
    }
    full <- entries[["full_parse"]]
    if (state == "warm" && op %in% cached_ops && full != expected$cacheable) {
      stop("Warm ", op, " sample holds ", full, " entries, not ",
           expected$cacheable, ".")
    }
    gc_before <- gc.time()[[3L]]
    start <- Sys.time()
    result <- quiet_call(run, x, scalar)
    elapsed <- as.numeric(Sys.time() - start, units = "secs")
    gc_s <- gc.time()[[3L]] - gc_before
    if (object_md5(result) != expected$output_md5) {
      stop("Output changed in a ", state, " ", op, " sample.")
    }
    out[[match(state, c("cold", "warm"))]] <- data.frame(
      state = state, elapsed_s = elapsed, gc_s = gc_s, entries = full
    )
  }
  do.call(rbind, out)
}

# The "(Mb)" column beside "max used" is the last one on every platform; its
# number is not fixed, since some builds add a limit column before it.
heap_max_mb <- function(usage) {
  stopifnot(identical(colnames(usage)[ncol(usage) - 1L], "max used"))
  sum(usage[, ncol(usage)])
}

# Allocation runs apart from timing, because Rprofmem() slows the call. It
# logs vectors over 128 bytes; smaller ones only show as pages, which are not
# summed. peak_mb is the rise of R's heap maximum over its level before the
# call. Neither sees memory that native code takes outside R's heap.
measure_memory <- function(run, x, scalar, cache) {
  cache$clear()
  rows <- lapply(c("cold", "warm"), function(state) {
    trace <- tempfile()
    on.exit(unlink(trace))
    utils::Rprofmem(trace)
    result <- tryCatch(
      quiet_call(run, x, scalar), finally = utils::Rprofmem(NULL)
    )
    lines <- grep("^[0-9]+ ", readLines(trace), value = TRUE)
    bytes <- sum(as.numeric(sub(" .*", "", lines)))
    rm(result)
    if (state == "cold") {
      cache$clear()
    }
    base <- heap_max_mb(gc(reset = TRUE))
    result <- quiet_call(run, x, scalar)
    peak <- heap_max_mb(gc()) - base
    data.frame(state = state, alloc_mb = bytes / 2^20, peak_mb = peak)
  })
  do.call(rbind, rows)
}

# Cold, warm and cache-off output must agree before anything is timed.
reference_output <- function(run, x, scalar, cache) {
  cache$clear()
  cold <- object_md5(quiet_call(run, x, scalar))
  warm <- object_md5(quiet_call(run, x, scalar))
  cache$enable(FALSE)
  off <- tryCatch(
    {
      cache$clear()
      object_md5(quiet_call(run, x, scalar))
    },
    finally = cache$enable(TRUE)
  )
  if (cold != warm || cold != off) {
    stop("Output depends on cache state.")
  }
  cold
}

cache_controls <- function(ns) {
  f <- function(name) getExportedValue(ns, name)
  config <- f("rurl_cache_config")
  list(
    clear = f("rurl_clear_caches"),
    info = f("rurl_cache_info"),
    enable = function(on) {
      config(full_parse = on, puny_encode = on, puny_decode = on)
    }
  )
}

load_build <- function(lib) {
  lib <- normalizePath(lib, mustWork = TRUE)
  ns <- loadNamespace("rurl", lib.loc = c(lib, .libPaths()))
  path <- normalizePath(getNamespaceInfo(ns, "path"))
  if (path != file.path(lib, "rurl")) {
    stop("rurl was loaded from ", path, ", not from ", lib, ".")
  }
  ns
}

shell_line <- function(command, args) {
  if (!nzchar(Sys.which(command))) {
    return(NA_character_)
  }
  out <- suppressWarnings(system2(command, args, stdout = TRUE, stderr = FALSE))
  paste(trimws(out), collapse = " | ")
}

describe_environment <- function(ns) {
  deps <- setdiff(loadedNamespaces(), rownames(
    utils::installed.packages(priority = "base") # nolint: installed_packages_linter
  ))
  code <- list.files(
    file.path(getNamespaceInfo(ns, "path"), "R"), full.names = TRUE
  )
  mac <- Sys.info()[["sysname"]] == "Darwin"
  list(
    R = R.version.string, platform = R.version$platform,
    os = unname(Sys.info()[c("sysname", "release", "machine")]),
    cpu = if (mac) {
      shell_line("sysctl", c("-n", "machdep.cpu.brand_string"))
    } else {
      shell_line("uname", "-p")
    },
    power = if (mac) shell_line("pmset", c("-g", "batt")) else NA_character_,
    load = shell_line("uptime", character()),
    locale = Sys.getlocale(), jit = compiler::enableJIT(-1L),
    versions = vapply(
      sort(deps), function(p) as.character(getNamespaceVersion(p)), ""
    ),
    idna_backend = punycoder::normalization_profile_info()$backend,
    code_md5 = object_md5(unname(tools::md5sum(sort(code)))),
    script_md5 = unname(tools::md5sum(script_path())),
    seed = seed, iterations = iterations
  )
}

run_session <- function(ns, root, out, session) {
  target <- file.path(out, sprintf("session-%d.rds", session))
  if (!dir.exists(out) || file.exists(target)) {
    stop("OUT must exist and must not already hold ", basename(target), ".")
  }
  invisible(gc.time(TRUE))
  batches <- make_batches(root)
  plan <- call_plan(operations(ns), names(batches))
  cache <- cache_controls(ns)

  # The first call loads the suffix list and compiles closures. It is kept
  # apart: no later sample can repeat it.
  first <- system.time(plan$parse$run("https://example.com/"))[["elapsed"]]
  # After that call, so that lazily loaded dependencies are listed.
  env <- describe_environment(ns)

  cells <- list()
  for (batch in names(batches)) {
    for (op in names(plan)) {
      if (is.null(plan[[op]]$only) || batch %in% plan[[op]]$only) {
        cells[[length(cells) + 1L]] <- list(batch = batch, op = op)
      }
    }
  }
  # Untimed: three calls per cell, which also warm R's JIT compiler up.
  for (i in seq_along(cells)) {
    x <- batches[[cells[[i]]$batch]]
    cells[[i]]$expected <- list(
      cacheable = cacheable_count(x),
      output_md5 = reference_output(
        plan[[cells[[i]]$op]]$run, x, cells[[i]]$batch == "scalar", cache
      )
    )
  }

  # Every iteration visits all cells in a fresh order, so slow drift spreads
  # over the cells instead of landing on one.
  set.seed(seed + session)
  samples <- list()
  for (iteration in seq_len(iterations)) {
    for (cell in cells[sample.int(length(cells))]) {
      pair <- measure_pair(
        plan[[cell$op]]$run, batches[[cell$batch]], cell$op,
        cell$batch == "scalar", cache, cell$expected
      )
      samples[[length(samples) + 1L]] <- data.frame(
        session = session, iteration = iteration, batch = cell$batch,
        op = cell$op, pair
      )
    }
  }
  memory <- lapply(cells, function(cell) {
    data.frame(
      session = session, batch = cell$batch, op = cell$op,
      measure_memory(
        plan[[cell$op]]$run, batches[[cell$batch]],
        cell$batch == "scalar", cache
      )
    )
  })
  outputs <- do.call(rbind, lapply(cells, function(cell) {
    data.frame(
      batch = cell$batch, op = cell$op, output_md5 = cell$expected$output_md5
    )
  }))
  env$load_after <- shell_line("uptime", character())
  saveRDS(
    list(
      env = env, inventory = inventory(batches), first_call_s = first,
      samples = do.call(rbind, samples), memory = do.call(rbind, memory),
      outputs = outputs
    ),
    target
  )
  cat("Wrote ", target, "\n", sep = "")
}

# --- Reports ----------------------------------------------------------------

# What must match before two timings can be read against each other. Power
# source and load are recorded too, but they vary within a run.
setting_fields <- c(
  "R", "platform", "os", "cpu", "locale", "jit", "versions", "idna_backend",
  "script_md5", "seed", "iterations"
)

changed_settings <- function(a, b) {
  same <- vapply(
    setting_fields, function(f) identical(a[[f]], b[[f]]), NA
  )
  setting_fields[!same]
}

read_sessions <- function(out) {
  files <- sort(list.files(out, "^session-[0-9]+[.]rds$", full.names = TRUE))
  if (!length(files)) {
    stop("No sessions in ", out, ".")
  }
  runs <- lapply(files, readRDS)
  same <- function(get) {
    length(unique(vapply(runs, function(r) object_md5(get(r)), ""))) == 1L
  }
  if (!same(function(r) r$inventory) || !same(function(r) r$outputs) ||
        !same(function(r) r$env[c("code_md5", setting_fields)])) {
    stop("Sessions in ", out, " differ in inputs, outputs, build or setting.")
  }
  list(
    env = runs[[1L]]$env, inventory = runs[[1L]]$inventory,
    outputs = runs[[1L]]$outputs,
    first_call_s = vapply(runs, function(r) r$first_call_s, 0),
    samples = do.call(rbind, lapply(runs, function(r) r$samples)),
    memory = do.call(rbind, lapply(runs, function(r) r$memory))
  )
}

cell_key <- function(d) paste(d$batch, d$op, d$state)

# session_spread is the largest session median over the smallest: how far a
# clean restart alone moves the number.
summarize_run <- function(run) {
  groups <- split(run$samples, factor(cell_key(run$samples),
                                      unique(cell_key(run$samples))))
  rows <- lapply(groups, function(d) {
    q <- stats::quantile(d$elapsed_s, c(0.25, 0.5, 0.75), names = FALSE)
    by_session <- tapply(d$elapsed_s, d$session, stats::median)
    m <- run$memory[cell_key(run$memory) == cell_key(d)[[1L]], ]
    n <- run$inventory$rows[match(d$batch[[1L]], run$inventory$batch)]
    data.frame(
      batch = d$batch[[1L]], op = d$op[[1L]], state = d$state[[1L]],
      rows = n, samples = nrow(d), median_ms = 1000 * q[[2L]],
      us_per_row = 1e6 * q[[2L]] / n, min_ms = 1000 * min(d$elapsed_s),
      max_ms = 1000 * max(d$elapsed_s),
      iqr_pct = 100 * (q[[3L]] - q[[1L]]) / q[[2L]],
      session_spread = max(by_session) / min(by_session),
      gc_pct = 100 * sum(d$gc_s) / sum(d$elapsed_s),
      alloc_mb = stats::median(m$alloc_mb), peak_mb = stats::median(m$peak_mb)
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out[order(match(out$batch, run$inventory$batch), out$op, out$state), ]
}

# Ratios of samples taken in the same session and iteration.
paired_ratio <- function(samples, top, bottom) {
  pick <- function(sel) {
    d <- samples[samples$batch == sel[[1L]] & samples$op == sel[[2L]] &
                   samples$state == sel[[3L]], ]
    d[order(d$session, d$iteration), ]
  }
  a <- pick(top)
  b <- pick(bottom)
  stopifnot(
    nrow(a) > 0L, identical(a$session, b$session),
    identical(a$iteration, b$iteration)
  )
  ratio_row(paste(top, collapse = " "), paste(bottom, collapse = " "),
            a$elapsed_s / b$elapsed_s)
}

ratio_row <- function(top, bottom, r) {
  data.frame(
    top = top, bottom = bottom, median = stats::median(r), min = min(r),
    max = max(r)
  )
}

headline_ratios <- function(samples) {
  pairs <- list(
    list(c("unique_1000", "parse", "cold"), c("repeat_1000", "parse", "cold")),
    list(c("unique_1000", "parse", "cold"), c("unique_1000", "parse", "warm")),
    list(c("unique_1000", "parse", "cold"), c("hosts_1000", "parse", "cold")),
    list(
      c("unique_1000", "serialize", "cold"),
      c("repeat_1000", "serialize", "cold")
    ),
    list(
      c("repeat_1000", "serialize", "cold"),
      c("repeat_1000", "serialize_dedup", "cold")
    ),
    list(
      c("unique_1000", "serialize_dedup", "cold"),
      c("unique_1000", "serialize", "cold")
    ),
    list(
      c("unique_1000", "accessors", "cold"), c("unique_1000", "parse", "cold")
    ),
    list(
      c("unique_1000", "accessors", "warm"), c("unique_1000", "parse", "warm")
    ),
    list(
      c("unique_1000", "profiles", "cold"), c("unique_1000", "parse", "cold")
    ),
    list(c("unique_4000", "parse", "cold"), c("unique_1000", "parse", "cold")),
    list(c("unique_1000", "parse", "cold"), c("unique_250", "parse", "cold")),
    list(
      c("unique_4000", "serialize", "cold"),
      c("unique_1000", "serialize", "cold")
    )
  )
  do.call(rbind, lapply(pairs, function(p) {
    paired_ratio(samples, p[[1L]], p[[2L]])
  }))
}

print_wide <- function(x) {
  old <- options(width = 200L)
  on.exit(options(old))
  num <- vapply(x, is.numeric, NA)
  x[num] <- lapply(x[num], signif, 3L)
  print(x, row.names = FALSE)
}

report_run <- function(out) {
  run <- read_sessions(out)
  s <- summarize_run(run)
  utils::write.csv(s, file.path(out, "summary.csv"), row.names = FALSE)
  utils::str(run$env)
  cat("\nFirst call per session (s):", format(run$first_call_s), "\n\n")
  print_wide(run$inventory)
  cat("\n")
  print_wide(s)
  cat("\nPaired ratios within session and iteration:\n")
  print_wide(headline_ratios(run$samples))
}

# Time ratios are paired by sample; memory ratios divide session medians.
memory_ratios <- function(a, b) {
  key <- function(run) factor(cell_key(run$memory), unique(cell_key(a$memory)))
  mid <- function(run, column) {
    as.vector(tapply(run$memory[[column]], key(run), stats::median))
  }
  data.frame(
    alloc = mid(b, "alloc_mb") / mid(a, "alloc_mb"),
    peak = mid(b, "peak_mb") / mid(a, "peak_mb")
  )
}

compare_samples <- function(a, b) {
  id <- function(d) paste(cell_key(d), d$session, d$iteration)
  if (!setequal(id(a), id(b))) {
    stop("The two runs hold different samples.")
  }
  b <- b[match(id(a), id(b)), ]
  groups <- split(seq_len(nrow(a)), factor(cell_key(a), unique(cell_key(a))))
  rows <- lapply(names(groups), function(g) {
    i <- groups[[g]]
    ratio_row(paste("B", g), "A", b$elapsed_s[i] / a$elapsed_s[i])
  })
  do.call(rbind, rows)
}

changed_outputs <- function(a, b) {
  key <- function(d) paste(d$batch, d$op)
  stopifnot(setequal(key(a), key(b)))
  key(a)[a$output_md5 != b$output_md5[match(key(a), key(b))]]
}

compare_runs <- function(out_a, out_b) {
  a <- read_sessions(out_a)
  b <- read_sessions(out_b)
  if (!identical(a$inventory, b$inventory)) {
    stop("The two runs used different inputs.")
  }
  for (field in changed_settings(a$env, b$env)) {
    cat("WARNING: ", field, " differs, so the ratios mix in its effect.\n",
        "  A: ", toString(a$env[[field]]), "\n",
        "  B: ", toString(b$env[[field]]), "\n", sep = "")
  }
  cat("Code: A ", a$env$code_md5, ", B ", b$env$code_md5,
      if (a$env$code_md5 == b$env$code_md5) " (the same build)", "\n",
      sep = "")
  moved <- changed_outputs(a$outputs, b$outputs)
  cat("Outputs that differ:", if (length(moved)) moved else "none", "\n",
      sep = " ")
  cat("B over A: time paired by session and iteration, then allocation and",
      "heap rise. Below 1, B is cheaper.\n")
  times <- compare_samples(a$samples, b$samples)
  memory <- memory_ratios(a, b)
  at <- match(times$top, paste("B", unique(cell_key(a$memory))))
  stopifnot(!anyNA(at))
  print_wide(cbind(times[names(times) != "bottom"], memory[at, ]))
}

# --- Controls ---------------------------------------------------------------

must_fail <- function(expr, pattern) {
  message <- tryCatch(
    {
      expr
      NA_character_
    },
    error = conditionMessage
  )
  if (is.na(message) || !grepl(pattern, message, fixed = TRUE)) {
    stop("Control did not fail with: ", pattern)
  }
}

# Each control breaks one thing the benchmark relies on and requires a stop.
self_check <- function(ns, root) {
  batches <- make_batches(root)
  stopifnot(identical(batches, make_batches(root)))
  inv <- inventory(batches)
  distinct <- stats::setNames(inv$distinct, inv$batch)
  stopifnot(
    distinct[["unique_1000"]] == 1000L, distinct[["repeat_1000"]] == 25L,
    distinct[["hosts_1000"]] == 1000L, distinct[["mixed_1000"]] == 1000L,
    distinct[["unicode_500"]] == 500L, distinct[["malformed_500"]] == 500L
  )
  cache <- cache_controls(ns)
  parse <- operations(ns)$parse
  x <- batches$unique_250
  expected <- list(
    cacheable = 250L, output_md5 = reference_output(parse, x, FALSE, cache)
  )
  pair <- function(run = parse, cache_ = cache, op = "parse") {
    measure_pair(run, x, op, FALSE, cache_, expected)
  }
  good <- pair()
  stopifnot(identical(good$entries, c(0L, 250L)))

  no_reset <- cache
  no_reset$clear <- function() invisible(NULL)
  must_fail(pair(cache_ = no_reset), "Cache reset failed")
  unprimed <- function(x) {
    out <- parse(x)
    cache$clear()
    out
  }
  must_fail(pair(run = unprimed), "Warm parse sample holds 0")
  must_fail(
    pair(run = unprimed, op = "accessors"), "Warm accessors sample holds 0"
  )
  wrong <- function(x) {
    out <- parse(x)
    out$fragment[[7L]] <- NA_character_
    out
  }
  must_fail(pair(run = wrong), "Output changed")
  impure <- local({
    calls <- 0L
    function(x) {
      calls <<- calls + 1L # nolint: undesirable_operator_linter
      calls
    }
  })
  must_fail(
    reference_output(impure, x, FALSE, cache), "Output depends on cache state"
  )
  utf8 <- "caf\u00e9"
  latin1 <- iconv(utf8, "UTF-8", "latin1")
  stopifnot(
    identical(latin1, utf8), object_md5(latin1) != object_md5(utf8)
  )

  # Ten million doubles are 76.3 MB, and both memory columns must see them.
  big <- measure_memory(function(x) numeric(1e7), x, FALSE, cache)
  stopifnot(abs(big$alloc_mb - 76.3) < 1, abs(big$peak_mb - 76.3) < 5)

  # A build that does the cold work twice must read as slower, and a changed
  # output must be named.
  twice <- function(x) {
    parse(x)
    cache$clear()
    parse(x)
  }
  stack <- function(run) {
    do.call(rbind, lapply(seq_len(5L), function(i) {
      data.frame(session = 1L, iteration = i, batch = "unique_250",
                 op = "parse", pair(run = run))
    }))
  }
  slow <- compare_samples(stack(parse), stack(twice))
  cold <- slow$median[endsWith(slow$top, "cold")]
  if (cold < 1.4) {
    stop("A doubled cold parse read as only ", signif(cold, 3L), "x.")
  }
  one <- data.frame(batch = "b", op = "parse", output_md5 = "1")
  two <- data.frame(batch = "b", op = "parse", output_md5 = "2")
  stopifnot(
    identical(changed_outputs(one, two), "b parse"),
    !length(changed_outputs(one, one))
  )
  here <- describe_environment(ns)
  other <- here
  other$idna_backend <- "another"
  stopifnot(
    identical(changed_settings(here, other), "idna_backend"),
    !length(changed_settings(here, here))
  )
  print_wide(inv)
  cat("\nAll controls passed; a doubled cold parse read as ",
      signif(cold, 3L), "x.\n", sep = "")
}

# --- Entry point ------------------------------------------------------------

# Rscript spells a space in the script's path as "~+~".
script_path <- function() {
  file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
  normalizePath(gsub("~+~", " ", file, fixed = TRUE), mustWork = TRUE)
}

main <- function(args) {
  if (getRversion() < "4.5.0") {
    stop("This script needs R 4.5 or later, for tools::md5sum(bytes = ).")
  }
  root <- dirname(dirname(dirname(script_path())))
  mode <- if (length(args)) args[[1L]] else ""
  want <- c(check = 2L, run = 4L, report = 2L, compare = 3L)
  if (!mode %in% names(want) || length(args) != want[[mode]]) {
    stop("Usage: parse-bench.R check LIB | run LIB OUT SESSION | ",
         "report OUT | compare OUT_A OUT_B")
  }
  switch(mode,
    check = self_check(load_build(args[[2L]]), root),
    run = {
      session <- suppressWarnings(as.integer(args[[4L]]))
      stopifnot(!is.na(session), session > 0L)
      run_session(load_build(args[[2L]]), root, args[[3L]], session)
    },
    report = report_run(args[[2L]]),
    compare = compare_runs(args[[2L]], args[[3L]])
  )
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
