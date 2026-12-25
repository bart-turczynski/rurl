# bin/gate-run.R STEP: the part of bin/gate that runs inside the fleet image.
#
# bin/gate starts it as `fleet-tools Rscript /fleet/gate-run.R STEP` with the
# pushed tree exported (blob by blob) at /src, an output directory at /out
# holding config.json (the validated .fleet-ci.yml), and, for resolve and
# full's dependency install, the shared pak download cache at
# R_PKG_CACHE_DIR. It never sees a .git directory, an
# untracked file or the maintainer's R library. Steps:
#
#   resolve  resolve the package's dependencies from current CRAN
#            (fleet_cran_repo()) into /out/pkg.lock, with
#            pak's include_linkingto on (a binary's LinkingTo packages too)
#            and each git remote marked nocache
#   docs     the docs tier: .fleet-ci.yml's docs_gates, then the pages job's
#            destination rule and check_pkgdown()
#   full     the full tier: locales, the dependency install from
#            /out/pkg.lock into a private run library, the docs tier, the
#            cheap gates, the base_gates (which compare with the merge base's
#            tree at /base), one R CMD check through fleet_check(), and, as
#            t2-locale: one more check per `locale_legs` entry (default C
#            when there are locale assertions or gate_locale_tests) under LC_ALL=<leg>, the
#            locale assertions against it; a leg in the main check's own
#            locale reuses that check, and with `gate_locale_tests` the C leg
#            runs only the test files it names, against the main check's
#            installed copy. The check and the legs run only
#            when every docs and cheap gate passed; otherwise they are
#            skipped, and status.json's `skipped` says so (what, and after
#            which failed gates).
#
# It runs as the invoking user (docker run --user), not root.
#
# Every docs and cheap gate runs and its result is recorded in
# /out/status.json; bin/gate reads that file and the check directory
# (/out/check) and decides. This script exits 0 when it recorded a result,
# whatever the result, and non-zero only when it could not run.

args <- commandArgs(trailingOnly = TRUE)
step <- if (length(args) == 1L) args[[1L]] else ""
if (!step %in% c("resolve", "docs", "full")) {
  stop("usage: gate-run.R resolve|docs|full", call. = FALSE)
}
if (!exists("fleet_check")) {
  stop("fleet_check() is not attached: run under fleet-tools", call. = FALSE)
}

src <- "/src"
out <- "/out"
base <- "/base"
cfg <- jsonlite::read_json(file.path(out, "config.json"), simplifyVector = TRUE)
status <- list(step = step, gates = list(), check = NULL)
started <- Sys.time()

say <- function(...) cat("gate-run: ", ..., "\n", sep = "")

save_status <- function() {
  status$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 1)
  jsonlite::write_json(status, file.path(out, "status.json"), auto_unbox = TRUE, null = "null", pretty = TRUE)
}

# A gate command: sh -c in the export (or in dir), with the tooling library reachable
# through R's profile the way the fleet-tools wrapper gives it, and run_lib
# (when there is one) on R_LIBS. Records name, exit status and seconds.
run_gate <- function(kind, cmd, run_lib = NULL, extra = character(), dir = getwd()) {
  back <- setwd(dir)
  on.exit(setwd(back))
  say(kind, ": ", cmd, if (length(extra)) paste0(" (", paste(extra, collapse = " "), ")"))
  t0 <- Sys.time()
  env <- c(
    "R_PROFILE_USER=/opt/fleet-tools/Rprofile",
    "FLEET_TOOLS_LIB=/opt/fleet-tools/library",
    if (!is.null(run_lib)) paste0("R_LIBS=", run_lib),
    shQuote(extra)
  )
  code <- system2("env", c(env, "sh", "-c", shQuote(cmd)), stdin = "/dev/null")
  status$gates[[length(status$gates) + 1L]] <<- list(
    kind = kind, cmd = cmd, exit = code,
    seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  )
  invisible(code == 0L)
}

# The CRAN repository, as in CI: the image's, unless rocker froze it, which
# it does once the next R is out; a dated one moves to p3m latest, so the
# gate checks against current CRAN. templates/r-package.yml has the same
# fleet_cran_repo(), and bin/selftest checks they are one function. Set
# before the resolve step, whose lockfile names where each package comes
# from, and exported as R_PROFILE, the site profile, so the R processes the
# gates start have it too (R CMD check runs tests with --vanilla, which
# reads no profile). punycoder_gate() reads the option.
fleet_cran_repo <- function(site) {
  repos <- getOption("repos")
  cran <- if ("CRAN" %in% names(repos)) repos[["CRAN"]] else ""
  dated <- sub("/$", "", regmatches(cran, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}/?$", cran)))
  if (length(dated)) {
    code <- grep("^VERSION_CODENAME=", readLines("/etc/os-release"), value = TRUE)
    code <- gsub("[\"]", "", sub("^VERSION_CODENAME=", "", code))
    if (length(code) != 1L || !nzchar(code)) stop("fleet-ci: /etc/os-release names no VERSION_CODENAME", call. = FALSE)
    cran <- sprintf("https://p3m.dev/cran/__linux__/%s/latest", code)
    old <- Sys.getenv("R_PROFILE"); if (!nzchar(old)) old <- file.path(R.home("etc"), "Rprofile.site")
    writeLines(c(if (file.exists(old)) readLines(old),
      sprintf("options(repos = replace(getOption(\"repos\"), \"CRAN\", \"%s\"))", cran)), site)
    options(repos = replace(repos, "CRAN", cran))
    cat("fleet-ci: the image froze CRAN at ", dated, "; dependencies come from p3m latest\n", sep = "")
  }
  cran
}

local({
  site <- tempfile("fleet-Rprofile.site-")
  fleet_cran_repo(site)
  if (file.exists(site)) Sys.setenv(R_PROFILE = site)
})

setwd(src)

if (step == "resolve") {
  # Resolved against an empty library: with the default, every package the
  # tooling library holds would be recorded as already installed, and the
  # run library would never get it.
  empty <- tempfile("empty-lib-")
  dir.create(empty)
  # pak's plan leaves a binary's LinkingTo packages out, and a check that
  # walks the installed DESCRIPTIONs' Depends/Imports/LinkingTo then misses
  # them. pak's include_linkingto config keeps them, with their version
  # limits and no Suggests, so the closure is in pkg.lock, the pass stamp's
  # key. An option, not PKG_INCLUDE_LINKINGTO: it stays in this R session
  # and never reaches a gate's environment.
  options(pkg.include_linkingto = TRUE)
  # pak reuses CRAN's package list for a day, from the cache volume every
  # gate shares; a repository that moves needs a fresh look on each run.
  options(pkg.metadata_update_after = as.difftime(0, units = "secs"))
  say("dependencies from CRAN at ", getOption("repos")["CRAN"])
  pak::lockfile_create(
    "deps::/src", lockfile = file.path(out, "pkg.lock"), lib = empty, dependencies = TRUE
  )
  # pak's lockfile_install() drops a git remote's resolved sha, so it caches
  # the package it builds from one under no sha and later takes any cached
  # build of that package name, whatever its version or commit, from whichever
  # repository's gate wrote it, for the pinned ref (SEOR-buvtscif). The
  # nocache parameter on each git, github and gitlab entry makes pak fetch it
  # at its RemoteSha, build it, and keep the build out of the shared cache.
  lock <- jsonlite::read_json(file.path(out, "pkg.lock"), simplifyVector = FALSE)
  for (i in seq_along(lock$packages)) {
    if (isTRUE(lock$packages[[i]]$type %in% c("git", "github", "gitlab"))) {
      lock$packages[[i]]$params$nocache <- "true"
    }
  }
  jsonlite::write_json(lock, file.path(out, "pkg.lock"), auto_unbox = TRUE, pretty = TRUE,
                       null = "null", digits = NA)
  say("dependencies resolved into ", file.path(out, "pkg.lock"))
  save_status()
  quit(status = 0L)
}

# The directory pkgdown builds the site into, relative to the package root:
# the top-level `destination` of the first pkgdown config file pkgdown 2.x
# reads (_pkgdown.yml, _pkgdown.yaml, then each under pkgdown/ and inst/),
# default docs. It stops on an absolute destination, one outside the package
# (by .. or a symbolic link, a dangling one included), the package root
# itself, or public or .fleet-agent-md or inside either (lexically or
# through a link). templates/
# r-package.yml's pages job has the same functions (fleet_pkgdown_config(),
# fleet_pages_dst(), fleet_pages_devdst()) and publishes that directory;
# bin/selftest checks each pair is one function and runs them.
#
# The first pkgdown config file pkgdown 2.x reads, as list(yml, cfg): its
# name (default _pkgdown.yml) and its parsed contents (list() without one).
fleet_pkgdown_config <- function() {
  cfgs <- c("_pkgdown.yml", "_pkgdown.yaml", "pkgdown/_pkgdown.yml", "pkgdown/_pkgdown.yaml",
            "inst/_pkgdown.yml", "inst/_pkgdown.yaml")
  cfgs <- cfgs[file.exists(cfgs)]
  yml <- if (length(cfgs)) cfgs[[1L]] else "_pkgdown.yml"
  list(yml = yml, cfg = if (length(cfgs)) yaml::read_yaml(yml) else list())
}

fleet_pages_dst <- function() {
  pc <- fleet_pkgdown_config()
  yml <- pc$yml
  cfg <- pc$cfg
  dst <- if (is.null(cfg$destination)) "docs" else cfg$destination
  if (!is.character(dst) || length(dst) != 1L || is.na(dst) || !nzchar(dst)) {
    stop("fleet-ci: ", yml, " destination must be one non-empty path", call. = FALSE)
  }
  if (startsWith(path.expand(dst), "/")) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " is an absolute path; give it relative to the package root", call. = FALSE)
  }
  root <- normalizePath(".", mustWork = TRUE)
  parts <- character()
  for (p in strsplit(file.path(root, dst), "/", fixed = TRUE)[[1L]]) {
    if (p == "..") parts <- head(parts, -1L) else if (nzchar(p) && p != ".") parts <- c(parts, p)
  }
  root_parts <- Filter(nzchar, strsplit(root, "/", fixed = TRUE)[[1L]])
  n <- length(root_parts)
  if (length(parts) <= n || !identical(parts[seq_len(n)], root_parts)) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " is not a directory inside the package", call. = FALSE)
  }
  public <- file.path(root, "public")
  in_public <- function(p) p == public || startsWith(p, paste0(public, "/"))
  rel <- paste(parts[-seq_len(n)], collapse = "/")
  if (in_public(file.path(root, rel))) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " is public or inside it, the directory the pages job publishes", call. = FALSE)
  }
  moved <- file.path(root, ".fleet-agent-md")
  in_moved <- function(p) p == moved || startsWith(p, paste0(moved, "/"))
  if (in_moved(file.path(root, rel))) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " is .fleet-agent-md or inside it, where the pages job moves unpublished .md files", call. = FALSE)
  }
  # The deepest component that exists, a dangling symbolic link included,
  # resolved; the components below it do not exist yet, so they cannot be links.
  # Sys.readlink gives "" for a path that is not a link, NA for a missing one.
  seen <- rel
  while (seen != "." && !file.exists(seen) && Sys.readlink(seen) %in% c("", NA)) seen <- dirname(seen)
  if (seen != "." && !file.exists(seen)) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " goes through a symbolic link that does not resolve", call. = FALSE)
  }
  rest <- if (seen == ".") rel else substring(rel, nchar(seen) + 2L)
  real <- if (seen == ".") root else normalizePath(seen, mustWork = TRUE)
  if (nzchar(rest)) real <- file.path(real, rest)
  if (!startsWith(real, paste0(root, "/"))) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " resolves through a symbolic link outside the package or to its root", call. = FALSE)
  }
  if (in_public(real)) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " resolves through a symbolic link to public or inside it", call. = FALSE)
  }
  if (in_moved(real)) {
    stop("fleet-ci: ", yml, " destination ", dQuote(dst, FALSE),
         " resolves through a symbolic link to .fleet-agent-md or inside it", call. = FALSE)
  }
  rel
}

# The development.destination of the same config file, where pkgdown puts
# the site in its devel and unreleased modes, relative to the destination,
# default dev; it must stay inside the destination. The mode is
# PKGDOWN_DEV_MODE when set, as pkgdown reads it, else development.mode. In
# any other mode (release, or none given) pkgdown never uses the value, so
# it is not checked and dev is returned.
fleet_pages_devdst <- function() {
  pc <- fleet_pkgdown_config()
  yml <- pc$yml
  devcfg <- if (is.list(pc$cfg$development)) pc$cfg$development else list()
  mode <- Sys.getenv("PKGDOWN_DEV_MODE")
  if (!nzchar(mode) && is.character(devcfg$mode) && length(devcfg$mode) == 1L) mode <- devcfg$mode
  if (!mode %in% c("devel", "unreleased")) return("dev")
  dev <- devcfg$destination
  if (is.null(dev)) dev <- "dev"
  if (!is.character(dev) || length(dev) != 1L || is.na(dev) || !nzchar(dev)) {
    stop("fleet-ci: ", yml, " development destination must be one non-empty path", call. = FALSE)
  }
  if (startsWith(path.expand(dev), "/")) {
    stop("fleet-ci: ", yml, " development destination ", dQuote(dev, FALSE),
         " is an absolute path; give it relative to the destination", call. = FALSE)
  }
  parts <- character()
  escaped <- FALSE
  for (p in strsplit(dev, "/", fixed = TRUE)[[1L]]) {
    if (p == "..") {
      if (!length(parts)) escaped <- TRUE
      parts <- head(parts, -1L)
    } else if (nzchar(p) && p != ".") {
      parts <- c(parts, p)
    }
  }
  if (escaped || !length(parts)) {
    stop("fleet-ci: ", yml, " development destination ", dQuote(dev, FALSE),
         " is not a directory inside the destination", call. = FALSE)
  }
  paste(parts, collapse = "/")
}

# The pages job's destination rules, as docs gates that only warn: a
# refused destination or development destination is recorded with exit 0
# and a WARNING, so a package on an earlier fleet-ci keeps passing its gate.
# The pages job itself refuses.
check_pages_dst <- function() {
  ok <- TRUE
  for (what in c("destination", "development destination")) {
    say("docs: pkgdown ", what)
    t0 <- Sys.time()
    fn <- if (what == "destination") fleet_pages_dst else fleet_pages_devdst
    res <- tryCatch(fn(), error = function(e) e)
    msg <- if (inherits(res, "error")) {
      paste0("WARNING: ", conditionMessage(res), "; the pages job will refuse it")
    } else {
      paste0("pkgdown ", what, " ", res)
    }
    say("docs: ", msg)
    status$gates[[length(status$gates) + 1L]] <<- list(
      kind = "docs", cmd = msg, exit = 0L,
      seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    )
    ok <- ok && !inherits(res, "error")
  }
  invisible(ok)
}

# The pkgdown config files pkgdown 2.x reads, as fleet_pkgdown_config() lists them.
pkgdown_cfgs <- c("_pkgdown.yml", "_pkgdown.yaml", "pkgdown/_pkgdown.yml", "pkgdown/_pkgdown.yaml",
                  "inst/_pkgdown.yml", "inst/_pkgdown.yaml")

if (step == "docs") {
  for (cmd in cfg$docs_gates) run_gate("docs", cmd)
  if (any(file.exists(pkgdown_cfgs))) {
    check_pages_dst()
    run_gate("docs", "Rscript -e 'pkgdown::check_pkgdown()'")
  }
  save_status()
  quit(status = 0L)
}

# --- full ---------------------------------------------------------------------

# The glibc source localedef -i reads for locale l: the name before the dot
# with l's @modifier (sr_RS.UTF-8@latin: sr_RS@latin).
fleet_source <- function(l) {
  s <- sub("[.].*$", "", sub("@.*$", "", l))
  if (grepl("@", l, fixed = TRUE)) s <- paste0(s, "@", sub("^[^@]*@", "", l))
  s
}

# The charmap localedef -f reads for locale l: the codeset between the dot
# and any @modifier under its glibc charmap name. ISO8859-N and iso8859N (any
# case, dash or not) are ISO-8859-N, utf8 and UTF8 are UTF-8, eucJP and
# EUC-JP are EUC-JP, anything else is passed as written; localedef given a
# name it has no charmap for still exits 0, with an ASCII locale.
# templates/r-package.yml's t2-locale has the same mappings as shell
# functions, fleet_source and fleet_charmap; bin/selftest runs both over
# tests/charmap-table.txt.
fleet_charmap <- function(l) {
  cs <- sub("^[^.]*[.]", "", sub("@.*$", "", l))
  if (grepl("^utf-?8$", cs, ignore.case = TRUE)) return("UTF-8")
  if (grepl("^euc-?jp$", cs, ignore.case = TRUE)) return("EUC-JP")
  if (grepl("^iso8859-?[0-9]{1,2}$", cs, ignore.case = TRUE)) {
    return(sub("^iso8859-?", "ISO-8859-", cs, ignore.case = TRUE))
  }
  cs
}

# The name glibc also looks a locale up under: the codeset normalized as
# _nl_normalize_codeset() does it (letters lowered, punctuation dropped, a
# digits-only codeset prefixed with "iso"). setlocale() asked for
# tr_TR.ISO8859-9 tries the directories tr_TR.ISO8859-9 and tr_TR.iso88599,
# but asked for tr_TR.iso88599 only the latter; the locale archive files a
# locale under both names, a LOCPATH directory only under the one it was
# built as.
fleet_locale_alias <- function(l) {
  m <- regmatches(l, regexec("^([^.@]+)[.]([^@]+)(@.*)?$", l))[[1L]]
  if (!length(m)) return(l)
  cs <- tolower(gsub("[^[:alnum:]]", "", m[[3L]]))
  if (grepl("^[0-9]+$", cs)) cs <- paste0("iso", cs)
  paste0(m[[2L]], ".", cs, m[[4L]])
}

# The container runs as the invoking user, not root, so the locales are
# compiled into a directory of their own and found through LOCPATH, which
# every process started from here inherits. glibc then reads compiled
# locales from LOCPATH and the default directory (C.UTF-8 among them), not
# the system's locale archive: a locale the package's checks need belongs in
# `locales`.
if (length(cfg$locales)) {
  locpath <- "/tmp/fleet-locales"
  dir.create(locpath, showWarnings = FALSE)
  for (l in cfg$locales) {
    code <- system2("localedef", c("-c", "-i", fleet_source(l), "-f", fleet_charmap(l), file.path(locpath, l)))
    # localedef -c exits 1 when it wrote the locale despite a warning.
    if (code > 1L) stop("localedef could not build ", l, " (exit ", code, ")", call. = FALSE)
  }
  # Built under the name the package wrote, each also answers to glibc's
  # normalized name, as it does from the archive in t2-locale.
  for (l in cfg$locales) {
    alias <- fleet_locale_alias(l)
    if (!file.exists(file.path(locpath, alias))) file.symlink(l, file.path(locpath, alias))
  }
  Sys.setenv(LOCPATH = locpath)
}

# On variant fleet-r-idn2: punycoder rebuilt from source in the run library,
# so its configure finds the image's libidn2, and asserted to report the
# libidn2 backend; the dependency install takes Posit Package Manager's
# binary, built without it (SEOR-vpihrxww). templates/r-package.yml's
# .fleet-scripts idn2-punycoder has the same fleet_punycoder_libidn2(), which
# its release legs run; bin/selftest checks the two are one function. It
# takes the installed version's tarball from CRAN (the repository LIB's
# binaries came from) without its __linux__/<codename>/ part, src/contrib then
# Archive/, and builds it against LIB and R's own library, not the tooling
# library. It stops, named, on punycoder missing from LIB, no CRAN, no such
# tarball, a build that fails or warns, a changed version, an unchanged Built
# field, or the fallback backend; options(warn) is restored either way. When
# the package under check is punycoder itself, it skips: R CMD check builds
# the tree from source on this image.
fleet_punycoder_libidn2 <- function(lib, cran) {
  self <- if (file.exists("DESCRIPTION")) read.dcf("DESCRIPTION", "Package")[[1L]] else NA_character_
  if (identical(self, "punycoder")) {
    cat("fleet-ci: the package under check is punycoder itself: R CMD check builds this tree from source",
      "on the libidn2 image, so nothing is rebuilt and no backend is asserted here\n")
    return(invisible(FALSE))
  }
  if (!nzchar(system.file(package = "punycoder", lib.loc = lib))) {
    stop("fleet-ci: the fleet-r-idn2 variant is for the libidn2 backend of punycoder, but punycoder is not in ", lib, call. = FALSE)
  }
  if (!is.character(cran) || length(cran) != 1L || is.na(cran) || !nzchar(cran)) {
    stop("fleet-ci: no CRAN entry in repos, so no repository to take the punycoder source from", call. = FALSE)
  }
  desc <- function() utils::packageDescription("punycoder", lib.loc = lib, fields = c("Version", "Built"))
  before <- desc()
  src <- paste0(sub("/$", "", sub("/__linux__/[^/]+/", "/", cran)), "/src/contrib")
  file <- paste0("punycoder_", before$Version, ".tar.gz")
  urls <- c(paste0(src, "/", file), paste0(src, "/Archive/punycoder/", file))
  tarball <- file.path(tempfile("punycoder-src-"), file)
  dir.create(dirname(tarball))
  got <- NA_character_
  for (u in urls) {
    ok <- tryCatch(utils::download.file(u, tarball, quiet = TRUE, mode = "wb") == 0L,
      warning = function(w) FALSE, error = function(e) FALSE)
    if (isTRUE(ok) && isTRUE(file.size(tarball) > 0)) {
      got <- u
      break
    }
  }
  if (is.na(got)) {
    stop("fleet-ci: no source tarball of punycoder ", before$Version, " at ", paste(urls, collapse = " or "), call. = FALSE)
  }
  cat("fleet-ci: rebuilding punycoder ", before$Version, " from source (", got, ") so its configure finds libidn2\n", sep = "")
  paths <- .libPaths()
  on.exit(.libPaths(paths), add = TRUE)
  .libPaths(lib)
  warn <- options(warn = 2L)
  on.exit(options(warn), add = TRUE)
  tryCatch(utils::install.packages(tarball, lib = lib, repos = NULL, type = "source"),
    error = function(e) stop("fleet-ci: building punycoder ", before$Version, " from ", got, " failed: ",
      conditionMessage(e), call. = FALSE))
  options(warn)
  after <- desc()
  if (!identical(after$Version, before$Version)) {
    stop("fleet-ci: the source build is punycoder ", after$Version, ", not the installed ", before$Version, call. = FALSE)
  }
  if (identical(after$Built, before$Built)) {
    stop("fleet-ci: punycoder was not rebuilt: its Built field is unchanged (", after$Built, ")", call. = FALSE)
  }
  ns <- loadNamespace("punycoder", lib.loc = lib)
  info <- utils::getFromNamespace(".backend_info", ns)()
  unloadNamespace(ns)
  print(info)
  if (!isTRUE(info$has_libidn2)) {
    stop("fleet-ci: punycoder ", after$Version, " built from source has the fallback backend, not libidn2: ",
      "the image lacks libidn2-dev or pkg-config", call. = FALSE)
  }
  cat("fleet-ci: punycoder ", after$Version, ", libidn2 backend\n", sep = "")
  invisible(TRUE)
}

# The rebuild as a cheap gate, recorded like one: exit 1 when it stopped.
# Nothing on any other variant. CRAN is the repository the resolve step's
# lockfile came from (fleet_cran_repo(), set above for every step).
punycoder_gate <- function(run_lib, variant) {
  if (!identical(variant, "fleet-r-idn2")) return(invisible(TRUE))
  cmd <- "punycoder rebuilt from source with the libidn2 backend (variant fleet-r-idn2)"
  say("cheap: ", cmd)
  t0 <- Sys.time()
  res <- tryCatch(fleet_punycoder_libidn2(run_lib, unname(getOption("repos")["CRAN"])),
                  error = function(e) e)
  failed <- inherits(res, "error")
  if (failed) say("cheap: ", conditionMessage(res))
  status$gates[[length(status$gates) + 1L]] <<- list(
    kind = "cheap", cmd = cmd, exit = if (failed) 1L else 0L,
    seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  )
  invisible(!failed)
}

run_lib <- "/tmp/fleet-run-lib"
dir.create(run_lib)
# With the tooling library on the path pak would take its packages as
# installed and leave them out of run_lib. pak's worker process needs pak
# itself (self-contained: it bundles its own dependencies), so the install
# runs with run_lib and a library holding pak alone.
pak_only <- tempfile("pak-only-")
dir.create(pak_only)
file.symlink(file.path(Sys.getenv("FLEET_TOOLS_LIB", "/opt/fleet-tools/library"), "pak"), file.path(pak_only, "pak"))
tools_paths <- .libPaths()
.libPaths(c(run_lib, pak_only))
install_start <- Sys.time()
pak::lockfile_install(file.path(out, "pkg.lock"), lib = run_lib, update = TRUE)
status$install_seconds <- round(as.numeric(difftime(Sys.time(), install_start, units = "secs")), 1)
.libPaths(tools_paths)
# Nothing below uses the shared pak cache: a gate that calls pak gets a cache
# of its own under HOME. bin/gate releases the cache lock on this marker, so
# another gate can install while this one checks. Keep both lines together,
# and every use of the cache above them.
Sys.unsetenv("R_PKG_CACHE_DIR")
invisible(file.create(file.path(out, "installed")))
say("dependencies installed into the private run library ", run_lib)
# What base_gates run in: the pushed tree as it came. The docs and cheap gates
# may write into src, as a roxygen2 run does that compiles the package there.
pushed <- file.path(tempdir(), "pushed")
if (length(cfg$base_gates) && system2("cp", c("-a", shQuote(src), shQuote(pushed))) != 0L) {
  stop("base_gates: could not copy the pushed tree", call. = FALSE)
}
# The docs and cheap phase: every gate in it runs, whatever the others report.
phase_start <- length(status$gates)
punycoder_gate(run_lib, cfg$variant)

for (cmd in cfg$docs_gates) run_gate("docs", cmd, run_lib)
if (any(file.exists(pkgdown_cfgs))) {
  check_pages_dst()
  run_gate("docs", "Rscript -e 'pkgdown::check_pkgdown()'", run_lib)
}
for (cmd in cfg$cheap_gates) run_gate("cheap", cmd, run_lib)

# base_gates: commands that compare the pushed tree with the merge base's.
# bin/gate puts that tree and the messages of the commits since here; there
# is no git history. A missing base is a failure and never a skip.
# What such a command writes to FLEET_GATE_ARTIFACTS outlives the run (bin/gate's keep_artifacts()).
base_env <- c(paste0("FLEET_GATE_BASE_TREE=", base, "/tree"), paste0("FLEET_GATE_BASE_MESSAGES=", base, "/messages"),
              paste0("FLEET_GATE_ARTIFACTS=", out, "/artifacts"))
if (length(cfg$base_gates) && !(dir.exists(file.path(base, "tree")) && file.exists(file.path(base, "messages")))) {
  stop("base_gates: the merge base is not at ", base, call. = FALSE)
}

legs <- unlist(cfg$locale_legs)
# Without `locale_legs` the assertions run where t2-locale runs them: one
# LC_ALL=C leg with its own check, never against the main C.UTF-8 check
# (with gate_locale_tests: against that check's .Rcheck, still under C).
if (!length(legs) && length(cfg$locale_assertions)) legs <- "C"
# So does gate_locale_tests, which names the test files of that leg.
if (!length(legs) && length(cfg$gate_locale_tests)) legs <- "C"

# When any docs or cheap gate failed, R CMD check and the locale legs are
# skipped: the push is refused anyway, and they are the slow part. status.json
# records what was skipped and after which gates, so bin/gate reports that
# and not a check that "did not run".
phase <- status$gates[seq_along(status$gates) > phase_start]
failed <- vapply(Filter(function(g) g$exit != 0L, phase),
                 function(g) paste0(g$kind, ": ", g$cmd), character(1))
if (length(failed)) {
  what <- c(if (length(cfg$base_gates)) "base gates", "R CMD check",
            if (length(legs)) paste0("locale legs ", paste(legs, collapse = ", ")))
  status$skipped <- list(after = I(failed), what = I(what))
  say(paste(what, collapse = " and "), " skipped: a docs or cheap gate failed (",
      paste(failed, collapse = "; "), ")")
  save_status()
  quit(status = 0L)
}

# A failed one does not skip the check: a difference from the base is a question, not a broken tree.
if (length(cfg$base_gates)) dir.create(file.path(out, "artifacts"))
for (cmd in cfg$base_gates) run_gate("base", cmd, run_lib, base_env, pushed)

manual <- isTRUE(cfg$manual)
check_dir <- file.path(out, "check")
say(
  "R CMD check: NOT_CRAN=", Sys.getenv("NOT_CRAN"),
  " _R_CHECK_CRAN_INCOMING_=", Sys.getenv("_R_CHECK_CRAN_INCOMING_"),
  " _R_CHECK_CRAN_INCOMING_REMOTE_=", Sys.getenv("_R_CHECK_CRAN_INCOMING_REMOTE_"),
  " manual=", manual
)
t0 <- Sys.time()
res <- tryCatch(
  fleet_check(
    src, run_lib,
    args = c(if (!manual) "--no-manual", "--as-cran"),
    build_args = c(if (!manual) "--no-manual", "--compact-vignettes=gs+qpdf"),
    check_dir = check_dir, error_on = "warning",
    env = c(R_LIBS = run_lib, R_LIBS_SITE = "NULL", R_LIBS_USER = "NULL")
  ),
  error = function(e) e
)
check <- list(seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1))
if (inherits(res, "error")) {
  check$error <- conditionMessage(res)
  say("R CMD check: ", check$error)
} else {
  check$exit <- as.integer(res$status)
  check$errors <- length(res$errors)
  check$warnings <- length(res$warnings)
  check$notes <- length(res$notes)
  # Each NOTE's text, for allowed_notes; I() keeps a single one an array.
  check$note_texts <- I(as.character(res$notes))
  print(res)
}
status$check <- check

# The child process of locale_tests(): the named FILES of testthat/ (in the
# working directory) against the installed PKG, as test_check() runs them, but
# without tests/testthat.R, which may choose a locale of its own (rurl's does).
# One record per file that started: how many tests it began, every expectation
# by type, whether it ran to its end, and every LC_CTYPE seen at its start, at
# the start of each test and at its end, so a helper or a test that switches
# the locale shows (an LC_ALL changed for child processes too). A file ran to
# its end when it reached the line locale_tests() added there: a return()
# outside any function stops a file, and testthat reports nothing. Counted
# here, not from test_dir()'s value: that leaves out a skip() outside
# test_that(), which ends the file there.
locale_tests_child <- function(pkg, files) {
  options(cli.hyperlink = FALSE)
  session <- Sys.getlocale("LC_CTYPE")
  utf8 <- isTRUE(l10n_info()[["UTF-8"]])
  seen <- list()
  now <- "(before the first file)"
  note <- function() {
    if (is.null(seen[[now]])) {
      seen[[now]] <<- list(tests = 0L, in_c = 0L, new = 0L,
                           n = c(success = 0L, failure = 0L, error = 0L, warning = 0L, skip = 0L),
                           skips = character(), ended = FALSE, ctypes = character())
    }
    env <- Sys.getenv("LC_ALL")
    seen[[now]]$ctypes <<- union(seen[[now]]$ctypes, c(Sys.getlocale("LC_CTYPE"), if (env != "C") paste0("LC_ALL=", env)))
  }
  options(fleet.locale_tests_end = function(file) if (!is.null(seen[[file]])) seen[[file]]$ended <<- TRUE)
  watch <- R6::R6Class("LocaleWatch", inherit = testthat::Reporter, public = list(
    start_file = function(name) {
      now <<- name
      note()
    },
    start_test = function(context, test) {
      note()
      seen[[now]]$tests <<- seen[[now]]$tests + 1L
    },
    add_result = function(context, test, result) {
      if (is.null(seen[[now]])) note()
      type <- sub("^expectation_", "", grep("^expectation_", class(result), value = TRUE)[[1L]])
      seen[[now]]$n[[type]] <<- seen[[now]]$n[[type]] + 1L
      if (type == "success" && Sys.getlocale("LC_CTYPE") == "C") seen[[now]]$in_c <<- seen[[now]]$in_c + 1L
      # What testthat says when it had nothing to compare with, and passes.
      if (type == "warning" && grepl("^(Adding new (file )?snapshot|Creating reference|No recorded hash)", conditionMessage(result))) {
        seen[[now]]$new <<- seen[[now]]$new + 1L
      }
      if (type == "skip") {
        # Up to its first line break, as testthat's summary prints it, which
        # is what allowed_skips is compared with after the main check.
        why <- sub("^Reason: ", "", enc2utf8(conditionMessage(result)))
        why <- sub(":?\n(\n|.)*$", "", why)
        seen[[now]]$skips <<- c(seen[[now]]$skips, trimws(gsub("\\s+", " ", why)))
      }
    },
    end_file = function() note()
  ))
  stems <- gsub("([^A-Za-z0-9_-])", "\\\\\\1", sub("[.][Rr]$", "", sub("^test[-_]", "", files)))
  testthat::test_dir(
    "testthat", package = pkg, load_package = "installed",
    filter = paste0("^(", paste(stems, collapse = "|"), ")$"),
    reporter = testthat::MultiReporter$new(reporters = list(testthat::CheckReporter$new(), watch$new())),
    stop_on_failure = FALSE, stop_on_warning = FALSE
  )
  per_file <- function(f) {
    rec <- seen[[f]]
    list(
      file = f, tests = rec$tests, passed = rec$n[["success"]], passed_in_c = rec$in_c,
      new_snapshots = rec$new, failed = rec$n[["failure"]],
      errors = rec$n[["error"]], warnings = rec$n[["warning"]], skipped = rec$n[["skip"]],
      skips = I(rec$skips), ended = rec$ended, ctypes = I(rec$ctypes)
    )
  }
  list(session = session, utf8 = utf8, files = lapply(names(seen), per_file))
}

# The C leg of a package with gate_locale_tests: the named test files (PATHS)
# under LC_ALL=LEG, against the copy of the package the main check installed in
# RCHECK, from a fresh copy of the tests in the tarball that check unpacked.
# The process sees what R CMD check's test run sees: that copy, the run
# library and the image's R libraries, not the tooling library. Returns the
# child's record, and stops when there is none: a child that quits with status
# 0 halfway leaves none, and callr then returns NULL. bin/gate's
# verify_locale_tests() judges the record against .fleet-ci.yml.
locale_tests <- function(leg, paths, rcheck, run_lib) {
  if (length(rcheck) != 1L) stop("the main check left no single .Rcheck directory")
  pkg <- sub("[.]Rcheck$", "", basename(rcheck))
  if (!file.exists(file.path(rcheck, pkg, "DESCRIPTION"))) stop("the main check installed no copy of ", pkg)
  tests <- file.path(rcheck, "00_pkg_src", pkg, "tests")
  if (!dir.exists(file.path(tests, "testthat"))) stop("the checked tarball holds no tests/testthat")
  # Beside that check's own tests/, so ../../<pkg> means the same to a test.
  dir <- file.path(rcheck, paste0("tests-", leg))
  dir.create(dir)
  if (!all(file.copy(list.files(tests, full.names = TRUE), dir, recursive = TRUE))) stop("could not copy the tests to ", dir)
  for (f in file.path(dir, "testthat", basename(paths))) {
    # Another process that runs the file has no such option, and needs none.
    if (file.exists(f)) {
      cat("\nbase::getOption(\"fleet.locale_tests_end\", base::invisible)(\"", basename(f), "\")\n",
          sep = "", file = f, append = TRUE)
    }
  }
  res <- callr::r(
    locale_tests_child, list(pkg = pkg, files = basename(paths)),
    libpath = c(rcheck, run_lib), wd = dir,
    system_profile = FALSE, user_profile = FALSE, show = TRUE,
    env = c(
      callr::rcmd_safe_env(), R_PROFILE_USER = "/dev/null", R_ENVIRON_USER = "/dev/null",
      R_LIBS = paste(c(rcheck, run_lib), collapse = .Platform$path.sep), # for an R process a test starts
      R_LIBS_SITE = "NULL", R_LIBS_USER = "NULL", LC_ALL = leg,
      "_R_CHECK_PACKAGE_NAME_" = pkg, TESTTHAT_IS_CHECKING = "true", TESTTHAT_PARALLEL = "FALSE"
    )
  )
  if (!is.list(res) || is.null(res$files)) stop("the test process ended before its tests did")
  res
}

if (length(legs)) {
  # As t2-locale does: one check per leg under LC_ALL=<leg>, into its own
  # directory, then every locale assertion against that leg's .Rcheck, with
  # the same LC_ALL. bin/gate requires a complete, clean check per leg. A leg
  # whose locale is the main check's own LC_ALL would repeat that check with
  # fewer options (no --as-cran, no vignettes), so it reuses its result and
  # its .Rcheck, and the assertions run against that. The default leg, C,
  # never matches: CHECK_ENV in bin/gate sets C.UTF-8.
  status$legs <- list()
  old_lc <- Sys.getenv("LC_ALL")
  for (leg in legs) {
    t0 <- Sys.time()
    if (identical(leg, old_lc)) {
      say("locale leg LC_ALL=", leg, ": the main check ran under it, reusing its result")
      leg_dir <- check_dir
      rec <- check[intersect(c("error", "exit", "errors", "warnings"), names(check))]
      rec$reused <- TRUE
    } else if (identical(leg, "C") && length(cfg$gate_locale_tests)) {
      say("locale leg LC_ALL=C: only the test files gate_locale_tests names (",
          paste(basename(cfg$gate_locale_tests), collapse = ", "), "), against the main check's installed copy")
      leg_dir <- check_dir
      rec <- tryCatch(
        locale_tests(leg, cfg$gate_locale_tests, Sys.glob(file.path(check_dir, "*.Rcheck")), run_lib),
        error = function(e) list(error = conditionMessage(e))
      )
    } else {
      say("locale leg LC_ALL=", leg)
      leg_dir <- file.path(out, "legs", leg)
      Sys.setenv(LC_ALL = leg)
      lres <- tryCatch(
        fleet_check(
          src, run_lib,
          args = c("--no-manual", "--ignore-vignettes"),
          build_args = c("--no-manual", "--no-build-vignettes"),
          check_dir = leg_dir, error_on = "never",
          env = c(R_LIBS = run_lib, R_LIBS_SITE = "NULL", R_LIBS_USER = "NULL")
        ),
        error = function(e) e
      )
      Sys.setenv(LC_ALL = old_lc)
      rec <- list()
      if (inherits(lres, "error")) {
        rec$error <- conditionMessage(lres)
      } else {
        rec$exit <- as.integer(lres$status)
        rec$errors <- length(lres$errors)
        rec$warnings <- length(lres$warnings)
      }
    }
    rec$seconds <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
    leg_rcheck <- Sys.glob(file.path(leg_dir, "*.Rcheck"))
    leg_log <- file.path(leg_rcheck, "00check.log")
    rec$complete <- length(leg_rcheck) == 1L && file.exists(leg_log) &&
      any(grepl("^Status:", readLines(leg_log, warn = FALSE)))
    rec$assertions <- 0L
    for (cmd in cfg$locale_assertions) {
      run_gate("locale", cmd, run_lib, c(
        paste0("LC_ALL=", leg),
        paste0("FLEET_RCHECK_DIR=", if (length(leg_rcheck) == 1L) leg_rcheck else "")
      ))
      rec$assertions <- rec$assertions + 1L
    }
    status$legs[[leg]] <- rec
  }
}
save_status()
