# A small client for Sonatype Guide's OSS Index compatibility endpoint, which
# the dependency audit in test-security.R calls.
#
# Why a local client: oysteR 0.1.4, the CRAN release, hard-codes the OSS Index
# endpoint, which Sonatype shuts down on 2026-12-31. Guide serves the same v3
# component-report API at `guide_component_report_url` below: the same POST
# body (`{"coordinates": [purl, ...]}`, at most 128 per request), the same
# response, and HTTP Basic auth with the credentials the audit already uses,
# OSSINDEX_USER (the literal `x`) and OSSINDEX_TOKEN (a Guide personal access
# token). Source: help.sonatype.com, "Using Guide Personal Access Tokens with
# OSS Index API Integrations" (SEOR-xrxmvpnd, route B).
#
# The audited packages are the ones oysteR::audit_description() chose:
#
# - the package names in the DESCRIPTION's Depends and Imports (`R` drops out
#   below, as it is not an installed package);
# - their recursive Depends, Imports and LinkingTo closure, from CRAN's
#   available.packages(), so a package that is not on CRAN is a leaf;
# - kept only if installed, and audited at the INSTALLED version, as
#   `pkg:cran/<name>@<version>`. Base and recommended packages are not
#   dropped: oysteR 0.1.4 kept them, and so does this client.
#
# One difference: where a package is installed in more than one library,
# oysteR audited every installed copy, and this client audits one, the copy
# library() would load (guide_installed_version()). A second copy at another
# version, which nothing loads, is no longer audited. Measured 2026-12-01 when
# the client was written, the duplicated copies carried the same versions, so
# the audited purls were identical.
#
# The request building, the dependency closure and the response parsing are
# pure functions, tested offline in test-guide.R; only guide_post() touches
# the network. The parsed report has one row per component and a
# `vulnerabilities` list column, the shape oysteR returned, so
# oss_index_reported() in helper-security.R reads either.
#
# PORTING. This file is self-contained: copy it, and test-guide.R, verbatim
# into another package's tests/testthat/, and call guide_audit_description()
# where the package's test-security.R called oysteR::audit_description().
# .Rbuildignore keeps both out of the built package, so Suggests need not
# name `curl` and `jsonlite`: fleet-ci's audit jobs install rosv, which needs
# both.
#
# rurl's copy differs in guide_post() alone, which sends the request through
# httr2 instead of curl: rurl may not name curl in any dependency field or
# call it from tests/ (tools/curl-zero-gate.R, RURL-cunfohwy). rosv needs httr2
# too, and httr2 reaches curl in turn, as oysteR did through httr.

guide_component_report_url <-
  "https://api.guide.sonatype.com/api/v3/component-report"

# The API's limit on coordinates per request.
guide_batch_size <- 128L

# The package names a DESCRIPTION file lists in `fields`, version constraints
# and whitespace removed, in the order listed.
guide_description_packages <- function(path, fields = c("Depends", "Imports")) {
  dcf <- read.dcf(path)
  values <- dcf[1, intersect(colnames(dcf), fields)]
  entries <- unlist(strsplit(values, ",", fixed = TRUE), use.names = FALSE)
  entries <- trimws(sub("\\(.*$", "", trimws(entries)))
  unique(entries[nzchar(entries)])
}

# The version of `package` that library() would load: from the first library
# on .libPaths() holding it. NA when it is not installed.
guide_installed_version <- function(package) {
  path <- find.package(package, quiet = TRUE)
  if (length(path) == 0L) {
    return(NA_character_)
  }
  unname(read.dcf(file.path(path[1], "DESCRIPTION"), fields = "Version")[1, 1])
}

# The components to audit: `seed` and its recursive Depends, Imports and
# LinkingTo closure in `db` (an available.packages() matrix), kept only where
# `installed_version` finds them installed, at that version. Returns a data
# frame with `package` and `version`, sorted by package.
guide_dependency_closure <- function(
  seed,
  db,
  installed_version = guide_installed_version
) {
  closure <- tools::package_dependencies(
    seed,
    db = db,
    which = c("Depends", "Imports", "LinkingTo"),
    recursive = TRUE
  )
  wanted <- sort(
    unique(c(seed, unlist(closure, use.names = FALSE))),
    method = "radix"
  )
  version <- vapply(wanted, installed_version, character(1), USE.NAMES = FALSE)
  data.frame(
    package = wanted[!is.na(version)],
    version = version[!is.na(version)]
  )
}

# Package URLs for CRAN packages, as the API takes them.
guide_purls <- function(package, version) {
  stopifnot(
    is.character(package),
    is.character(version),
    length(package) == length(version),
    !anyNA(package),
    !anyNA(version)
  )
  sprintf("pkg:cran/%s@%s", package, version)
}

# `x` split into consecutive batches of at most `size` elements.
guide_batches <- function(x, size = guide_batch_size) {
  if (length(x) == 0L) {
    return(list())
  }
  unname(split(x, ceiling(seq_along(x) / size)))
}

# The JSON body for one request. A single coordinate stays an array.
guide_request_body <- function(purls) {
  stopifnot(length(purls) >= 1L, length(purls) <= guide_batch_size)
  as.character(jsonlite::toJSON(list(coordinates = I(purls))))
}

# Stop on any status but 2xx. The message names the credentials and never
# carries their values: nothing here is passed them.
guide_check_status <- function(status, body = "") {
  if (status >= 200L && status < 300L) {
    return(invisible(NULL))
  }
  detail <- switch(
    as.character(status),
    "401" = paste(
      "Sonatype Guide rejected the credentials. Check that OSSINDEX_USER",
      "(the literal `x`) and OSSINDEX_TOKEN (a Sonatype Guide personal",
      "access token) are set and that the token is current."
    ),
    "429" = "Sonatype Guide is rate limiting these requests; retry later.",
    paste("Response body:", substr(body, 1L, 500L))
  )
  stop(
    sprintf(
      "Sonatype Guide component-report returned HTTP %d. %s",
      status,
      detail
    ),
    call. = FALSE
  )
}

# Purls compared ignoring ASCII case: the API may normalize a name's case.
# Versions need nothing more: measured 2026-12-01, Guide echoed hyphenated
# versions (Matrix 1.7-6, lattice 0.23-1) verbatim.
guide_purl_key <- function(purl) {
  chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", purl)
}

# A report entry's `coordinates`, or NA when it has none. Fields are read with
# `[[`, which never partial-matches, so `vulnerabilitiesCount` cannot stand in
# for `vulnerabilities`.
guide_entry_coordinates <- function(entry) {
  coordinates <- if (is.list(entry)) entry[["coordinates"]]
  if (is.character(coordinates) && length(coordinates) == 1L) {
    coordinates
  } else {
    NA_character_
  }
}

# A report entry's advisories. An entry without a `vulnerabilities` array
# stops rather than reading as clean.
guide_entry_vulnerabilities <- function(entry) {
  vulnerabilities <- entry[["vulnerabilities"]]
  if (!is.list(vulnerabilities) || !is.null(names(vulnerabilities))) {
    stop(
      "Sonatype Guide's report for ",
      guide_entry_coordinates(entry),
      " has no `vulnerabilities` array."
    )
  }
  vulnerabilities
}

# One response body parsed against the components it was asked about: a data
# frame with `package`, `version`, `purl` and a `vulnerabilities` list column
# (each element a list of advisories, each with an `id`), one row per
# component, in the order of `components`. A component the response leaves
# out, reports twice, or reports without being asked about stops: each way
# the audit would not cover what it claims to.
guide_parse_report <- function(text, components) {
  report <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  if (!is.list(report) || !is.null(names(report))) {
    stop("Sonatype Guide returned something other than a JSON array.")
  }
  answered <- vapply(report, guide_entry_coordinates, character(1))
  asked <- guide_purl_key(components$purl)
  unasked <- answered[is.na(answered) | !guide_purl_key(answered) %in% asked]
  if (length(unasked) > 0L) {
    stop(
      "Sonatype Guide reported on component(s) not asked about: ",
      toString(unasked)
    )
  }
  keys <- guide_purl_key(answered)
  if (anyDuplicated(keys) > 0L) {
    stop(
      "Sonatype Guide reported more than once on: ",
      toString(unique(answered[duplicated(keys)]))
    )
  }
  where <- match(asked, keys)
  if (anyNA(where)) {
    stop(
      "Sonatype Guide returned no report for: ",
      toString(components$purl[is.na(where)])
    )
  }
  vulnerabilities <- lapply(report[where], guide_entry_vulnerabilities)
  data.frame(
    package = components$package,
    version = components$version,
    purl = components$purl,
    vulnerabilities = I(vulnerabilities)
  )
}

# The one network call: POST `body` with HTTP Basic auth. Returns the status
# and the response text. A non-2xx status is returned, not raised, so that
# guide_check_status() words the failure.
guide_post <- function(body, user, token, url = guide_component_report_url) {
  request <- httr2::request(url)
  request <- httr2::req_body_raw(request, body, type = "application/json")
  request <- httr2::req_headers(request, Accept = "application/json")
  request <- httr2::req_auth_basic(request, user, token)
  request <- httr2::req_timeout(request, 120)
  request <- httr2::req_error(request, is_error = function(response) FALSE)
  response <- httr2::req_perform(request)
  body <- if (httr2::resp_has_body(response)) {
    rawToChar(httr2::resp_body_raw(response))
  } else {
    ""
  }
  Encoding(body) <- "UTF-8"
  list(status = httr2::resp_status(response), body = body)
}

# The CRAN index the closure is resolved against. available.packages() only
# warns when a repository is unreachable and returns no rows, and the closure
# would then shrink silently to the seed packages: a partial audit that still
# passes. An empty index is therefore an error.
guide_check_index <- function(db, repos) {
  if (NROW(db) == 0L) {
    stop(
      "Could not read the CRAN package index from ",
      toString(repos),
      "; refusing to audit only the direct dependencies."
    )
  }
  db
}

# Audit the hard dependencies of the package whose DESCRIPTION is in `dir`
# against Sonatype Guide: the drop-in for oysteR::audit_description(). Returns
# guide_parse_report()'s shape for every component, batch by batch.
guide_audit_description <- function(
  dir,
  fields = c("Depends", "Imports"),
  repos = c(CRAN = "https://cran.rstudio.com"),
  user = Sys.getenv("OSSINDEX_USER"),
  token = Sys.getenv("OSSINDEX_TOKEN")
) {
  seed <- guide_description_packages(file.path(dir, "DESCRIPTION"), fields)
  components <- guide_dependency_closure(
    seed,
    db = guide_check_index(utils::available.packages(repos = repos), repos)
  )
  components$purl <- guide_purls(components$package, components$version)
  rows <- lapply(
    guide_batches(seq_len(nrow(components))),
    function(batch) {
      asked <- components[batch, , drop = FALSE]
      response <- guide_post(guide_request_body(asked$purl), user, token)
      guide_check_status(response$status, response$body)
      guide_parse_report(response$body, asked)
    }
  )
  if (length(rows) == 0L) {
    return(guide_parse_report("[]", components))
  }
  do.call(rbind, rows)
}
