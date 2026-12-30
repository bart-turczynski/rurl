#!/usr/bin/env Rscript
#
# The offline tests of the dependency audits' own code: the Sonatype Guide
# client (test-guide.R) and the OSS Index allow-list
# (test-security-allowlist.R), both in tests/testthat/.
#
#   Rscript scripts/check-audit-tests.R      # from the package root
#
# .Rbuildignore keeps the audit files out of the built package, so
# R CMD check no longer runs these two. The local gate runs them here, as a
# cheap gate of .fleet-ci.yml. The live audits, test-osv.R and
# test-security.R, need the network and run weekly in fleet-ci's osv-audit
# and security-audit jobs, from the source tree.
#
# It runs them in a temporary folder that holds nothing but the audit files
# and DESCRIPTION (for the testthat edition), so neither the package nor its
# other helper and setup files load. It fails on a failed test, on a skip, and
# on a file in which no expectation passed.

tests <- c("test-guide.R", "test-security-allowlist.R")
files <- c(
  "DESCRIPTION",
  file.path(
    "tests",
    "testthat",
    c(
      "helper-guide.R",
      "helper-security.R",
      "fixtures/guide-component-report.json",
      tests
    )
  )
)

root <- tempfile("audit-tests-")
dir.create(file.path(root, "tests", "testthat", "fixtures"), recursive = TRUE)
if (!all(file.copy(files, file.path(root, files)))) {
  stop("missing: ", toString(files[!file.exists(files)]), call. = FALSE)
}

Sys.setenv(TESTTHAT_PARALLEL = "false")
results <- as.data.frame(testthat::test_dir(
  file.path(root, "tests", "testthat"),
  load_package = "none",
  stop_on_failure = FALSE
))
unlink(root, recursive = TRUE)

clean <- vapply(
  tests,
  function(file) {
    rows <- results[results$file == file, ]
    passed <- sum(rows$passed)
    failed <- sum(rows$failed) + sum(rows$error)
    skipped <- sum(rows$skipped)
    cat(sprintf(
      "%s: %d passed, %d failed, %d skipped\n",
      file,
      as.integer(passed),
      as.integer(failed),
      as.integer(skipped)
    ))
    passed > 0 && failed == 0 && skipped == 0
  },
  NA
)
if (!all(clean)) {
  stop("audit tests not clean: ", toString(tests[!clean]), call. = FALSE)
}
