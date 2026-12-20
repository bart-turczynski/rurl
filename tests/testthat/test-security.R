# OSS Index dependency vulnerability audit (Sonatype Guide).
#
# `guide_audit_description()` (helper-guide.R) resolves the installed
# DESCRIPTION and audits rurl's hard dependencies against Sonatype Guide's OSS
# Index compatibility endpoint. Until SEOR-xrxmvpnd this file called
# oysteR::audit_description(), whose CRAN release (0.1.4) is fixed to the OSS
# Index endpoint Sonatype shuts down on 2026-12-31; the helper builds the same
# set of components. It is a network test that requires the credentials
# OSSINDEX_USER / OSSINDEX_TOKEN (a Guide personal access token): the API
# rejects unauthenticated requests with HTTP 401. Every reported advisory must
# have a disposition in helper-security.R; that file states the three rules
# this test enforces.
#
# Scope: hard dependencies only -- `Depends` + `Imports`, never `Suggests`.
#
# The audit once ran through `oysteR::expect_secure()`, which audits `Depends`
# + `Imports` + `Suggests`, and `Suggests` drags in the recursive dependency
# trees of the dev tooling -- including oysteR's own, which reaches an HTTP
# transfer library through httr. So the gate was failing on a vulnerability in
# the auditor rather than in anything a user of this package installs.
#
# Measured 2026-09-10, same machine and credentials: the Suggests-inclusive
# scope audits 89 packages here and reports one of them vulnerable, while
# `Depends` + `Imports` audits 9 and reports none -- the flagged package is
# absent from rurl's hard dependency tree entirely. RURL-mafkcwnu carries the
# advisory identifiers and the measurement. Re-measured 2026-09-24: `Depends` +
# `Imports` audits 10 packages and reports none.
#
# A package's security posture is what it makes users install, so the audit
# passes the narrower `fields`, and names the CRAN mirror whose metadata
# expands the closure (`repos`).
#
# WHERE THIS RUNS, AND WHY THE PRECONDITIONS ARE NOT ALWAYS SKIPS.
#
# Everywhere ordinary -- a local `testthat::test_local()`, a plain
# `R CMD check --as-cran` -- a missing precondition is a skip. That is right:
# a developer without OSS Index credentials is not a security regression.
#
# In a job that exists to run this audit, it is not right: a job without
# credentials would skip, report success, and have audited nothing -- the
# failure `PUNY-rsxtbbln` records in punycoder. A green job that audited
# nothing is worse than no job, because it answers a question it was never
# asked. So under OSSINDEX_AUDIT_REQUIRED=true every precondition below becomes
# a hard failure with a message naming what is missing.
#
# That job is fleet-ci's `security-audit`, in T2 (the weekly `deep-check`
# schedule) and T3: the template sets OSSINDEX_AUDIT_REQUIRED=true there and
# nowhere else, and drops OSSINDEX_USER / OSSINDEX_TOKEN in every other job
# that runs the suite with NOT_CRAN=true (the T2 check legs, `t2-locale`,
# `x-check-idn2`), so those reach the credential skip and never call OSS
# Index.
#
# NOT IN THE LOCAL GATE. The gate runs with NOT_CRAN=true, so `skip_on_cran()`
# does not fire there -- and `~/.Renviron` puts the credentials in scope
# inside R; a new upstream advisory once blocked an unrelated push this way
# (2026-09-09). `.fleet-ci.yml`'s `exclude_tests` drops this file from the
# gate's R CMD check, and `tools/check-locale-tests.R` leaves it out
# (SEOR-fftbjnpl). The offline allow-list tests are in
# test-security-allowlist.R, which the gate does run. Run this audit by hand
# with `testthat::test_local(filter = "^security$")`; add
# `OSSINDEX_AUDIT_REQUIRED=true` to make a missing precondition fail.

test_that("hard dependencies report only allow-listed OSS Index advisories", {
  # A job that exists to run this audit. A precondition it cannot meet is a
  # failure there, never a skip -- see the header.
  required <- identical(Sys.getenv("OSSINDEX_AUDIT_REQUIRED"), "true")
  no_credentials <- Sys.getenv("OSSINDEX_USER") == "" ||
    Sys.getenv("OSSINDEX_TOKEN") == ""

  # The client's packages: httr2, not curl, which rurl may not name
  # (helper-guide.R).
  client <- c("httr2", "jsonlite")

  if (required) {
    missing <- client[!vapply(client, requireNamespace, NA, quietly = TRUE)]
    if (length(missing) > 0) {
      stop(
        "OSSINDEX_AUDIT_REQUIRED is set but the audit client's packages ",
        "are not installed (",
        toString(missing),
        "), so this run cannot ",
        "audit anything. Install them or unset the flag; do not let the run ",
        "report success."
      )
    }
    if (no_credentials) {
      stop(
        "OSSINDEX_AUDIT_REQUIRED is set but OSSINDEX_USER / OSSINDEX_TOKEN ",
        "are absent, so Sonatype Guide would reject every request with HTTP ",
        "401 and this run would report success having audited nothing. Set ",
        "both (in ~/.Renviron locally, or as CI/CD variables in a pipeline)."
      )
    }
    # Deliberately no skip_if_offline() on this path: a network the run cannot
    # reach is the same vacuous green as a credential it does not have, so let
    # the audit attempt the call and fail on the transport error.
  } else {
    skip_on_cran()
    for (package in client) {
      skip_if_not_installed(package)
    }
    skip_if_offline()
    skip_if(
      no_credentials,
      "OSS Index credentials (OSSINDEX_USER / OSSINDEX_TOKEN) not set"
    )
  }

  audit <- guide_audit_description(
    dirname(system.file("DESCRIPTION", package = "rurl")),
    fields = c("Depends", "Imports"),
    repos = c(CRAN = "https://cran.rstudio.com")
  )
  found <- oss_index_reported(audit)
  findings <- oss_index_rule_findings(found, oss_index_allowlist)

  # An audit that resolved nothing is not a clean audit. Without this an empty
  # result satisfies rules A and B vacuously, which is the same green-on-
  # nothing failure the credential guard above exists to stop.
  expect_gt(nrow(audit), 0)

  # Rule A -- an advisory reported and not allow-listed.
  expect_equal(findings$unexpected, character())

  # Rule B -- an allow-listed advisory no longer reported. The list may not
  # over-permit, so a row that has outlived its justification fails here.
  expect_equal(findings$stale, character())

  # Rule C -- drift warns, never fails. See helper-security.R.
  oss_index_warn_drift(found, oss_index_allowlist)
})
