# Offline tests of the Sonatype Guide client in helper-guide.R. The live call
# is test-security.R's audit test; nothing here touches the network.
#
# fixtures/guide-component-report.json is made up: the packages, advisories,
# scores, texts and links in it are invented. It has the fields and types of a
# component report. The first package has two advisories, the others none, and
# the third has no description, as for a name the service doesn't know.

guide_fixture <- function() {
  paste(
    readLines(test_path("fixtures", "guide-component-report.json")),
    collapse = "\n"
  )
}

guide_fixture_components <- function() {
  components <- data.frame(
    package = c("madeup1", "madeup2", "madeup3"),
    version = c("1.2.3", "4.5.0", "0.0.1")
  )
  components$purl <- guide_purls(components$package, components$version)
  components
}

test_that("the client targets Guide's compatibility endpoint", {
  expect_equal(
    guide_component_report_url,
    "https://api.guide.sonatype.com/api/v3/component-report"
  )
})

test_that("purls name CRAN packages at their versions", {
  expect_equal(
    guide_purls(c("curl", "R6"), c("8.1.0", "2.6.1")),
    c("pkg:cran/curl@8.1.0", "pkg:cran/R6@2.6.1")
  )
  expect_equal(guide_purls(character(), character()), character())
  expect_error(guide_purls("curl", NA_character_))
  expect_error(guide_purls("curl", c("8.1.0", "8.0.0")))
})

test_that("requests are batched at 128 coordinates", {
  expect_equal(guide_batch_size, 128L)
  expect_equal(guide_batches(character()), list())
  expect_equal(lengths(guide_batches(seq_len(128))), 128L)
  expect_equal(lengths(guide_batches(seq_len(129))), c(128L, 1L))
  expect_equal(lengths(guide_batches(seq_len(300))), c(128L, 128L, 44L))
  expect_equal(unlist(guide_batches(seq_len(300))), seq_len(300))
})

test_that("the request body is a coordinates array, even for one purl", {
  skip_if_not_installed("jsonlite")
  expect_equal(
    guide_request_body("pkg:cran/curl@8.1.0"),
    '{"coordinates":["pkg:cran/curl@8.1.0"]}'
  )
  expect_equal(
    guide_request_body(c("pkg:cran/curl@8.1.0", "pkg:cran/R6@2.6.1")),
    '{"coordinates":["pkg:cran/curl@8.1.0","pkg:cran/R6@2.6.1"]}'
  )
  expect_error(guide_request_body(character()))
  expect_error(guide_request_body(rep("pkg:cran/x@1", 129)))
})

test_that("the seed is the Depends and Imports names, constraints dropped", {
  path <- tempfile()
  writeLines(
    c(
      "Package: demo",
      "Depends: R (>= 4.1.0)",
      "Imports:",
      "    alpha (>= 1.0),",
      "    beta,",
      "    gamma(>= 2)",
      "Suggests: delta",
      "LinkingTo: epsilon"
    ),
    path
  )
  expect_equal(
    guide_description_packages(path),
    c("R", "alpha", "beta", "gamma")
  )
  expect_equal(guide_description_packages(path, "Suggests"), "delta")
  unlink(path)
})

test_that("the closure follows Depends, Imports, LinkingTo, not Suggests", {
  db <- matrix(
    c(
      "alpha",
      "1.0",
      NA,
      "beta",
      NA,
      NA,
      "beta",
      "2.0",
      "R (>= 4.0)",
      NA,
      "gamma",
      NA,
      "gamma",
      "3.0",
      NA,
      "eta",
      NA,
      NA,
      "delta",
      "4.0",
      NA,
      NA,
      NA,
      NA,
      "eta",
      "5.0",
      NA,
      NA,
      NA,
      NA
    ),
    ncol = 6,
    byrow = TRUE,
    dimnames = list(
      NULL,
      c("Package", "Version", "Depends", "Imports", "LinkingTo", "Suggests")
    )
  )
  db[db[, "Package"] == "alpha", "Suggests"] <- "delta"
  rownames(db) <- db[, "Package"]
  installed <- c(
    alpha = "1.0",
    beta = "2.0",
    gamma = "3.1",
    delta = "4.0",
    offcran = "0.1",
    utils = "4.6.2"
  )
  installed_version <- \(package) unname(installed[package])

  # `R` is not installed, so it drops out, as does eta; a package off CRAN is
  # a leaf kept at its installed version; a base package is kept; gamma is
  # audited at its installed version, not CRAN's; delta, only suggested, is
  # not audited.
  expect_equal(
    guide_dependency_closure(
      c("R", "alpha", "offcran", "utils"),
      db,
      installed_version
    ),
    data.frame(
      package = c("alpha", "beta", "gamma", "offcran", "utils"),
      version = c("1.0", "2.0", "3.1", "0.1", "4.6.2")
    )
  )
})

test_that("an empty CRAN index fails loudly instead of shrinking the audit", {
  empty <- matrix(
    character(0),
    nrow = 0L,
    ncol = 2L,
    dimnames = list(NULL, c("Package", "Version"))
  )
  expect_error(
    guide_check_index(empty, c(CRAN = "https://cran.example")),
    "Could not read the CRAN package index from https://cran.example"
  )
  expect_error(
    guide_check_index(NULL, "https://cran.example"),
    "refusing to audit only the direct dependencies"
  )
  db <- matrix(
    c("curl", "8.1.0"),
    nrow = 1L,
    dimnames = list("curl", c("Package", "Version"))
  )
  expect_identical(guide_check_index(db, "https://cran.example"), db)
})

test_that("installed versions are read from the library that would load", {
  expect_equal(
    guide_installed_version("testthat"),
    as.character(utils::packageVersion("testthat"))
  )
  expect_equal(guide_installed_version("notapkgxyz"), NA_character_)
})

test_that("a report parses to one row per component", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  audit <- guide_parse_report(guide_fixture(), components)
  expect_equal(audit$package, components$package)
  expect_equal(audit$version, components$version)
  expect_equal(lengths(audit$vulnerabilities), c(2L, 0L, 0L))

  # Many advisories, and none, flatten to oss_index_reported()'s shape.
  expect_equal(
    oss_index_reported(audit),
    data.frame(
      package = "madeup1",
      version = "1.2.3",
      id = c("CVE-0000-1001", "CVE-0000-1002")
    )
  )
})

test_that("zero and one advisories flatten too", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  report <- jsonlite::fromJSON(guide_fixture(), simplifyVector = FALSE)

  clean <- report
  clean[[1]]$vulnerabilities <- list()
  audit <- guide_parse_report(
    jsonlite::toJSON(clean, auto_unbox = TRUE),
    components
  )
  expect_equal(
    oss_index_reported(audit),
    data.frame(package = character(), version = character(), id = character())
  )

  one <- report
  one[[1]]$vulnerabilities <- one[[1]]$vulnerabilities[1]
  audit <- guide_parse_report(
    jsonlite::toJSON(one, auto_unbox = TRUE),
    components
  )
  expect_equal(
    oss_index_reported(audit),
    data.frame(
      package = "madeup1",
      version = "1.2.3",
      id = "CVE-0000-1001"
    )
  )
})

test_that("the report is matched by purl, in any order and case", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  report <- jsonlite::fromJSON(guide_fixture(), simplifyVector = FALSE)
  report <- rev(report)
  report[[3]]$coordinates <- "pkg:cran/MADEUP1@1.2.3"
  audit <- guide_parse_report(
    jsonlite::toJSON(report, auto_unbox = TRUE),
    components
  )
  expect_equal(audit$package, components$package)
  expect_equal(lengths(audit$vulnerabilities), c(2L, 0L, 0L))
})

test_that("a report that misses or adds a component fails loudly", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  report <- jsonlite::fromJSON(guide_fixture(), simplifyVector = FALSE)

  expect_error(
    guide_parse_report(
      jsonlite::toJSON(report[1:2], auto_unbox = TRUE),
      components
    ),
    "no report for: pkg:cran/madeup3@0.0.1",
    fixed = TRUE
  )
  expect_error(
    guide_parse_report(guide_fixture(), components[1:2, ]),
    "not asked about: pkg:cran/madeup3@0.0.1",
    fixed = TRUE
  )
  expect_error(
    guide_parse_report('{"code": 401}', components),
    "other than a JSON array",
    fixed = TRUE
  )
})

test_that("a component reported twice fails loudly, whatever the case", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  report <- jsonlite::fromJSON(guide_fixture(), simplifyVector = FALSE)

  # A clean second entry must not hide, or be hidden by, the first.
  twice <- c(report, report[1])
  twice[[4]]$vulnerabilities <- list()
  expect_error(
    guide_parse_report(jsonlite::toJSON(twice, auto_unbox = TRUE), components),
    "more than once on: pkg:cran/madeup1@1.2.3",
    fixed = TRUE
  )

  twice[[4]]$coordinates <- "pkg:cran/MADEUP1@1.2.3"
  expect_error(
    guide_parse_report(jsonlite::toJSON(twice, auto_unbox = TRUE), components),
    "more than once on: pkg:cran/MADEUP1@1.2.3",
    fixed = TRUE
  )
})

test_that("an entry without a vulnerabilities array fails loudly", {
  skip_if_not_installed("jsonlite")
  components <- guide_fixture_components()
  report <- jsonlite::fromJSON(guide_fixture(), simplifyVector = FALSE)
  parse <- function(report) {
    guide_parse_report(jsonlite::toJSON(report, auto_unbox = TRUE), components)
  }
  message <- "report for pkg:cran/madeup1@1.2.3 has no `vulnerabilities` array"

  absent <- report
  absent[[1]]$vulnerabilities <- NULL
  expect_error(parse(absent), message, fixed = TRUE)

  # `$` would partial-match this field; `[[` does not.
  count <- absent
  count[[1]]$vulnerabilitiesCount <- 2L
  expect_error(parse(count), message, fixed = TRUE)

  scalar <- report
  scalar[[1]]$vulnerabilities <- "none"
  expect_error(parse(scalar), message, fixed = TRUE)

  object <- report
  object[[1]]$vulnerabilities <- list(id = "CVE-0000-1001")
  expect_error(parse(object), message, fixed = TRUE)
})

test_that("no components parse to an empty report", {
  skip_if_not_installed("jsonlite")
  none <- data.frame(
    package = character(),
    version = character(),
    purl = character()
  )
  audit <- guide_parse_report("[]", none)
  expect_equal(nrow(audit), 0L)
  expect_equal(nrow(oss_index_reported(audit)), 0L)
})

test_that("a non-2xx status fails loudly, naming the credentials", {
  expect_null(guide_check_status(200L, "[]"))
  expect_error(
    guide_check_status(401L, ""),
    "HTTP 401.*OSSINDEX_USER.*OSSINDEX_TOKEN"
  )
  expect_error(guide_check_status(429L, ""), "HTTP 429.*rate limiting")
  expect_error(
    guide_check_status(500L, "upstream down"),
    "HTTP 500. Response body: upstream down",
    fixed = TRUE
  )
  expect_error(guide_check_status(302L, ""), "HTTP 302")
})
