# What CRAN runs. All test files together take almost seven minutes of
# processor time, too much for its check (#147). So CRAN runs the files listed
# here, and each other file starts with skip_on_cran(). The gate and every CI
# job that checks the package, but for t2-ascran, set NOT_CRAN and run them all
# (design/ci.md, "What CRAN runs").

# The files that run on CRAN. Add one only if it takes less than two seconds or
# a main feature needs it.
cran_core <- c(
  "accessor-helper", "accessors", "ace-prefix-once",
  "ace-presentation-decode", "adding-options", "ascii-case-leading-bom",
  "assumed-scheme-slashes", "browser-fixer", "browser-rfc3986-file-row",
  "cache-transparency", "capability-manifest", "case-subdomain-leading-bom",
  "clean-twice", "clean-url-dots-only-host", "clean-url-kept-query",
  "clean-url-on-request", "clean-url-port-strip-default",
  "cleaning-tld-source", "common-option-names", "cran-core",
  "credential-handling", "decode-makes-no-triplet",
  "diagnostics-ignored-label", "diagnostics-mailto-authority",
  "domain-identity-columns", "domain-invalid-ace-label", "eligibility-matrix",
  "email-diagnostics", "encoding-fixtures", "engine-per-request",
  "external-url-vectors", "file-drive-letter-root", "fragment-empty-present",
  "ftps-web-acceptance", "g4-coverage-negatives", "g4-state-presence",
  "general-acceptance", "general-clean-url-dot-segments",
  "general-path-no-collapse", "get-subdomain-leading-bom",
  "host-cleaning-encoded-suffix", "host-cleaning-scope",
  "host-delimiter-lookalikes", "host-depends-on-parser",
  "host-encoding-unicode-rfc3986", "host-joined-by-nfc",
  "host-mapped-before-encoding", "host-parsers", "host-percent-linear",
  "host-policy", "host-port-query-fragment", "host-to-unicode",
  "host-upper-reversible", "hostile-input-contracts",
  "index-page-keeps-slash", "index-page-names",
  "index-page-strip-dot-segments", "inferred-scheme-backslash", "inner-login",
  "input-and-option-checks", "input-boundary", "input-name-handling",
  "ipv6-diagnostics", "latin1-input", "leading-bom-sweep",
  "linear-string-paths", "mailto-parse-verdict", "mailto-split-linear",
  "mailto-undecodable-user", "missing-scheme", "noncompliant-url",
  "offsets-parse-state", "offsets-resolve", "old-options", "one-bad-element",
  "options", "p1-2-authority-state", "parse-cache-long-key", "parse-phases",
  "parse-serializers", "parse-state", "parse-state-cache", "parse-verdicts",
  "parse-web-byte-table", "path-column-dials-sudxboym",
  "path-encode-additive-dbyavcjt", "path-invalid-utf8-yarkccco",
  "path-never-names-host", "pct-decode-keep-nul", "percent-coding",
  "phases-last-at-linear", "profile-case", "profile-governed-knobs",
  "profile-standard-override-wvqchweq", "psl-parity", "psl-use-cache",
  "punycoder-host-probe-characterization", "query-clean-url",
  "query-decode-reserved-utkkuuaz", "query-empty-present-qvbkrrbm",
  "query-engine", "query-list-valid-utf8", "query-param-summary",
  "query-stray-percent", "raw-line-separators", "raw-path", "require-scheme",
  "resolve-file-ref-bom", "resolve-operand-shapes", "resolve-refused-base",
  "resolve-url", "resolve-whatwg-base-parsed", "resolve-whatwg-base-strip",
  "resolve-whatwg-decode-bom", "resolve-whatwg-scheme-ref",
  "resolve-whole-address", "rfc-syntax-host-escapes",
  "rfc3986-appendix-b-oracle", "rfc3986-grammar", "rfc3986-ip-literal-case",
  "rfc3986-ipvfuture-zniwbsdh", "rfc3986-linear-grammar",
  "rfc3986-source-record", "rfc3986-strict-ascii",
  "rfc3986-userinfo-triplet-case", "row-facts", "rurl-coverage",
  "scheme-acceptance", "scheme-policy",
  "serialize-fsss", "serialize-network-path", "serialize-rfc-source-port",
  "serialize-url", "spec-suite", "spelling-aliases",
  "split-authority-bracket-tail", "stringi-bool-key-query",
  "stringi-bool-state-diag", "stringi-closeout-calls",
  "stringi-closeout-guards", "strings-base", "subdomain-levels-root-dot",
  "substring-long-input", "tidy-url", "time-limit", "tracker-names",
  "unicode-host-leading-bom", "url-diagnostics", "url-join", "url-key",
  "url-key-join-api", "url-key-leading-bom", "url-key-serialized-identity",
  "url-key-whatwg-query", "url-profiles", "url-readings",
  "url-standard-authority", "url-standard-backslash",
  "url-standard-case-handling", "url-standard-conformance",
  "url-standard-dns-uts46", "url-standard-empty-label", "url-standard-file",
  "url-standard-forbidden-host", "url-standard-host",
  "url-standard-path-encoding-orthogonal", "url-standard-path-rfc",
  "url-standard-path-whatwg", "url-standard-port-handling",
  "url-standard-scaffold", "url-standard-scheme-class",
  "url-standard-userinfo-case", "url-standard-uts46-separators",
  "url-standard-whatwg-ipv4", "uts46-transcription-pin", "vignette-checked",
  "web-acceptance-hostless", "whatwg-ace-label-mixed-host",
  "whatwg-encoder-vectorized", "whatwg-file-ipv6-host", "whatwg-long-labels",
  "whatwg-pqf-triplet-case", "wpt-base-relative", "wpt-full-suite",
  "ws-wss-inertness", "www-added", "www-registered-domain", "zzz"
)

# The dependency audits and their tests, which .Rbuildignore keeps out of the
# built package. The source tree has them.
audits <- c("guide", "osv", "security", "security-allowlist")

test_that("each test file is in CRAN's short set or skipped there", {
  # The names that testthat takes for test files.
  files <- list.files(test_path(), "^test.*[.][Rr]$")
  skipped <- vapply(test_path(files), function(file) {
    first <- parse(file, keep.source = FALSE, encoding = "UTF-8")[1L]
    identical(first, expression(skip_on_cran()))
  }, NA)
  runs <- sub("^test[-_]?(.*)[.][Rr]$", "\\1", files[!skipped])
  expect_setequal(base::setdiff(runs, audits), cran_core)
})

test_that("a CI job runs every test file", {
  # Empty outside GitLab CI. The gate fails on any skip "On CRAN" by itself.
  few <- Sys.getenv("CI_JOB_NAME") %in% c("", "t2-ascran")
  expect_true(few || identical(Sys.getenv("NOT_CRAN"), "true"))
})

# --- One look at what only the skipped files test in full ---------------------

test_that("keys sort, join and print without showing the URL", {
  key <- get_url_key(c("http://b.example/", "http://u:pw@a.example/", ""))
  expect_identical(order(key), c(2L, 1L, 3L))
  expect_identical(c(key[1], key[2:3]), key)
  moved <- key
  moved[1:2] <- key[2:1]
  expect_identical(moved, key[c(2, 1, 3)])
  expect_identical(data.frame(key = key)$key, key)
  printed <- capture.output(print(key))
  expect_match(printed, "<non-keyable: empty-input>", all = FALSE)
  expect_false(any(grepl("pw|example", printed)))
})

test_that("format_url() hides a login", {
  shown <- format_url("https://jane:secret@example.com/a")
  expect_match(shown, "@example.com/a", fixed = TRUE)
  expect_false(grepl("jane|secret", shown))
})
