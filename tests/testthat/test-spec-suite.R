# The portable URL cases (spec/) through the R adapter, and the proof that the
# instruments fail when they should. The cases own the expected values; this
# file asserts none of its own about URLs. `spec` here is a link to the
# repository's spec/, which R CMD build replaces with the files themselves.

skip_if_not_installed("jsonlite")

suite <- spec_read_suite(test_path("spec"))
canned <- spec_canned_adapter(suite)

# An adapter whose answers ALTER(lines) damages.
damaged <- function(alter) function(lines) alter(canned(lines))
collapse_query <- damaged(function(x) {
  gsub("\"query\":\"\"", "\"query\":null", x, fixed = TRUE)
})

failed <- function(res, stage = "case") {
  res$id[res$status == "fail" & res$stage == stage]
}

# The parse cases that expect an empty query, by the scheme they use.
empty_query_cases <- function(prefix) {
  hit <- vapply(suite$cases, function(x) {
    identical(x$expect$fields$query, "") && startsWith(x$input$url, prefix) &&
      grepl("^[a-z0-9]+://[^?#]", x$input$url)
  }, logical(1))
  names(suite$cases)[hit]
}

test_that("the R adapter meets every case, with its declared gaps", {
  res <- spec_run(suite, spec_r_adapter, known_gaps = SPEC_R_KNOWN_GAPS)
  expect_identical(res$detail[res$status == "fail"], character(0))
  expect_setequal(res$id[res$status == "gap"], SPEC_R_KNOWN_GAPS)
  expect_identical(res$note[res$id == "parse-port-005"],
                   "port-out-of-integer-range")
  # Both parsers were observed; a suite on one route proves nothing about the
  # other.
  expect_setequal(
    unique(res$note[startsWith(res$note, "route:")]),
    c("route: general", "route: web")
  )
})

test_that("a web parser that collapses empty to absent fails", {
  web <- .parse_web_url_one
  local_mocked_bindings(.parse_web_url_one = function(...) {
    out <- web(...)
    kinds <- intersect(c("query_kind", "fragment_kind"), names(out))
    out[kinds] <- lapply(out[kinds], sub, pattern = "empty",
                         replacement = "absent")
    out
  })
  res <- spec_run(suite, spec_r_adapter, known_gaps = SPEC_R_KNOWN_GAPS)
  expect_true(all(empty_query_cases("https://") %in% failed(res)))
  expect_false(any(empty_query_cases("foo:") %in% failed(res)))
  # Every serialization is still the right string; only its reparse shows it.
  expect_false(any(grepl("serialize", failed(res), fixed = TRUE)))
  expect_true("presence.whatwg.serialize.special.both-empty" %in%
                failed(res, "reparse"))
})

test_that("the general parser's own kinds are what the adapter reports", {
  general <- .general_parse_vec
  local_mocked_bindings(.general_parse_vec = function(...) {
    out <- general(...)
    out$query_kind <- sub("empty", "absent", out$query_kind, fixed = TRUE)
    out
  })
  res <- spec_run(suite, spec_r_adapter, known_gaps = SPEC_R_KNOWN_GAPS)
  expect_true(all(empty_query_cases("foo:") %in% failed(res)))
})

test_that("the verifier gives the listed result for every shared fault", {
  # spec/runner/verify.py --self-test runs the same list.
  expect_identical(as.character(spec_fault_problems(test_path("spec"))),
                   character(0))
})

test_that("a response line is text, never the name of a file to open", {
  # A bare name: a slash outside a string is refused for its own sake.
  withr::local_dir(withr::local_tempdir())
  first <- damaged(function(x) {
    writeLines(x[1L], "answer.json")
    c("answer.json", x[-1L])
  })
  expect_error(spec_run(suite, first), "malformed response")
  # Bytes that are not UTF-8 have no spelling in the shared JSON file.
  latin <- damaged(function(x) c("{\"wire\":\"\xe9\"}", x[-1L]))
  expect_error(spec_run(suite, latin), "not UTF-8")
})

test_that("a missing field, a skipped case and an empty selection all fail", {
  expect_identical(unique(spec_run(suite, canned)$status), "pass")
  expect_true(all(empty_query_cases("https://") %in%
                    failed(spec_run(suite, collapse_query))))

  unobserved <- damaged(function(x) {
    gsub("\"query\":(null|\"[^\"]*\"),", "", x)
  })
  res <- spec_run(suite, unobserved)
  expect_true(any(grepl("query: not observed", res$detail, fixed = TRUE)))

  skipped <- damaged(function(x) {
    sub(",\"outcome\".*$", ",\"outcome\":\"unsupported\"}", x)
  })
  expect_false(any(spec_run(suite, skipped)$status == "pass"))

  gap <- names(suite$cases)[[1L]]
  expect_identical(failed(spec_run(suite, canned, known_gaps = gap)), gap)
  expect_error(spec_run(suite, canned, cases = character(0)), "empty")
  expect_error(spec_run(suite, canned, cases = "no.such"), "no case has")
})

test_that("U+0000 reaches the adapter as an escape and is never cut short", {
  log <- new.env()
  spy <- function(lines) {
    log$sent <- lines
    canned(lines)
  }
  spec_run(suite, spy, cases = "presence.whatwg.special.nul-after-delimiter")
  sent <- log$sent
  expect_true(.spec_has_nul(sent))
  expect_match(spec_r_adapter(sent), "\"outcome\":\"unrepresentable\"",
               fixed = TRUE)
  expect_false(.spec_has_nul("{\"url\":\"foo:x\\\\u0000\"}"))
})

test_that("observing presence leaves the web parser's own answer alone", {
  urls <- c("http://h/x", "http://h/x?", "http://h/x#", "http://h/x?#",
            "http://h/x?q#f")
  rules <- .WEB_READING_RULES$whatwg
  plain <- lapply(urls, .parse_web_url_one, rules)
  seen <- lapply(urls, .parse_web_url_one, rules, observe_presence = TRUE)
  kinds <- c("query_kind", "fragment_kind")
  expect_false(any(kinds %in% unlist(lapply(plain, names))))
  expect_identical(lapply(seen, function(x) x[setdiff(names(x), kinds)]),
                   plain)
  expect_identical(vapply(seen, `[[`, "", "query_kind"),
                   c("absent", "empty", "absent", "empty", "present"))
  expect_identical(vapply(seen, `[[`, "", "fragment_kind"),
                   c("absent", "absent", "empty", "empty", "present"))
  # A failed parse has nothing to observe.
  expect_null(.parse_web_url_one("http://?#", rules, observe_presence = TRUE))
})
