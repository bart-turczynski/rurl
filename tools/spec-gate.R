#!/usr/bin/env Rscript

# The portable-spec gate: cases -> R adapter -> generated reference page.
#
#   Rscript tools/spec-gate.R              # run the cases, check the page
#   Rscript tools/spec-gate.R --write      # run the cases, rewrite the page
#   Rscript tools/spec-gate.R --self-test  # prove both halves can fail
#
# It runs every case in spec/families/ through the R adapter
# (tests/testthat/helper-spec-adapter.R) and then compares spec/REFERENCE.md
# with a fresh rendering. The page is rendered from the cases alone, so it
# states what the standards require, never what rurl returned, and it is
# neither checked nor written while a case fails.
#
# What it does not do: validate the data against spec/schema/, or check the
# expectations against the standards. The first is spec/runner/verify.py
# (Python, a host gate in .fleet-ci.yml); the second is a reviewer's work.
# Needs jsonlite, and pkgload for the two modes that run rurl.

args <- commandArgs(trailingOnly = TRUE)
if (length(setdiff(args, c("--write", "--self-test"))) || length(args) > 1L) {
  stop("usage: Rscript tools/spec-gate.R [--write | --self-test]",
       call. = FALSE)
}
if (!file.exists("spec/suite.json")) {
  stop("run this from the package root", call. = FALSE)
}
PAGE <- "spec/REFERENCE.md"
source("tests/testthat/helper-spec-suite.R")
source("tests/testthat/helper-spec-adapter.R")

# ---- rendering --------------------------------------------------------------

# A value as inline code, spelled as JSON so that null, "" and a control
# character stay distinct. The pipe is escaped for the table.
code <- function(x) {
  text <- if (is.null(x)) {
    "null"
  } else {
    as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  }
  text <- gsub(.SPEC_NUL_STAND_IN, .SPEC_NUL, text, fixed = TRUE)
  paste0("`", gsub("|", "\\|", text, fixed = TRUE), "`")
}

expectation <- function(want, profile) {
  if (want$outcome == "failure") {
    return("parse failure")
  }
  shown <- vapply(names(want$fields), function(f) {
    paste(f, code(want$fields[[f]]))
  }, "")
  left <- setdiff(names(profile$fields), names(want$fields))
  if (length(left)) {
    shown <- c(shown, paste(left, "not asserted"))
  }
  toString(shown)
}

table_rows <- function(header, rows) {
  c(paste0("| ", paste(header, collapse = " | "), " |"),
    paste0("|", strrep("---|", length(header))),
    vapply(rows, function(r) paste0("| ", paste(r, collapse = " | "), " |"),
           ""),
    "")
}

clause_links <- function(suite, rule) {
  paste(unlist(lapply(names(rule$clauses), function(std) {
    src <- suite$sources[[std]]
    sprintf("[%s %s](%s#%s)", src$title, rule$clauses[[std]], src$url,
            rule$clauses[[std]])
  })), collapse = "; ")
}

render_family <- function(suite, family) {
  ev <- family$evidence
  review <- if (is.null(ev$reviewed_by)) {
    "no person has reviewed these expectations yet"
  } else {
    paste("reviewed by", ev$reviewed_by)
  }
  out <- c(
    paste("##", family$title), "", family$scope, "",
    "Not covered:", "", paste("-", unlist(family$exclusions)), "",
    sprintf("Evidence: %s, revision %d, %s, by %s; %s.", ev$basis,
            ev$revision, ev$derived_on, ev$derived_by, review), ""
  )
  for (rule in family$rules) {
    mine <- Filter(function(x) x$rule == rule$id, family$cases)
    out <- c(
      out, sprintf("### `%s`", rule$id), "", rule$obligation, "",
      paste("Clauses:", clause_links(suite, rule)), "",
      table_rows(
        c("Input", "Profile", "Expected", "Why", "Case"),
        lapply(mine, function(x) {
          prof <- suite$profiles[[x$profile]]
          want <- expectation(x$expect, prof)
          if (!is.null(x$reparse)) {
            want <- paste0(want, "; reparsed: ",
                           expectation(x$reparse,
                                       suite$profiles[[prof$reparse]]))
          }
          c(code(x$input$url), paste0("`", x$profile, "`"), want, x$why,
            paste0("`", x$id, "`"))
        })
      )
    )
  }
  c(out, render_contrasts(suite, family))
}

# Inputs that two standards answer under the same operation.
render_contrasts <- function(suite, family) {
  key <- vapply(family$cases, function(x) {
    paste(suite$profiles[[x$profile]]$operation, x$input$url)
  }, "")
  rows <- lapply(unique(key), function(k) {
    same <- family$cases[key == k]
    profs <- lapply(same, function(x) suite$profiles[[x$profile]])
    if (length(unique(vapply(profs, `[[`, "", "standard"))) < 2L) {
      return(NULL)
    }
    answers <- Map(function(x, prof) {
      sprintf("`%s`: %s", x$profile, expectation(x$expect, prof))
    }, same, profs)
    c(code(same[[1L]]$input$url), paste(answers, collapse = "<br>"))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(character(0))
  }
  c("### The same input under both standards", "",
    table_rows(c("Input", "Expected"), rows))
}

render <- function(suite) {
  sources <- unlist(lapply(suite$sources, function(s) {
    sprintf("- [%s](%s), read at [%s](%s) (%s).", s$title, s$url,
            substr(s$revision, 1L, 12L), s$revision_url, s$revision_date)
  }), use.names = FALSE)
  profiles <- lapply(names(suite$profiles), function(p) {
    prof <- suite$profiles[[p]]
    c(paste0("`", p, "`"), prof$operation, prof$summary,
      paste0("`", names(prof$fields), "`", collapse = ", "))
  })
  c(
    "<!-- GENERATED from the cases in spec/families/. Do not edit. -->",
    "<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->", "",
    "# URL behavior reference", "",
    paste("Generated from the conformance cases beside this file. Each row is",
          "a case that an implementation can run; none of it was read from an",
          "implementation. `null` is a component that is absent, `\"\"` one",
          "that is present and empty."),
    "", "Sources:", "", sources, "",
    "Run one case, from this directory:", "", "```sh",
    "python3 runner/verify.py --case CASE --adapter COMMAND", "```", "",
    "## Profiles", "",
    table_rows(c("Profile", "Operation", "Meaning", "Fields"), profiles),
    head_blank(unlist(lapply(suite$families, render_family, suite = suite)))
  )
}

# The page ends with one newline: drop the last table's blank line.
head_blank <- function(lines) {
  if (identical(lines[length(lines)], "")) lines[-length(lines)] else lines
}

# ---- checking ---------------------------------------------------------------

page_bytes <- function(lines) {
  charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n")))
}

page_problem <- function(lines, path) {
  if (!file.exists(path)) {
    return(paste(path, "does not exist"))
  }
  have <- readBin(path, "raw", file.size(path))
  if (identical(have, page_bytes(lines))) NULL else paste(path, "is stale")
}

# The failures of one run, as printable lines.
run_problems <- function(suite, adapter, known_gaps) {
  res <- spec_run(suite, adapter, known_gaps = known_gaps)
  gaps <- res[res$status == "gap", ]
  if (nrow(gaps)) {
    cat(sprintf("spec-gate: GAP (not a pass) %s: %s\n", gaps$id, gaps$note),
        sep = "")
  }
  cat(sprintf(paste("spec-gate: %d case(s): %d check(s) passed, %d failed,",
                    "%d gap(s)\n"),
              length(suite$cases), sum(res$status == "pass"),
              sum(res$status == "fail"), nrow(gaps)))
  bad <- res[res$status == "fail", ]
  sprintf("%s (%s): %s", bad$id, bad$stage, bad$detail)
}

finish <- function(problems) {
  if (length(problems)) {
    cat(paste0("spec-gate: FAIL: ", problems, "\n"), sep = "")
    quit(status = 1L)
  }
  cat("spec-gate: PASS\n")
  quit(status = 0L)
}

suite <- spec_read_suite("spec")

if (identical(args, "--self-test")) {
  bad <- character(0)
  check <- function(bad, label, ok) {
    cat(if (ok) "ok   " else "FAIL ", label, "\n", sep = "")
    if (ok) bad else c(bad, label)
  }
  canned <- spec_canned_adapter(suite)
  collapse <- function(lines) {
    gsub("\"query\":\"\"", "\"query\":null", canned(lines), fixed = TRUE)
  }
  bad <- check(bad, "a correct adapter passes",
               !length(run_problems(suite, canned, character(0))))
  bad <- check(bad, "an empty query reported as absent fails",
               any(grepl("query: expected \"\", observed null",
                         run_problems(suite, collapse, character(0)),
                         fixed = TRUE)))
  page <- render(suite)
  file <- tempfile(fileext = ".md")
  bad <- check(bad, "a missing page fails", length(page_problem(page, file)))
  writeBin(page_bytes(page), file)
  bad <- check(bad, "a fresh page passes", is.null(page_problem(page, file)))
  bad <- check(bad, "two renderings are identical",
               identical(page, render(suite)))
  id <- "presence.whatwg.special.empty-query"
  changed <- suite
  changed$families <- lapply(suite$families, function(family) {
    family$cases <- lapply(family$cases, function(x) {
      if (x$id == id) x$expect$fields["query"] <- list(NULL)
      x
    })
    family
  })
  bad <- check(bad, "a page that predates a changed expectation is stale",
               length(page_problem(render(changed), file)))
  cat("edited by hand\n", file = file, append = TRUE)
  bad <- check(bad, "a hand-edited page is stale",
               length(page_problem(page, file)))
  finish(bad)
}

suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
problems <- run_problems(suite, spec_r_adapter, SPEC_R_KNOWN_GAPS)
if (length(problems)) {
  finish(problems)
}
page <- render(suite)
if (identical(args, "--write")) {
  writeBin(page_bytes(page), PAGE)
  cat("spec-gate: wrote ", PAGE, "\n", sep = "")
  finish(NULL)
}
stale <- page_problem(page, PAGE)
if (length(stale)) {
  stale <- paste0(stale, "; run Rscript tools/spec-gate.R --write")
}
finish(stale)
