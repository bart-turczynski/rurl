#!/usr/bin/env Rscript

# The portable-spec gate: cases -> R adapter -> generated reference pages.
#
#   Rscript tools/spec-gate.R              # run the cases, check the pages
#   Rscript tools/spec-gate.R --write      # run the cases, rewrite the pages
#   Rscript tools/spec-gate.R --self-test  # prove both halves can fail
#
# It runs every case in spec/families/ through the R adapter
# (tests/testthat/helper-spec-adapter.R) and then compares each family's
# REFERENCE.md with a fresh rendering. A page is rendered from the cases
# alone, so it states what the standards require, never what rurl returned,
# and no page is checked or written while a case fails. There is one page per
# family, so two families never edit the same one.
#
# Reading the suite validates it against spec/schema/. What this does not do is
# check the expectations against the standards: that is a reviewer's work. The
# independent verifier is spec/runner/verify.py (a host gate in .fleet-ci.yml).
# Needs jsonlite, and pkgload for the two modes that run rurl.

args <- commandArgs(trailingOnly = TRUE)
if (length(setdiff(args, c("--write", "--self-test"))) || length(args) > 1L) {
  stop("usage: Rscript tools/spec-gate.R [--write | --self-test]",
       call. = FALSE)
}
if (!file.exists("spec/suite.json")) {
  stop("run this from the package root", call. = FALSE)
}
page_path <- function(family) {
  file.path("spec", "families", family$family, "REFERENCE.md")
}
source("tests/testthat/helper-spec-suite.R")
source("tests/testthat/helper-spec-adapter.R")

# ---- rendering --------------------------------------------------------------

# A value as inline code, spelled as JSON so that null, "" and a control
# character stay distinct. The pipe is escaped for the table, and a grave
# accent, which would end the code, is written as its JSON escape.
code <- function(x) {
  text <- if (is.null(x)) {
    "null"
  } else {
    as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  }
  text <- gsub(.SPEC_NUL_STAND_IN, .SPEC_NUL, text, fixed = TRUE)
  text <- gsub("`", "\\u0060", text, fixed = TRUE)
  paste0("`", gsub("|", "\\|", text, fixed = TRUE), "`")
}

# ASSERTED is every field the family's cases assert: a field the family never
# asserts belongs to another one, and is not worth a word in each row.
expectation <- function(want, profile, asserted) {
  if (want$outcome == "failure") {
    return("parse failure")
  }
  shown <- vapply(names(want$fields), function(f) {
    paste(f, code(want$fields[[f]]))
  }, "")
  left <- setdiff(intersect(names(profile$fields), asserted),
                  names(want$fields))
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

asserted_fields <- function(family) {
  unique(unlist(lapply(family$cases, function(x) {
    c(names(x$expect$fields), names(x$reparse$fields))
  })))
}

render_input <- function(input) {
  if (is.null(input$base)) return(code(input$url))
  paste(code(input$url), "<br>Base", code(input$base))
}

render <- function(suite, family) {
  asserted <- asserted_fields(family)
  ev <- family$evidence
  review <- if (is.null(ev$reviewed_by)) {
    "no person has reviewed these expectations yet"
  } else {
    paste("reviewed by", ev$reviewed_by)
  }
  out <- c(
    "<!-- GENERATED from family.json and cases.jsonl. Do not edit. -->",
    "<!-- Rewrite it with: Rscript tools/spec-gate.R --write -->", "",
    paste("#", family$title), "", family$scope, "",
    paste("Each row is a case that an implementation can run; none of it was",
          "read from an implementation. `null` is a component that is absent,",
          "`\"\"` one that is present and empty. The format is in",
          "[the suite's README](../../README.md)."),
    "", "Not covered:", "", paste("-", unlist(family$exclusions)), "",
    sprintf("Evidence: %s, revision %d, %s, by %s; %s.", ev$basis,
            ev$revision, ev$derived_on, ev$derived_by, review), "",
    "Run one case, from the suite's root:", "", "```sh",
    "python3 runner/verify.py --case CASE --adapter COMMAND", "```", "",
    render_sources(suite), "", render_profiles(suite, family)
  )
  for (rule in family$rules) {
    mine <- Filter(function(x) x$rule == rule$id, family$cases)
    out <- c(
      out, sprintf("## `%s`", rule$id), "", rule$obligation, "",
      paste("Clauses:", clause_links(suite, rule)), "",
      table_rows(
        c("Input", "Profile", "Expected", "Why", "Case"),
        lapply(mine, function(x) {
          prof <- suite$profiles[[x$profile]]
          want <- expectation(x$expect, prof, asserted)
          if (!is.null(x$reparse)) {
            want <- paste0(want, "; reparsed: ",
                           expectation(x$reparse,
                                       suite$profiles[[prof$reparse]],
                                       asserted))
          }
          c(render_input(x$input), paste0("`", x$profile, "`"), want, x$why,
            paste0("`", x$id, "`"))
        })
      )
    )
  }
  drop_last_blank(c(out, render_contrasts(suite, family)))
}

# Inputs that two standards answer under the same operation.
render_contrasts <- function(suite, family) {
  asserted <- asserted_fields(family)
  key <- vapply(family$cases, function(x) {
    paste(suite$profiles[[x$profile]]$operation, render_input(x$input))
  }, "")
  rows <- lapply(unique(key), function(k) {
    same <- family$cases[key == k]
    profs <- lapply(same, function(x) suite$profiles[[x$profile]])
    if (length(unique(vapply(profs, `[[`, "", "standard"))) < 2L) {
      return(NULL)
    }
    answers <- Map(function(x, prof) {
      sprintf("`%s`: %s", x$profile, expectation(x$expect, prof, asserted))
    }, same, profs)
    c(render_input(same[[1L]]$input), paste(answers, collapse = "<br>"))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) {
    return(character(0))
  }
  c("## The same input under both standards", "",
    table_rows(c("Input", "Expected"), rows))
}

render_sources <- function(suite) {
  c("Sources:", "", unlist(lapply(suite$sources, function(s) {
    sprintf("- [%s](%s), read at [%s](%s) (%s).", s$title, s$url,
            substr(s$revision, 1L, 12L), s$revision_url, s$revision_date)
  }), use.names = FALSE))
}

# The profiles this family uses, so that a profile another family adds does
# not make this page stale.
render_profiles <- function(suite, family) {
  used <- unique(unlist(lapply(family$cases, function(x) {
    c(x$profile, if (!is.null(x$reparse)) suite$profiles[[x$profile]]$reparse)
  })))
  c("## Profiles", "",
    table_rows(c("Profile", "Operation", "Meaning"), lapply(used, function(p) {
      prof <- suite$profiles[[p]]
      c(paste0("`", p, "`"), prof$operation, prof$summary)
    })))
}

# A page ends with one newline.
drop_last_blank <- function(lines) {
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
  faults <- spec_fault_problems("spec")
  if (length(faults)) {
    cat(paste0("  ", faults, "\n"), sep = "")
  }
  bad <- check(bad, "every fault in spec/faults.json has its listed result",
               !length(faults))
  bad <- check(bad, "an empty query reported as absent fails",
               any(grepl("query: expected \"\", observed null",
                         run_problems(suite, collapse, character(0)),
                         fixed = TRUE)))
  id <- "presence.whatwg.special.empty-query"
  owner <- Filter(function(family) {
    any(vapply(family$cases, `[[`, "", "id") == id)
  }, suite$families)[[1L]]
  page <- render(suite, owner)
  file <- tempfile(fileext = ".md")
  bad <- check(bad, "a missing page fails", length(page_problem(page, file)))
  writeBin(page_bytes(page), file)
  bad <- check(bad, "a fresh page passes", is.null(page_problem(page, file)))
  bad <- check(bad, "two renderings are identical",
               identical(page, render(suite, owner)))
  changed <- owner
  changed$cases <- lapply(owner$cases, function(x) {
    if (x$id == id) x$expect$fields["query"] <- list(NULL)
    x
  })
  bad <- check(bad, "a page that predates a changed expectation is stale",
               length(page_problem(render(suite, changed), file)))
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
stale <- character(0)
for (family in suite$families) {
  page <- render(suite, family)
  path <- page_path(family)
  if (identical(args, "--write")) {
    writeBin(page_bytes(page), path)
    cat("spec-gate: wrote ", path, "\n", sep = "")
  }
  stale <- c(stale, page_problem(page, path))
}
if (length(stale)) {
  stale <- paste0(stale, "; run Rscript tools/spec-gate.R --write")
}
finish(stale)
