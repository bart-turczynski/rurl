# The R-side reader and verifier for the portable URL cases in spec/.
#
# The independent verifier is spec/runner/verify.py. This one exists because
# the R gate image and an installed package's tests may have no Python; it
# applies the same protocol rules and the same exact comparison. An adapter is
# a function from request lines to response lines.

# U+0000 travels through R as U+E000, a private-use character no case holds.
# The swap is made in the JSON text, on the way in and on the way out
# (tools/oracle/README.md, "The NUL shim").
.SPEC_NUL <- "\\u0000"
# The escape itself, not an escaped backslash followed by "u0000".
.SPEC_NUL_ESCAPE <- "(?<!\\\\)((?:\\\\\\\\)*)\\\\u0000"
.SPEC_NUL_STAND_IN <- "\ue000"

# The suffix of a second-pass request's ID.
.SPEC_REPARSE <- "/reparse"

.spec_json <- function(text) {
  x <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  if (anyDuplicated(names(x))) {
    stop("duplicate key", call. = FALSE)
  }
  x
}

.spec_lines <- function(path) {
  readLines(path, encoding = "UTF-8", warn = FALSE)
}

.spec_file <- function(...) {
  .spec_json(paste(.spec_lines(file.path(...)), collapse = "\n"))
}

# The suite as lists. The JSON Schemas are verify.py's to check; this checks
# what a silent pass could hide behind: identity, and names that must resolve.
spec_read_suite <- function(dir) {
  suite <- .spec_file(dir, "suite.json")
  suite$profiles <- .spec_file(dir, "profiles.json")
  families <- sort(basename(list.dirs(file.path(dir, "families"),
                                      recursive = FALSE)), method = "radix")
  suite$families <- lapply(families, function(name) {
    family <- .spec_file(dir, "families", name, "family.json")
    lines <- .spec_lines(file.path(dir, "families", name, "cases.jsonl"))
    lines <- gsub(.SPEC_NUL_ESCAPE, "\\1\\\\ue000", lines, perl = TRUE)
    family$cases <- lapply(lines, .spec_json)
    family
  })
  suite$rules <- unlist(lapply(suite$families, `[[`, "rules"),
                        recursive = FALSE)
  names(suite$rules) <- vapply(suite$rules, `[[`, "", "id")
  suite$cases <- unlist(lapply(suite$families, `[[`, "cases"),
                        recursive = FALSE)
  ids <- vapply(suite$cases, `[[`, "", "id")
  names(suite$cases) <- ids
  if (anyDuplicated(ids) || anyDuplicated(names(suite$rules))) {
    stop("duplicate case or rule id", call. = FALSE)
  }
  for (case in suite$cases) {
    prof <- suite$profiles[[case$profile]]
    fields <- names(case$expect$fields)
    if (is.null(prof) || is.null(suite$rules[[case$rule]]) ||
          !all(fields %in% names(prof$fields)) ||
          (case$expect$outcome == "success") != (length(fields) > 0L)) {
      stop("bad case: ", case$id, call. = FALSE)
    }
  }
  suite
}

.spec_request <- function(id, profile, url) {
  line <- as.character(jsonlite::toJSON(
    list(wire = 1L, id = id, profile = profile, input = list(url = url)),
    auto_unbox = TRUE
  ))
  gsub(.SPEC_NUL_STAND_IN, .SPEC_NUL, line, fixed = TRUE)
}

# One exchange: the parsed responses, or an error naming every protocol fault.
.spec_exchange <- function(suite, ids, profiles, urls, adapter) {
  lines <- adapter(unlist(Map(.spec_request, ids, profiles, urls)))
  faults <- character(0)
  got <- list()
  for (line in lines) {
    res <- tryCatch(.spec_json(line), error = function(e) NULL)
    ok <- is.list(res) && is.character(res$id) && identical(res$wire, 1L) &&
      isTRUE(res$outcome %in% c("success", "failure", "unsupported",
                                "unrepresentable")) &&
      all(names(res) %in% c("wire", "id", "outcome", "observed", "note"))
    if (!ok) {
      faults <- c(faults, "malformed response")
    } else if (!(res$id %in% ids)) {
      faults <- c(faults, paste("extra response", res$id))
    } else if (res$id %in% names(got)) {
      faults <- c(faults, paste("duplicate response", res$id))
    } else {
      known <- names(suite$profiles[[profiles[match(res$id, ids)]]]$fields)
      if ((res$outcome == "success") != (length(res$observed) > 0L) ||
            !all(names(res$observed) %in% known)) {
        faults <- c(faults, paste("malformed response", res$id))
      }
      got[[res$id]] <- res
    }
  }
  missing <- setdiff(ids, names(got))
  if (length(missing)) {
    faults <- c(faults, paste("missing response", missing))
  }
  if (!length(faults) && !identical(names(got), as.character(ids))) {
    faults <- "reordered responses"
  }
  if (length(faults)) {
    stop(paste(faults, collapse = "\n"), call. = FALSE)
  }
  got
}

.spec_show <- function(x) {
  if (is.null(x)) "null" else encodeString(x, quote = "\"")
}

# The differences, as text. Empty means the response met the expectation.
.spec_compare <- function(expect, res) {
  if (expect$outcome != res$outcome) {
    return(sprintf("outcome: expected %s, observed %s", expect$outcome,
                   res$outcome))
  }
  out <- character(0)
  for (field in names(expect$fields)) {
    want <- expect$fields[[field]]
    if (!(field %in% names(res$observed))) {
      out <- c(out, paste0(field, ": not observed"))
    } else if (!identical(res$observed[[field]], want)) {
      out <- c(out, sprintf("%s: expected %s, observed %s", field,
                            .spec_show(want),
                            .spec_show(res$observed[[field]])))
    }
  }
  out
}

# Run CASES (IDs) through ADAPTER. One row per check: `case`, and `reparse`
# for a case that asks for one. `status` is "pass", "fail" or "gap"; a gap is
# an answer of unsupported or unrepresentable on the KNOWN_GAPS ledger.
spec_run <- function(suite, adapter, cases = names(suite$cases),
                     known_gaps = character(0)) {
  if (!length(cases)) {
    stop("the selection is empty", call. = FALSE)
  }
  cases <- suite$cases[cases]
  rows <- list()
  add <- function(rows, id, stage, diffs, gap = FALSE, note = NULL) {
    status <- if (gap) "gap" else if (length(diffs)) "fail" else "pass"
    c(rows, list(data.frame(
      id = id, stage = stage, status = status,
      detail = paste(diffs, collapse = "; "),
      note = if (is.null(note)) "" else note
    )))
  }
  first <- .spec_exchange(
    suite, names(cases), vapply(cases, `[[`, "", "profile"),
    vapply(cases, function(x) x$input$url, ""), adapter
  )
  again <- list()
  for (id in names(cases)) {
    res <- first[[id]]
    gap <- res$outcome %in% c("unsupported", "unrepresentable")
    diffs <- .spec_compare(cases[[id]]$expect, res)
    if (id %in% known_gaps && !gap) {
      diffs <- c(diffs, "a declared gap was answered")
    }
    rows <- add(rows, id, "case", diffs, gap && id %in% known_gaps, res$note)
    if (!gap && !is.null(cases[[id]]$reparse)) {
      if (is.null(res$observed$serialized)) {
        rows <- add(rows, id, "reparse", "nothing to reparse")
      } else {
        again[[id]] <- res$observed$serialized
      }
    }
  }
  if (length(again)) {
    ids <- paste0(names(again), .SPEC_REPARSE)
    profiles <- vapply(names(again), function(id) {
      suite$profiles[[cases[[id]]$profile]]$reparse
    }, "")
    second <- .spec_exchange(suite, ids, profiles, unlist(again), adapter)
    for (id in names(again)) {
      res <- second[[paste0(id, .SPEC_REPARSE)]]
      rows <- add(rows, id, "reparse",
                  .spec_compare(cases[[id]]$reparse, res), note = res$note)
    }
  }
  do.call(rbind, rows)
}

# An adapter that answers from the cases. It proves the verifier, not rurl.
spec_canned_adapter <- function(suite) {
  function(lines) {
    vapply(lines, function(line) {
      id <- jsonlite::fromJSON(line)$id
      case <- suite$cases[[sub("/reparse$", "", id)]]
      want <- if (endsWith(id, .SPEC_REPARSE)) case$reparse else case$expect
      res <- list(wire = 1L, id = id, outcome = want$outcome)
      if (want$outcome == "success") {
        res$observed <- want$fields
      }
      as.character(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null"))
    }, character(1), USE.NAMES = FALSE)
  }
}
