# The R-side reader and verifier for the portable URL cases in spec/.
#
# The independent verifier is spec/runner/verify.py. This one exists because
# the R gate image and an installed package's tests may have no Python. An
# adapter is a function from request lines to response lines.
#
# THE SAME RULES. spec/faults.json lists damaged data, damaged responses and
# wrong answers, and both verifiers must give the listed result for each:
# spec_fault_problems() here, `verify.py --self-test` there. Beyond that list
# they can differ on damaged input. Known differences:
#   - An adapter here hands over lines, not bytes, so a missing final newline
#     cannot be seen.
#   - A literal U+E000 cannot be told from U+0000 (below). No case holds one.
#   - A raw NUL or a bare CR in a suite file is read as a line end here and
#     refused there.
#   - Selecting by family or profile, and the exit status, are verify.py's.

# U+0000 travels through R as U+E000, a private-use character no case holds.
# The swap is made in the JSON text, on the way in and on the way out
# (tools/oracle/README.md, "The NUL shim").
.SPEC_NUL <- "\\u0000"
# The escape itself, not an escaped backslash followed by "u0000".
.SPEC_NUL_ESCAPE <- "(?<!\\\\)((?:\\\\\\\\)*)\\\\u0000"
.SPEC_NUL_STAND_IN <- "\ue000"

# The suffix of a second-pass request's ID.
.SPEC_REPARSE <- "/reparse"

# ---- strict JSON, and the JSON Schema subset the schemas use ----------------

# jsonlite accepts comments and a byte order mark, turns a lone surrogate into
# "?" and keeps duplicate keys. parse_json() never opens TEXT as a file or a
# URL, which fromJSON() does.
.spec_json <- function(text) {
  if (!validUTF8(text)) {
    stop("not UTF-8", call. = FALSE)
  }
  bare <- gsub("\"(?:[^\"\\\\]|\\\\.)*+\"", "", text, perl = TRUE)
  if (grepl("[^][{}:,0-9A-Za-z+. \t\r\n-]", bare, perl = TRUE)) {
    stop("not JSON", call. = FALSE)
  }
  escapes <- gsub("\\\\", "_", text, fixed = TRUE)
  escapes <- gsub("\\\\u[dD][89abAB]..\\\\u[dD][c-fC-F]..", "", escapes,
                  perl = TRUE)
  if (grepl("\\\\u[dD][89a-fA-F]", escapes, perl = TRUE)) {
    stop("a lone surrogate is not text", call. = FALSE)
  }
  x <- jsonlite::parse_json(
    gsub(.SPEC_NUL_ESCAPE, "\\1\\\\ue000", text, perl = TRUE)
  )
  .spec_refuse_duplicates(x)
  x
}

.spec_refuse_duplicates <- function(x) {
  if (is.list(x)) {
    if (anyDuplicated(names(x))) {
      stop("duplicate key", call. = FALSE)
    }
    lapply(x, .spec_refuse_duplicates)
  }
  invisible(NULL)
}

.spec_is_string <- function(x) {
  is.character(x) && length(x) == 1L
}

.spec_has_type <- function(value, type) {
  switch(type,
    object = is.list(value) && !is.null(names(value)),
    string = .spec_is_string(value),
    null = is.null(value),
    FALSE
  )
}

# The errors of VALUE against SCHEMA, as verify.py words them. A keyword this
# subset cannot check is itself an error.
.spec_schema_errors <- function(value, schema, where = "$") {
  types <- unlist(schema$type)
  if (length(types) &&
        !any(vapply(types, .spec_has_type, NA, value = value))) {
    return(sprintf("%s: expected %s", where, paste(types, collapse = " or ")))
  }
  keys <- setdiff(names(schema), c("$schema", "title", "description", "type"))
  unlist(lapply(keys, .spec_keyword_errors, value = value, schema = schema,
                where = where))
}

.spec_keyword_errors <- function(key, value, schema, where) {
  rule <- schema[[key]]
  known <- names(schema$properties)
  say <- function(bad, text) if (bad) paste0(where, ": ", text)
  members <- function(wanted, sub) {
    unlist(lapply(wanted, function(name) {
      .spec_schema_errors(value[[name]], sub(name), paste0(where, ".", name))
    }))
  }
  switch(key,
    const = say(!identical(value, rule), paste("expected", rule)),
    enum = say(!(.spec_is_string(value) && value %in% unlist(rule)),
               "is not one of the listed values"),
    pattern = say(!grepl(sub("\\$$", "\\\\z", rule), value, perl = TRUE),
                  paste("does not match", rule)),
    minLength = say(nchar(value) < rule, "too short"),
    minProperties = say(length(value) < rule, "too few members"),
    required = sprintf("%s: missing %s", where,
                       setdiff(unlist(rule), names(value))),
    properties = members(intersect(known, names(value)),
                         function(name) rule[[name]]),
    additionalProperties = if (isFALSE(rule)) {
      sprintf("%s: unexpected member %s", where, setdiff(names(value), known))
    } else {
      members(setdiff(names(value), known), function(name) rule)
    },
    say(TRUE, paste("schema keyword", key, "is not implemented"))
  )
}

# ---- the suite --------------------------------------------------------------

.spec_lines <- function(path) {
  readLines(path, encoding = "UTF-8", warn = FALSE)
}

.spec_file <- function(...) {
  .spec_json(paste(.spec_lines(file.path(...)), collapse = "\n"))
}

.spec_stop <- function(errors) {
  if (length(errors)) {
    stop(paste(errors, collapse = "\n"), call. = FALSE)
  }
}

.spec_ids <- function(x) {
  vapply(x, `[[`, "", "id", USE.NAMES = FALSE)
}

# The suite as lists, or an error naming everything wrong with it.
spec_read_suite <- function(dir) {
  suite <- .spec_file(dir, "suite.json")
  suite$profiles <- .spec_file(dir, "profiles.json")
  kinds <- c("request", "response", "case")
  suite$schemas <- lapply(kinds, function(kind) {
    .spec_file(dir, "schema", paste0(kind, ".schema.json"))
  })
  names(suite$schemas) <- kinds
  .spec_stop(c(
    unlist(lapply(kinds[1:2], .spec_wire_error, suite = suite)),
    unlist(lapply(names(suite$profiles), .spec_profile_errors, suite = suite))
  ))
  families <- sort(basename(list.dirs(file.path(dir, "families"),
                                      recursive = FALSE)), method = "radix")
  read <- lapply(families, .spec_read_family, dir = dir, suite = suite)
  suite$families <- lapply(read, `[[`, "family")
  suite$rules <- as.list(unlist(lapply(suite$families, `[[`, "rules"),
                                recursive = FALSE))
  names(suite$rules) <- .spec_ids(suite$rules)
  suite$cases <- as.list(unlist(lapply(suite$families, `[[`, "cases"),
                                recursive = FALSE))
  ids <- .spec_ids(suite$cases)
  names(suite$cases) <- ids
  rules <- names(suite$rules)
  used <- vapply(suite$cases, `[[`, "", "rule")
  .spec_stop(c(
    unlist(lapply(read, `[[`, "errors")),
    sprintf("rule %s: duplicate", rules[duplicated(rules)]),
    sprintf("case %s: duplicate", ids[duplicated(ids)]),
    sprintf("rule %s: no case exercises it", setdiff(rules, used)),
    if (!length(ids)) "the suite holds no case"
  ))
  suite
}

.spec_wire_error <- function(kind, suite) {
  wire <- suite$schemas[[kind]]$properties$wire$const
  if (!identical(wire, suite$wire_version)) {
    paste(kind, "schema and suite.json disagree on the wire version")
  }
}

.spec_profile_errors <- function(name, suite) {
  prof <- suite$profiles[[name]]
  target <- prof$reparse
  c(
    if (!(prof$standard %in% names(suite$sources))) {
      sprintf("profile %s: unknown standard", name)
    },
    if (!is.null(target) &&
        !(target %in% names(suite$profiles) &&
          "serialized" %in% names(prof$fields) &&
          suite$profiles[[target]]$operation != "resolve")) {
      sprintf("profile %s: cannot reparse through %s", name, target)
    }
  )
}

# One family with the cases that can be read, and the errors of the rest.
.spec_read_family <- function(name, dir, suite) {
  family <- .spec_file(dir, "families", name, "family.json")
  rules <- family$rules
  names(rules) <- .spec_ids(rules)
  sound <- vapply(rules, function(rule) {
    clauses <- rule[["clauses"]]
    all(names(clauses) %in% names(suite$sources)) &&
      length(clauses) > 0L && all(vapply(clauses, is.list, NA)) &&
      all(lengths(clauses) > 0L)
  }, NA)
  errors <- c(
    if (family$family != name) {
      sprintf("%s: family.json names %s", name, family$family)
    },
    sprintf("rule %s: bad clause source", names(rules)[!sound])
  )
  rel <- file.path("families", name, "cases.jsonl")
  lines <- .spec_lines(file.path(dir, rel))
  for (i in seq_along(lines)) {
    case <- tryCatch(.spec_json(lines[[i]]), error = identity)
    bad <- if (inherits(case, "error")) {
      conditionMessage(case)
    } else {
      .spec_schema_errors(case, suite$schemas$case)
    }
    if (!length(bad)) {
      family$cases <- c(family$cases, list(case))
      bad <- .spec_case_errors(case, rules, suite$profiles)
    }
    errors <- c(errors, sprintf("%s:%d: %s", rel, i, bad))
  }
  list(family = family, errors = errors)
}

# The errors of CASE against its own family's RULES.
.spec_case_errors <- function(case, rules, profiles) {
  prof <- profiles[[case$profile]]
  if (is.null(prof)) {
    return(paste("unknown profile", case$profile))
  }
  rule <- rules[[case$rule]]
  if (is.null(rule)) {
    return(paste("unknown rule", case$rule))
  }
  c(
    if (prof$operation == "resolve" && !"base" %in% names(case$input)) {
      "input.base is required for resolve"
    },
    if (prof$operation != "resolve" && "base" %in% names(case$input)) {
      "input.base is only for resolve"
    },
    if (!(prof$standard %in% names(rule$clauses))) {
      sprintf("rule %s cites no %s clause", case$rule, prof$standard)
    },
    .spec_expect_errors(case$expect, prof, "expect"),
    if (!is.null(case$reparse)) {
      if (is.null(prof$reparse) || case$expect$outcome != "success") {
        "reparse needs a successful serialize case"
      } else {
        .spec_expect_errors(case$reparse, profiles[[prof$reparse]], "reparse")
      }
    }
  )
}

.spec_expect_errors <- function(expect, prof, where) {
  fields <- names(expect$fields)
  if ((expect$outcome == "success") != (length(fields) > 0L)) {
    return(paste0(where,
                  ": success needs fields, and nothing else may have them"))
  }
  sprintf("%s: %s is not a field of the profile", where,
          setdiff(fields, names(prof$fields)))
}

# ---- one exchange -----------------------------------------------------------

.spec_request <- function(id, profile, input, suite) {
  line <- as.character(jsonlite::toJSON(
    list(wire = suite$wire_version, id = id, profile = profile, input = input),
    auto_unbox = TRUE
  ))
  line <- gsub(.SPEC_NUL_STAND_IN, .SPEC_NUL, line, fixed = TRUE)
  bad <- .spec_schema_errors(.spec_json(line), suite$schemas$request)
  .spec_stop(sprintf("request %s: %s", id, bad))
  line
}

# The faults of one response line, read as RES. PROFILES is named by ID.
.spec_response_faults <- function(res, seen, profiles, suite) {
  if (inherits(res, "error")) {
    return(paste("malformed response:", conditionMessage(res)))
  }
  bad <- .spec_schema_errors(res, suite$schemas$response)
  if (length(bad)) {
    return(paste("malformed response:", bad))
  }
  if (!(res$id %in% names(profiles))) {
    return(paste("extra response", res$id))
  }
  if (res$id %in% seen) {
    return(paste("duplicate response", res$id))
  }
  known <- names(suite$profiles[[profiles[[res$id]]]]$fields)
  c(
    if ((res$outcome == "success") != ("observed" %in% names(res))) {
      sprintf("malformed response %s: observed goes with success only", res$id)
    },
    sprintf("malformed response %s: %s is not a field of the profile", res$id,
            setdiff(names(res$observed), known))
  )
}

# The parsed responses by ID, or an error naming every protocol fault.
.spec_exchange <- function(suite, ids, profiles, inputs, adapter) {
  names(profiles) <- ids
  # Built before the call: an adapter that reads nothing would skip its check.
  requests <- unlist(Map(.spec_request, ids, profiles, inputs,
                         MoreArgs = list(suite = suite)))
  lines <- adapter(requests)
  faults <- character(0)
  got <- list()
  for (line in lines) {
    res <- tryCatch(.spec_json(line), error = identity)
    bad <- .spec_response_faults(res, names(got), profiles, suite)
    faults <- c(faults, bad)
    if (!length(bad)) {
      got[[res$id]] <- res
    }
  }
  faults <- c(faults, sprintf("missing response %s", setdiff(ids, names(got))))
  if (!length(faults) && !identical(names(got), as.character(ids))) {
    faults <- "reordered responses: they must follow request order"
  }
  .spec_stop(faults)
  got
}

.spec_show <- function(x) {
  if (is.null(x)) "null" else encodeString(x, quote = "\"")
}

# The differences, one string each; none means the response met EXPECT. What
# differs is settled before any of it is put into words.
.spec_compare <- function(expect, res) {
  if (expect$outcome != res$outcome) {
    return(sprintf("outcome: expected %s, observed %s", expect$outcome,
                   res$outcome))
  }
  seen <- res$observed
  wrong <- Filter(function(field) {
    !(field %in% names(seen)) ||
      !identical(seen[[field]], expect$fields[[field]])
  }, names(expect$fields))
  vapply(wrong, function(field) {
    if (!(field %in% names(seen))) {
      return(paste0(field, ": not observed"))
    }
    sprintf("%s: expected %s, observed %s", field,
            .spec_show(expect$fields[[field]]), .spec_show(seen[[field]]))
  }, "")
}

# ---- one run ----------------------------------------------------------------

.spec_is_gap <- function(res) {
  res$outcome %in% c("unsupported", "unrepresentable")
}

.spec_check_id <- function(id, stage) {
  paste0(id, ifelse(stage == "reparse", .SPEC_REPARSE, ""))
}

.spec_row <- function(id, stage, status, diffs, note = NULL) {
  data.frame(id = id, stage = stage, status = status,
             detail = paste(diffs, collapse = "; "),
             note = if (is.null(note)) "" else note)
}

.spec_judge <- function(id, stage, expect, res, known_gaps) {
  known <- .spec_check_id(id, stage) %in% known_gaps
  diffs <- .spec_compare(expect, res)
  if (known && .spec_is_gap(res)) {
    return(.spec_row(id, stage, "gap", diffs, res$note))
  }
  if (known) {
    diffs <- c(diffs, "a declared gap was answered")
  }
  .spec_row(id, stage, if (length(diffs)) "fail" else "pass", diffs, res$note)
}

.spec_check_names <- function(suite, cases, known_gaps) {
  ids <- names(suite$cases)
  again <- vapply(suite$cases, function(x) !is.null(x$reparse), NA)
  checks <- c(ids, .spec_check_id(ids[again], "reparse"))
  .spec_stop(c(
    sprintf("known_gaps: no such case: %s", setdiff(known_gaps, checks)),
    sprintf("no case has %s", setdiff(cases, ids)),
    if (!length(cases)) "the selection is empty"
  ))
}

# Run CASES (IDs) through ADAPTER. One row per check: `case`, and `reparse`
# for a case that asks for one. `status` is "pass", "fail" or "gap"; a gap is
# an answer of unsupported or unrepresentable that KNOWN_GAPS names, by case
# ID, or by case ID and "/reparse" for the second check.
spec_run <- function(suite, adapter, cases = names(suite$cases),
                     known_gaps = character(0)) {
  .spec_check_names(suite, cases, known_gaps)
  cases <- suite$cases[cases]
  first <- .spec_exchange(
    suite, names(cases), vapply(cases, `[[`, "", "profile"),
    lapply(cases, `[[`, "input"), adapter
  )
  rows <- list()
  again <- list()
  for (id in names(cases)) {
    res <- first[[id]]
    row <- .spec_judge(id, "case", cases[[id]]$expect, res, known_gaps)
    rows <- c(rows, list(row))
    if (!is.null(cases[[id]]$reparse) && !.spec_is_gap(res)) {
      text <- res$observed$serialized
      if (is.null(text)) {
        rows <- c(rows, list(.spec_row(id, "reparse", "fail",
                                       "nothing to reparse")))
      } else {
        again[[id]] <- list(url = text)
      }
    }
  }
  if (length(again)) {
    second <- .spec_exchange(
      suite, .spec_check_id(names(again), "reparse"),
      vapply(names(again), function(id) {
        suite$profiles[[cases[[id]]$profile]]$reparse
      }, ""), again, adapter
    )
    rows <- c(rows, unname(Map(function(id, res) {
      .spec_judge(id, "reparse", cases[[id]]$reparse, res, known_gaps)
    }, names(again), second)))
  }
  do.call(rbind, rows)
}

# ---- the shared faults ------------------------------------------------------

# FAULT's edit made to TEXTS, the sample's files as strings.
.spec_damage <- function(texts, fault, dir) {
  if (is.null(fault$file)) {
    return(texts)
  }
  if (!(fault$file %in% names(texts))) {
    texts[[fault$file]] <- paste0(
      .spec_lines(file.path(dir, fault$file)), "\n", collapse = ""
    )
  }
  before <- texts[[fault$file]]
  times <- if (is.null(fault$times)) 1L else as.integer(fault$times)
  new <- strrep(fault$new, times)
  if (!is.null(fault$old)) {
    at <- regexpr(fault$old, before, fixed = TRUE)
    new <- if (at < 0L) before else paste0(
      substr(before, 1L, at - 1L), new,
      substring(before, at + nchar(fault$old))
    )
  }
  if (identical(new, before)) {
    stop("the edit changed nothing: ", fault$why, call. = FALSE)
  }
  texts[[fault$file]] <- new
  texts
}

# What this verifier makes of the sample suite and its answers in TEXTS.
.spec_fault_result <- function(texts, known_gaps, dir) {
  tmp <- tempfile("spec-fault")
  dir.create(file.path(tmp, "families", "sample"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE))
  file.copy(file.path(dir, c("suite.json", "profiles.json", "schema")), tmp,
            recursive = TRUE)
  for (rel in setdiff(names(texts), c("first", "second"))) {
    writeBin(charToRaw(enc2utf8(texts[[rel]])), file.path(tmp, rel))
  }
  passes <- new.env()
  passes$left <- texts[c("first", "second")]
  playback <- function(lines) {
    text <- passes$left[[1L]]
    passes$left <- passes$left[-1L]
    strsplit(text, "\n", fixed = TRUE)[[1L]]
  }
  tryCatch({
    res <- spec_run(spec_read_suite(tmp), playback, known_gaps = known_gaps)
    checks <- .spec_check_id(res$id, res$stage)
    list(fails = checks[res$status == "fail"],
         gaps = checks[res$status == "gap"],
         passes = checks[res$status == "pass"])
  }, error = function(e) list(refused = conditionMessage(e)))
}

# Every fault in DIR/faults.json this verifier gets wrong; empty means none.
spec_fault_problems <- function(dir) {
  shared <- .spec_file(dir, "faults.json")
  sample <- lapply(shared$sample, function(x) {
    paste0(unlist(x), "\n", collapse = "")
  })
  unlist(lapply(shared$faults, function(fault) {
    got <- .spec_fault_result(.spec_damage(sample, fault, dir),
                              as.character(unlist(fault$known_gaps)), dir)
    ok <- if (is.null(fault$refused)) {
      kinds <- c("fails", "gaps", "passes")
      is.null(got$refused) && all(vapply(kinds, function(kind) {
        setequal(got[[kind]], unlist(fault[[kind]]))
      }, NA))
    } else {
      grepl(fault$refused, paste(got$refused, collapse = ""), fixed = TRUE)
    }
    if (!ok) {
      paste0(fault$why, ": ", paste(names(got), got, collapse = "; "))
    }
  }))
}

# An adapter that answers from the cases. It proves the verifier, not rurl.
spec_canned_adapter <- function(suite) {
  function(lines) {
    vapply(lines, function(line) {
      id <- .spec_json(line)$id
      case <- suite$cases[[sub("/reparse$", "", id)]]
      want <- if (endsWith(id, .SPEC_REPARSE)) case$reparse else case$expect
      res <- list(wire = suite$wire_version, id = id, outcome = want$outcome)
      if (want$outcome == "success") {
        res$observed <- want$fields
      }
      as.character(jsonlite::toJSON(res, auto_unbox = TRUE, null = "null"))
    }, character(1), USE.NAMES = FALSE)
  }
}
