#!/usr/bin/env Rscript

# The R adapter for the portable URL cases, as a command: JSON request lines
# on stdin, JSON response lines on stdout (spec/README.md). Run by hand with
# the independent verifier:
#
#   python3 spec/runner/verify.py \
#     --known-gap parse-port-005 \
#     --known-gap presence.whatwg.special.nul-after-delimiter \
#     --adapter Rscript tools/spec-adapter.R
#
# The adapter itself is tests/testthat/helper-spec-adapter.R. This loads the
# tree the script sits in, from any working directory.

file <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
root <- dirname(dirname(normalizePath(file)))
suppressMessages(pkgload::load_all(root, quiet = TRUE, helpers = FALSE))
source(file.path(root, "tests", "testthat", "helper-spec-adapter.R"))

con <- file("stdin", encoding = "UTF-8")
lines <- readLines(con)
close(con)
writeLines(spec_r_adapter(lines), useBytes = TRUE)
