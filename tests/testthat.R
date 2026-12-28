# This file is part of the standard setup for testthat.
# It is recommended that you do not modify it.
#
# Where should you do additional test configuration?
# Learn more about the roles of various files in:
# * https://r-pkgs.org/testing-design.html#sec-tests-files-overview
# * https://testthat.r-lib.org/articles/special-files.html

# UTF-8 wherever the machine has it, except where LC_ALL=C asks for C: the
# weekly t2-locale job runs the whole suite there (.fleet-ci.yml). The test
# processes that testthat starts read the locale from the environment.
if (Sys.getenv("LC_ALL") != "C" &&
      nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))) {
  Sys.setenv(LC_CTYPE = "en_US.UTF-8")
  # LC_ALL, where it is set, outranks LC_CTYPE.
  if (nzchar(Sys.getenv("LC_ALL"))) Sys.setenv(LC_ALL = "en_US.UTF-8")
}

library(testthat)
library(rurl)

# DESCRIPTION lets testthat run the test files side by side. On CRAN they run
# one at a time: its check can report tests that take much more processor time
# than time on the clock.
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  Sys.setenv(TESTTHAT_PARALLEL = "false")
}

test_check("rurl")
