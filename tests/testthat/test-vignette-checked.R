# `vignette("url-standard")` offers `checked()` to copy into your own code. The
# test runs the function as the vignette has it.
vignette_checked <- function() {
  path <- c(test_path("..", "..", "vignettes", "url-standard.Rmd"),
            system.file("doc", "url-standard.Rmd", package = "rurl"))
  path <- path[file.exists(path)]
  skip_if(length(path) == 0L, "the vignette is not available")
  lines <- readLines(path[1L], encoding = "UTF-8")
  start <- grep("^```\\{r download-function", lines)
  end <- grep("^```$", lines)
  code <- parse(text = lines[(start + 1L):(min(end[end > start]) - 1L)],
                keep.source = FALSE)
  env <- new.env(parent = asNamespace("rurl"))
  eval(code[[1L]], env)
  env$checked
}

test_that("checked() refuses a host without a domain, also with an NA listed", {
  checked <- vignette_checked()
  # The second address has no scheme, so the list holds an NA.
  own <- get_domain(c("https://www.example.com/", "partner.example.org"))
  expect_identical(own, c("example.com", NA))
  outside <- c(
    "http://169.254.169.254/latest/meta-data/", "http://localhost:8080/admin",
    "http://[::1]/", "http://intranet/", "https://evil.example.net/"
  )
  expect_true(all(is.na(checked(outside, own))))
  expect_true(all(is.na(checked(outside, "example.com"))))
  expect_true(all(is.na(checked(outside, NA_character_))))
  inside <- "https://files.example.com/a.csv"
  expect_identical(checked(inside, own), inside)
})

test_that("checked() compares with the domain as get_domain() writes it", {
  checked <- vignette_checked()
  url <- "https://b\u00fccher.de/a.csv"
  expect_true(is.na(checked(url, "b\u00fccher.de")))
  expect_identical(checked(url, get_domain(url)),
                   "https://xn--bcher-kva.de/a.csv")
})
