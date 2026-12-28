skip_on_cran()

# A URL that starts with U+FEFF gets the same answers beside any other URL
# (#140). `chartr()` refuses a whole vector for one element with invalid bytes
# or with U+FFFF, so a step that falls back for all of them must keep the mark.
bom_urls <- c(
  "\ufeffhttp://example.com/", "\ufeffHTTP://H.example/A", "\ufeffh.example",
  "\ufeff//h.example/", "\ufeffmailto:a@h.example", "\ufeff",
  "http://\ufeffH.example/", "http://h.example/\ufeff?\ufeff#\ufeff"
)

bom_neighbors <- function() {
  invalid <- "http://h.example/\xff\xfe"
  invalid_host <- "HTTP://\xffH.example/"
  latin1 <- "http://b\xfccher.example/\xc9"
  Encoding(latin1) <- "latin1"
  list(
    invalid = invalid, invalid_host = invalid_host, latin1 = latin1,
    ffff = "http://\uffff.example/", ffff_path = "http://H.example/\uffff",
    all = c(invalid, invalid_host, latin1, "http://\uffff.example/")
  )
}

test_that("a leading U+FEFF keeps its answers beside any other URL", {
  calls <- list(
    verdicts = get_parse_verdicts, status = get_parse_status,
    parse = safe_parse_urls, hosts = check_hosts, schemes = check_schemes,
    diagnostics = get_url_diagnostics,
    clean = function(url, ..., missing_scheme = NULL) {
      policy <- if (is.null(missing_scheme)) "require" else "infer"
      get_clean_url(url, ..., scheme_policy = policy)
    }
  )
  rows <- function(x, i) if (is.data.frame(x)) lapply(x, `[`, i) else x[i]
  settings <- expand.grid(
    url_standard = c("whatwg", "rfc3986"),
    missing_scheme = c(NA, "http"),
    stringsAsFactors = FALSE
  )
  # NA stands for an option that is left out.
  named <- function(row) as.list(row)[!is.na(row)]
  for (s in seq_len(nrow(settings))) {
    for (name in names(calls)) {
      ask <- function(urls) {
        rurl_clear_caches()
        out <- do.call(calls[[name]], c(list(urls), named(settings[s, ])))
        # One URL gives its codes, more than one a list of them.
        if (name == "diagnostics" && length(urls) == 1L) list(out) else out
      }
      # Each URL in a call of its own.
      alone <- lapply(bom_urls, function(u) rows(ask(u), 1L))
      for (y in bom_neighbors()) {
        after <- ask(c(bom_urls, y))
        before <- ask(c(y, bom_urls))
        for (i in seq_along(bom_urls)) {
          label <- paste(name, toString(settings[s, ]), i)
          expect_identical(rows(after, i), alone[[i]], label = label)
          expect_identical(rows(before, length(y) + i), alone[[i]],
                           label = label)
        }
      }
    }
  }
})
