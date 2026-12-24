# A cleaning option may change the clean URL but never a parsed column
# (GLOSSARY.md; ADR 0017 D2, #39). Each value is set alone, on top of each
# posture, and every column but `clean_url` must stay as it was.

cok_postures <- list(
  whatwg_general = list(),
  whatwg_web = list(scheme_acceptance = "web", scheme_policy = "infer"),
  rfc3986_general = list(url_standard = "rfc3986"),
  rfc3986_web = list(url_standard = "rfc3986", scheme_acceptance = "web",
                     scheme_policy = "infer"),
  whatwg = list(profile = "whatwg"), browser = list(profile = "browser"),
  seo = list(profile = "seo"), rfc_syntax = list(profile = "rfc-syntax")
)

cok_options <- list(
  list(protocol_handling = "none"), list(protocol_handling = "strip"),
  list(protocol_handling = "http"), list(protocol_handling = "https"),
  list(www_handling = "strip"), list(www_handling = "keep"),
  list(www_handling = "if_no_subdomain"),
  list(subdomain_levels_to_keep = 0), list(subdomain_levels_to_keep = 1),
  list(trailing_slash_handling = "keep"),
  list(trailing_slash_handling = "strip"),
  list(index_page_handling = "strip"),
  list(query_handling = "filter"),
  list(query_handling = "keep"),
  list(query_handling = "allow", params_keep = "id"),
  list(query_handling = "filter", params_drop = "ID"),
  list(query_handling = "filter", params_drop = "ID",
       params_case_sensitive = TRUE),
  list(query_handling = "filter", sort_params = TRUE),
  list(query_handling = "filter", empty_param_handling = "drop"),
  list(query_handling = "filter", decode_plus = TRUE),
  list(port_handling = "keep"), list(port_handling = "strip_default"),
  list(port_handling = "strip_all"), list(credential_handling = "reject")
)

# Values WHATWG does not allow for the record, so they act as cleaning options
# there (ADR 0020 D4a). An explicit `path_normalization` on top of a bundle
# replaces the bundle's own path rule for the parse too, so "both" is a
# cleaning option only without a profile.
cok_case_folds <- list(
  list(case_handling = "lower"), list(case_handling = "upper")
)
cok_whatwg_options <- list(
  whatwg_general = c(cok_case_folds, list(list(path_normalization = "both"))),
  whatwg_web = c(cok_case_folds, list(list(path_normalization = "both"))),
  whatwg = cok_case_folds, browser = cok_case_folds, seo = cok_case_folds
)

cok_urls <- unique(c(
  parse_corpus_urls(),
  "http://www.com/", "http://www.a.b.example.com/index.html",
  "https://u:p@www.example.com:443/A//b/../index.html?utm_source=x&a=1#f",
  "https://WWW.example.co.uk/A/?id=1&b=&ID=2+3&utm_id=4&a=1",
  "http://h.com:8080",
  "//www.example.com/x/", "foo://www.h.com:80/a//index.html?utm_source=x",
  "file:///a/index.html", "file:/a//b/", "ftp://www.example.com:21/x/",
  "wss://www.example.com:443/X/index.php", "http://127.0.0.1/index.html",
  "http://[::1]:80/a/", "mailto:A@www.example.com", "urn:isbn:0451450523",
  "http:/a/..//index.html?id=1", "a/../b//index.html", "www.example.com:80/a/",
  "http://www.b\u00fccher.example/\u00c9//index.html", "u@www.example.com/A/"
))

cok_parsed <- function(posture, option = list()) {
  # An option the bundle sets too is given by the caller, who wins.
  out <- do.call(safe_parse_urls, c(list(cok_urls), posture, option))
  list(columns = out[setdiff(names(out), "clean_url")], clean = out$clean_url)
}

cok_info <- function(posture, option) {
  paste(posture, paste(names(option), unlist(option), collapse = " "))
}

test_that("no cleaning option changes a parsed column", {
  moved <- rep(FALSE, length(cok_options))
  for (p in names(cok_postures)) {
    base <- cok_parsed(cok_postures[[p]])
    for (i in seq_along(cok_options)) {
      got <- cok_parsed(cok_postures[[p]], cok_options[[i]])
      expect_identical(got$columns, base$columns,
                       info = cok_info(p, cok_options[[i]]))
      # An option that refines a query mode is measured against the mode
      # without it, or the mode's own effect would count as the option's.
      refined <- cok_options[[i]][-length(cok_options[[i]])]
      before <- if (length(refined) == 0L) {
        base
      } else {
        cok_parsed(cok_postures[[p]], refined)
      }
      moved[i] <- moved[i] || !identical(got$clean, before$clean)
    }
  }
  # Each option did something, so an unchanged column means what it says.
  expect_true(all(moved))
})

test_that("under whatwg, a disallowed case or path value is one too", {
  for (p in names(cok_whatwg_options)) {
    base <- cok_parsed(cok_postures[[p]])
    for (option in cok_whatwg_options[[p]]) {
      got <- cok_parsed(cok_postures[[p]], option)
      info <- cok_info(p, option)
      expect_identical(got$columns, base$columns, info = info)
      expect_false(identical(got$clean, base$clean), info = info)
    }
  }
})

test_that("protocol_handling leaves the verdicts alone too", {
  # The one cleaning option get_parse_verdicts() takes.
  for (std in c("whatwg", "rfc3986")) {
    base <- get_parse_verdicts(cok_urls, url_standard = std)
    for (value in c("none", "strip", "http", "https")) {
      expect_identical(
        get_parse_verdicts(cok_urls, url_standard = std,
                           protocol_handling = value),
        base, info = paste(std, value)
      )
    }
  }
})
