# `source` says which suffixes count, and `subdomain_levels_to_keep` and
# `www_handling = "if_no_subdomain"` cut and add at the domain it gives (#93).
# They read the whole list whatever `source` said. No standard has a rule here.

host <- c("a.b.user.github.io", "user.github.io", "a.b.example.com")

test_that("subdomain_levels_to_keep trims to the domain that source gives", {
  url <- paste0("https://", host, "/")
  want <- list(
    all = c("user.github.io", "user.github.io", "example.com"),
    icann = c("github.io", "github.io", "example.com"),
    private = c("user.github.io", "user.github.io", "a.b.example.com")
  )
  for (source in names(want)) {
    clean <- get_clean_url(url, subdomain_levels_to_keep = 0, source = source)
    expect_identical(clean, paste0("https://", want[[source]], "/"))
    # What is left has the domain it had, and no subdomain under `source`.
    expect_identical(
      get_domain(clean, tld_source = source),
      get_domain(url, tld_source = source)
    )
  }
  expect_identical(
    get_clean_url(url, subdomain_levels_to_keep = 1, source = "icann"),
    paste0("https://", c("user.github.io", "user.github.io", "b.example.com"),
           "/")
  )
})

test_that("if_no_subdomain adds www. to the domain that source gives", {
  url <- paste0("https://", c("user.github.io", "github.io", "example.com"),
                "/")
  want <- list(
    all = c("www.user.github.io", "github.io", "www.example.com"),
    icann = c("user.github.io", "www.github.io", "www.example.com"),
    private = c("www.user.github.io", "github.io", "example.com")
  )
  for (source in names(want)) {
    expect_identical(
      get_clean_url(url, www_handling = "if_no_subdomain", source = source),
      paste0("https://", want[[source]], "/"), info = source
    )
  }
})
