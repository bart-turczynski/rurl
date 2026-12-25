# The cached parse follows `pslr::psl_use()` (#65). Its key holds the identity
# of the session's suffix list, from `pslr::psl_identity()`. pslr 1.2.2 has no
# such function: there an answer stays until rurl_clear_caches(), as
# ?rurl_cache_config says. Both are pinned.

pslr_names_its_list <- "psl_identity" %in% getNamespaceExports("pslr")

psl_use_urls <- c("http://a.foo.zzcustom/", "http://b.h.co.uk/x")

local_custom_list <- function(env = parent.frame()) {
  withr::defer({
    pslr::psl_use("bundled")
    rurl_clear_caches()
  }, envir = env)
  rurl_clear_caches()
  withr::local_tempfile(fileext = ".dat", .local_envir = env, lines = c(
    "// ===BEGIN ICANN DOMAINS===", "com", "zzcustom",
    "// ===END ICANN DOMAINS===",
    "// ===BEGIN PRIVATE DOMAINS===", "blogspot.com",
    "// ===END PRIVATE DOMAINS==="
  ))
}

# What depends on the list: the accessors, the parse columns and the checks.
answers <- function(...) {
  parsed <- safe_parse_urls(psl_use_urls, ...)
  list(
    domain = get_domain(psl_use_urls, ...),
    tld = get_tld(psl_use_urls, ...),
    subdomain = get_subdomain(psl_use_urls, ...),
    status = get_parse_status(psl_use_urls, ...),
    columns = parsed[c("host", "domain", "tld", "parse_status")]
  )
}

test_that("cached answers follow pslr::psl_use()", {
  custom_list <- local_custom_list()
  bundled <- answers()
  expect_identical(bundled$domain, c(NA, "h.co.uk"))
  expect_identical(bundled$subdomain[[2L]], "b")

  pslr::psl_use("path", custom_list)
  custom <- answers()
  rurl_clear_caches()
  fresh <- answers()
  expect_identical(fresh$domain, c("foo.zzcustom", NA))
  expect_identical(fresh$tld, c("zzcustom", NA))
  expect_identical(custom, if (pslr_names_its_list) fresh else bundled)

  # And back again: the entries of both lists can live side by side.
  pslr::psl_use("bundled")
  back <- answers()
  expect_identical(back, if (pslr_names_its_list) bundled else fresh)
})

test_that("without an identity the parse key stays as it was", {
  custom_list <- local_custom_list()
  local_mocked_bindings(.psl_default_identity = function() "")
  expect_identical(.engine_cache_token(NULL), "")
  before <- answers()
  pslr::psl_use("path", custom_list)
  expect_identical(answers(), before)
  rurl_clear_caches()
  expect_identical(get_domain(psl_use_urls), c("foo.zzcustom", NA))
})

test_that("an engine over the session's list shares its cache entries", {
  local_custom_list()
  get_domain(psl_use_urls)
  entries <- function() {
    info <- rurl_cache_info()
    info$entries[info$cache == "full_parse"]
  }
  before <- entries()
  get_domain(psl_use_urls, engine = pslr::psl_engine())
  expect_identical(entries() - before, if (pslr_names_its_list) 0L else 2L)
})
