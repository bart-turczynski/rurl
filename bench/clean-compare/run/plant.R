# Faults planted in rurl, one per run: FAULT names it. Loaded by rurl.R as its fourth argument. The first ones are old faults of rurl.
ns <- asNamespace("rurl")
put <- function(name, f) {
  if (!exists(name, ns, inherits = FALSE)) stop("no function ", name, ": the plant has to follow a rename")
  if (is.function(f)) environment(f) <- ns
  assignInNamespace(name, f, "rurl")
}
change <- function(name, from, to) { # replace text in a function; stops if it isn't there
  old <- deparse(get(name, ns), width.cutoff = 500L)
  new <- gsub(from, to, old, fixed = TRUE)
  if (identical(old, new)) stop("nothing to change in ", name)
  put(name, eval(parse(text = new)))
}
old <- function(name) get(name, ns)
wrap <- function(name, after) { # change what a function gives back; `after` gets the result and its first argument
  f <- old(name)
  assignInNamespace(name, eval(bquote(function(...) .(after)(.(f)(...), ..1))), "rurl")
}
faults <- list(
  "82-plus" = function() change(".join_query_pairs", "collapse = \"&\")", "collapse = \"&\") |> gsub(pattern = \"+\", replacement = \"%2B\", fixed = TRUE)"),
  "83-wrong-host" = function() wrap(".whatwg_host_presentation_vec", function(x, y) sub("xn--evil-.", "evil.", sub("xn--8i7caa.", "www.", x, fixed = TRUE), fixed = TRUE)),
  "90-www.de" = function() put(".www_is_registered_vec", function(host, elig, engine) rep(FALSE, length(host))),
  "107-port-https" = function() {
    change(".clean_scheme_vec", "opts$http_with_port", "FALSE")
  },
  "134-filter-rewrites" = function() put(".join_query_pairs", function(key, value, has_eq) {
    paste0(key, "=", vapply(value, function(v) utils::URLencode(utils::URLdecode(v), reserved = TRUE), ""), collapse = "&")
  }),
  "136-www.kobe.jp" = function() change(".www_is_registered_vec", "!is.na(decomp$suffix)", "FALSE"),
  "143-www-before-co.uk" = function() put(".add_www_vec", function(host, engine, tld_source) paste0("www.", host)),
  "glob-dot" = function() change(".glob_to_regex", "\\\\\\\\\\\\1", "\\\\1"),
  "sort-values" = function() change("._query_surviving_pairs", "occurrences$raw_key[idx]", "paste0(occurrences$raw_key, occurrences$raw_value)[idx]"),
  "port-by-new-scheme" = function() change(".clean_url_web_vec", "port_scheme = a$raw_scheme", "port_scheme = a$final_scheme"),
  "one-level-too-many" = function() { f <- old(".apply_subdomain_policy_vec")
    assignInNamespace(".apply_subdomain_policy_vec", eval(bquote(function(final_host, domain, subdomain_levels_to_keep, ...) .(f)(final_host, domain, if (!is.null(subdomain_levels_to_keep)) max(0, subdomain_levels_to_keep - 1), ...))), "rurl") },
  "query-lower" = function() change(".clean_query_vec", "query[semantic] <- a$filtered_query[semantic]", "query[semantic] <- tolower(a$filtered_query[semantic])"),
  "login-stays-in-jdbc" = function() change(".drop_opaque_logins", "list(path = path, refuse = refuse)", "list(path = a$raw_path, refuse = refuse)"),
  "slash-gone" = function() wrap("get_clean_url", function(x, y) sub("([^/])/$", "\\1", x)),
  "2F-decoded" = function() wrap("get_clean_url", function(x, y) gsub("%2F", "/", x, fixed = TRUE)),
  "upper-escapes" = function() wrap("get_clean_url", function(x, y) gsub("%2f", "%2F", x, fixed = TRUE)),
  "rows-shifted" = function() wrap("get_clean_url", function(x, y) c(x[-1], x[1])),
  "one-NA" = function() wrap("get_clean_url", function(x, y) replace(x, length(x), NA)),
  "one-short" = function() wrap("get_clean_url", function(x, y) x[-1]),
  "a-warning" = function() wrap("get_clean_url", function(x, y) { warning("odd"); x })
)
if (Sys.getenv("FAULT") == "list") { cat(names(faults), sep = "\n"); quit() }
faults[[Sys.getenv("FAULT")]]()
get_clean_url <- NULL; rm(get_clean_url)
