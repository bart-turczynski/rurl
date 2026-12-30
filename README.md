
# rurl <img src="man/figures/logo.png" align="right" height="139" alt="hex logo, white on black" />

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/rurl)](https://CRAN.R-project.org/package=rurl)
[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/rurl)](https://CRAN.R-project.org/package=rurl)
[![CRAN
checks](https://badges.cranchecks.info/worst/rurl.svg)](https://cran.r-project.org/web/checks/check_results_rurl.html)
[![r-universe](https://bart-turczynski.r-universe.dev/rurl/badges/version)](https://bart-turczynski.r-universe.dev/rurl)
[![Pipeline](https://gitlab.com/bart-turczynski/rurl/badges/main/pipeline.svg)](https://gitlab.com/bart-turczynski/rurl/-/pipelines)
[![Coverage](https://gitlab.com/bart-turczynski/rurl/badges/main/coverage.svg)](https://gitlab.com/bart-turczynski/rurl/-/pipelines)
[![Docs](https://img.shields.io/website?url=https%3A%2F%2Fbart-turczynski.gitlab.io%2Frurl%2F&label=docs&logo=gitlab&logoColor=white&up_message=pkgdown&up_color=1f75cb)](https://bart-turczynski.gitlab.io/rurl/)
[![Latest
release](https://img.shields.io/gitlab/v/release/bart-turczynski%2Frurl)](https://gitlab.com/bart-turczynski/rurl/-/releases)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Project Status:
Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.20972584.svg)](https://doi.org/10.5281/zenodo.20972584)
[![Zenodo](https://img.shields.io/badge/Zenodo-all_software-1682D4?logo=zenodo&logoColor=white)](https://zenodo.org/search?q=metadata.creators.person_or_org.identifiers.identifier:0000-0002-8788-7980)
[![OpenSSF Best
Practices](https://www.bestpractices.dev/projects/13394/badge)](https://www.bestpractices.dev/projects/13394)
[![License](https://img.shields.io/gitlab/license/bart-turczynski%2Frurl)](https://gitlab.com/bart-turczynski/rurl/-/blob/main/LICENSE.md)
[![Dependencies](https://tinyverse.netlify.app/badge/rurl)](https://CRAN.R-project.org/package=rurl)
[![Last
commit](https://img.shields.io/gitlab/last-commit/bart-turczynski%2Frurl)](https://gitlab.com/bart-turczynski/rurl/-/commits/main)
[![FOSSA
license](https://app.fossa.com/api/projects/custom%2B62973%2Fgit%2Bgitlab.com%2Fbart-turczynski%2Frurl.svg?type=shield&issueType=license)](https://app.fossa.com/projects/custom%2B62973%2Fgit%2Bgitlab.com%2Fbart-turczynski%2Frurl?ref=badge_shield&issueType=license)
[![FOSSA
security](https://app.fossa.com/api/projects/custom%2B62973%2Fgit%2Bgitlab.com%2Fbart-turczynski%2Frurl.svg?type=shield&issueType=security)](https://app.fossa.com/projects/custom%2B62973%2Fgit%2Bgitlab.com%2Fbart-turczynski%2Frurl?ref=badge_shield&issueType=security)
<!-- badges: end -->

`rurl` reads, cleans, compares and joins web addresses (URLs) in R. It
takes a whole column of addresses at once and returns `NA` for a row it
can’t read.

## Installation

``` r
# From CRAN
install.packages("rurl")

# From r-universe
install.packages(
  "rurl",
  repos = c("https://bart-turczynski.r-universe.dev", "https://cloud.r-project.org")
)

# Development version from GitLab
# install.packages("remotes")
remotes::install_gitlab("bart-turczynski/rurl")
```

## Start here

One page often appears under many addresses. This gives each page one:

``` r
library(rurl)

urls <- c(
  "HTTP://www.Example.com/shop/index.html?utm_source=news#top",
  "https://example.com/shop/",
  "https://example.com/shop/shoes"
)
tidy_url(urls)
#> [1] "https://example.com/shop"       "https://example.com/shop"
#> [3] "https://example.com/shop/shoes"
```

A tidy address has `https`, no `www.`, no trailing slash, no index page,
no query, no port and no `#fragment`.

## What do you want to do?

| You want | Use |
|----|----|
| one tidy address per page | `tidy_url(x)` |
| the same, but keep `?id=7` and drop trackers | add `query = "drop_trackers"` |
| the same, but leave `www.` and the slash alone | add `keep = c("www", "trailing_slash")` |
| to accept addresses without `https://` | add `missing_scheme = "https"` |
| one part of the address | `get_host()`, `get_domain()`, `get_path()`, `get_query()` and others |
| all parts, as a data frame | `safe_parse_urls()` |
| to find the addresses that can’t be read | `get_parse_status(x) == "error"` |
| the whole address, exactly as a browser would write it | `serialize_url()` |
| to compare rurl with another URL parser | `serialize_url()`; see `vignette("comparing-parsers")` |
| to find the same address in two spellings | `get_url_key()` |
| to join two tables by address | `url_left_join()` and its family |
| to turn a relative link into a full address | `resolve_url(link, page)` |
| to check an address before you download it | `get_host()`, then download `serialize_url()` |
| to show an address to a person, password hidden | `format_url()` |
| to see where browsers and RFC 3986 disagree | `url_readings()` |

## How it fits together

rurl decides what to let in, reads the address once by the rules of one
standard, and builds every result from that one reading:

    URL -> what to let in -> read it as WHATWG or RFC 3986 -> one reading
                                                                |- parts          get_host() ...
                                                                |- standard form  serialize_url()
                                                                |- tidy address   tidy_url()
                                                                |- match key      get_url_key(), joins

The default is the WHATWG URL Standard, which browsers follow. You don’t
have to choose a standard to start.

The last three results answer different questions, so pick by the
question:

``` r
u <- "https://User:pw@EXAMPLE.com:8080/%7Ea?q=1#f"
serialize_url(u)                   # what is this address, by the standard?
#> [1] "https://User:pw@example.com:8080/%7Ea?q=1#f"
tidy_url(u, query = "drop")        # which page is it, for a report?
#> Dropped ports: 8080. To keep them: keep = "port".
#> [1] "https://example.com/%7Ea"
get_url_key(u) == get_url_key("https://example.com:8080/%7Ea?q=1") # the same?
#> [1] TRUE
```

## Tidy addresses

Some parameters choose the content of a page, so `tidy_url()` tells you
when it drops one that isn’t a known tracker. Keep them, and drop only
trackers such as `utm_source` and `gclid`:

``` r
u <- "https://www.example.com/watch/?v=abc&utm_source=news"
tidy_url(u)
#> Dropped the query, including: v.
#> To keep some: params_keep = "v". To hide this message: query = "drop".
#> [1] "https://example.com/watch"
tidy_url(u, query = "drop_trackers")
#> [1] "https://example.com/watch?v=abc"
tidy_url(u, params_keep = "v")
#> [1] "https://example.com/watch?v=abc"
```

`params_keep` keeps only the parameters you list. `query = "drop"` drops
them all, without a message. If paths hold accents, add
`path_encoding = "decode"`, or `/café` and `/caf%C3%A9` stay two
addresses.

An address without a scheme gives `NA`, because the standard needs one.
If your list has such rows, say which scheme they stand for:

``` r
tidy_url(c("example.com/a", "//example.com/b"), missing_scheme = "https")
#> [1] "https://example.com/a" "https://example.com/b"
```

`example.com:8080/d` and `localhost:3000/x` are a trap: the standard
reads the part before the colon as a scheme, so they are URLs, but
without a host. Find such rows with `is.na(get_host(x))`.

Most functions take this option, but not `get_url_key()` and the joins.
Use it only for a list of web addresses. Among links taken from a page,
`page.php?id=1` would become `https://page.php`.

`keep` leaves a part as it is. `example.com:8080` can be another site
than `example.com`, so a message tells you when such a port goes. Keep
it if both are in your list. An http address then stays http:

``` r
u <- c("http://example.com/a", "http://example.com:8080/a")
tidy_url(u, keep = "port")
#> [1] "https://example.com/a"     "http://example.com:8080/a"
```

For another form, such as one that adds `www.` or keeps `http`, see
`get_clean_url()`, which has an option for each step.

Not sure which parameters matter? Count them first. `would_drop` marks
what `query = "drop_trackers"` removes:

``` r
query_param_summary(c(
  "https://example.com/?utm_source=news&id=42",
  "https://example.com/?id=99"
))[c("param", "n_urls", "would_drop")]
#>        param n_urls would_drop
#> 1 utm_source      1       TRUE
#> 2         id      2      FALSE
```

## Read the parts

``` r
u <- "https://www.blog.example.co.uk/path?a=1&b=2#top"
get_host(u)
#> [1] "www.blog.example.co.uk"
get_domain(u)
#> [1] "example.co.uk"
get_subdomain(u)
#> [1] "www.blog"
get_query(u, format = "list")
#> [[1]]
#> [[1]]$a
#> [1] "1"
#>
#> [[1]]$b
#> [1] "2"
safe_parse_urls(c(u, "not a url"))[c("host", "path", "parse_status")]
#>                     host  path parse_status
#> 1 www.blog.example.co.uk /path           ok
#> 2                   <NA>  <NA>        error
```

The domain comes from the Public Suffix List, so `example.co.uk` is
found correctly. The parts always describe the address you gave. For
those of the tidy address, write `get_host(tidy_url(u))`.

## Match and join

`get_url_key()` tells whether two addresses are the same one, spelled
differently. Capitals in the host, `:443` on https, `/a/../b`, a user
name and the `#fragment` don’t count. The query, a trailing slash,
`www.` and `http` against `https` do. The joins use this key:

``` r
clicks <- data.frame(url = c("https://Example.com:443/a", "http://example.com/b"),
                     clicks = c(12, 7))
crawl <- data.frame(url = c("https://example.com/a#top", "https://example.com/b"),
                    status = c(200, 404))
url_left_join(clicks, crawl, by = "url")
#>                       url.x clicks                     url.y status
#> 1 https://Example.com:443/a     12 https://example.com/a#top    200
#> 2      http://example.com/b      7                      <NA>     NA
```

To treat `http` and `https` as the same page, pass
`policy = url_key_policy(scheme_equality = "http_https")`. An address
without a scheme matches neither, so put `https://` in front of such
rows first.

To ignore `www.` or a trailing slash too, tidy both columns with
`tidy_url()` and `merge()` on the result. `vignette("getting-started")`
shows how, and what to watch for.

## Check an address before you download it

Programs can read one address differently. Here a browser and rurl see
`example.com`, but curl would connect to `evil.example`:

``` r
u <- "http://example.com\\@evil.example/"
get_host(u)
#> [1] "example.com"
serialize_url(u)
#> [1] "http://example.com/@evil.example/"
```

So check the host, then download the string that `serialize_url()`
returns, never the original. More in `vignette("url-standard")`.

## The options

Each function shows the few options that belong to its question. The
rare ones go behind them by name, and `?rurl_options` explains them all:

| Group | Options | What they change |
|----|----|----|
| Tidying | `keep`, `query`, `params_keep`, `params_drop` in `tidy_url()` | only the tidy address |
| What to let in | `missing_scheme`, `scheme_acceptance` | which addresses are read at all |
| Display | `host_encoding`, `path_encoding` | how international names and paths are spelled |
| Domain list | `tld_source` | where the registrable domain starts |
| Standard | `url_standard` | how an address is read |

`get_clean_url()` and `safe_parse_urls()` also take the options of rurl
3. Where another function has a better name for one, the old name still
works there and a warning gives the new one.

## Documentation

- `vignette("getting-started")` walks through the tasks above. It is
  also
  [online](https://bart-turczynski.gitlab.io/rurl/articles/getting-started.html).
- `vignette("upgrading")` is for code written for rurl 3: what 4.0.0
  reads differently, and what to write instead.
- `vignette("comparing-parsers")` shows how to compare rurl with another
  parser: which function answers which question, and with which
  settings.
- `vignette("url-standard")` explains the two standards. It is also
  [online](https://bart-turczynski.gitlab.io/rurl/articles/url-standard.html).
- The [reference
  index](https://bart-turczynski.gitlab.io/rurl/reference/) lists every
  function.

rurl remembers addresses it has read, which makes repeated calls fast.
`rurl_cache_info()`, `rurl_clear_caches()` and `rurl_cache_config()`
show, empty and limit that memory.

## Public Suffix List

The [`pslr`](https://CRAN.R-project.org/package=pslr) package holds the
Public Suffix List and finds the domain and suffix for `rurl`. To use
the newest list, call `pslr::psl_refresh(activate = TRUE)` and then
`rurl_clear_caches()`.

## Acknowledgments

These packages build on data, libraries, and prior work from many
others. See [ACKNOWLEDGMENTS.md](ACKNOWLEDGMENTS.md) for the full list
of thanks.

## Related packages

`rurl` is part of a small ecosystem of R packages by the same author:

- **[pslr](https://CRAN.R-project.org/package=pslr)** — the Public
  Suffix List engine that powers domain and TLD extraction in `rurl`.
  Use it directly when you need raw eTLD / registrable-domain queries
  without full URL parsing.
- **[punycoder](https://CRAN.R-project.org/package=punycoder)** — the
  Punycode and IDNA codec that `rurl` uses for internationalized host
  handling. Useful on its own for host normalization and Unicode ↔ ACE
  round-trips.
- **[raddr](https://CRAN.R-project.org/package=raddr)** — reads the IP
  addresses in hosts for `rurl`. Use it directly to see how the
  standards read one address, or whether an address is private or
  reserved.

## Citation

If you use `rurl` in your work, please cite it. Run `citation("rurl")`
for the current citation, or see [`CITATION.cff`](CITATION.cff).

Each release is archived on Zenodo. Cite the concept DOI
[10.5281/zenodo.20972584](https://doi.org/10.5281/zenodo.20972584) to
refer to the software in general (it always resolves to the latest
version), or the version-specific DOI shown on the [Zenodo
record](https://doi.org/10.5281/zenodo.20972584) for a particular
release.

## Code of Conduct

Please note that this package is released with a [Contributor Code of
Conduct](CODE_OF_CONDUCT.md). By contributing to this project, you agree
to abide by its terms.

## License

MIT © 2026 Bart Turczynski
