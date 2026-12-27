# Simpler options for rurl

- **Status:** accepted by the maintainer on 2026-12-25, for rurl 4.0.0. Section 1
  has the decisions. Built in #105 (steps 1 to 3), #106 (steps 4 to 6) and #107;
  [ADR 0021](../adr/0021-one-function-per-question.md) records it.
- **Date:** 2026-12-25
- **Issue:** rurl#57
- **Measured on:** batch 8 of the 4.0.0 work (`7bea4f8e`), if nothing else is
  said, with a trial in a scratch copy, not on any branch. The trial predates the
  decisions: it calls the new function `clean_url()`, stops on all 55 old names
  (section 6, strict), keeps ports other than the default one, and has neither the
  messages about a dropped query or port nor the value `"add"`.
- **Changed since:** `query_param_summary()` takes `query`, `params_keep`,
  `params_drop` and `missing_scheme` with the rules of `tidy_url()` (#106, comment of
  2026-12-26). Section 5 still lists it under "No change".

## 1. The page for Bart

### The problem

You want tidy addresses for a report, but `www.` and the slash at the end must
stay as they are. You ask rurl to keep them:

```r
get_clean_url("https://shop.example.com/a", profile = "seo",
              www_handling = "keep", trailing_slash_handling = "keep")
#> "https://www.shop.example.com/a/"
```

rurl added a `www.` and a slash that were never there. For these two options
`"keep"` means "every address must have one", and "leave it alone" is `"none"`.
For http and https, `"keep"` does mean "leave it alone". I gave seven fresh coding
agents only the short description and the argument list. All seven wrote these two
`"keep"`s.

That is one of 26 options in one flat list. The ten common tasks in section 4 need
8 of them.

### The design

One function per question, and only the options that belong to the question. The
tidy address gets its own function, `tidy_url()`. `get_clean_url()` stays, for old
code, with one change (decision 10).

**1. A tidy address per page**

```r
x <- "http://www.example.com/shoes/?id=7&utm_source=news"

get_clean_url(x, profile = "seo")   # before
tidy_url(x)                        # after
#> "https://example.com/shoes"
```

`tidy_url()` also shows a message here, because `id` is not a known tracker (decision 8).

**2. The same, but keep the query and drop the trackers**

```r
get_clean_url(x, profile = "seo", query_handling = "filter")   # before
tidy_url(x, query = "drop_trackers")                          # after
#> "https://example.com/shoes?id=7"
```

**3. Leave `www.` and the slash alone**

```r
y <- "https://shop.example.com/a/"

get_clean_url(y, profile = "seo",                              # before
              www_handling = "none", trailing_slash_handling = "none")
tidy_url(y, keep = c("www", "trailing_slash"))                # after
#> "https://shop.example.com/a/"
```

**4. Addresses that people typed, without `https://`**

```r
z <- c("example.com/a", "//example.com/a")

get_clean_url(z, profile = "seo", scheme_policy = "infer",     # before
              scheme_relative_handling = "https")
tidy_url(z, missing_scheme = "https")                         # after
#> "https://example.com/a" "https://example.com/a"

get_host(z, scheme_policy = "infer")                           # before
#> "example.com" NA
get_host(z, missing_scheme = "https")                          # after
#> "example.com" "example.com"
```

**5. A link found on a page**

```r
resolve_url("?page=2", "https://example.com:8080/list")
#> "https://example.com/list"               # before: another site, first page
#> "https://example.com:8080/list?page=2"   # after: the address of the link
```

`tidy_url()` is for reports and lists of pages. Two different pages can get the same
tidy address: example 1 drops `id=7`. To open a page or to match two tables, use
`serialize_url()` and `url_left_join()`, as today.

### 4.0.0 or 5.0.0?

**4.0.0.** I ran the rurl calls of our released packages and of their coming
versions, with their own arguments, on 449 URLs. The design changes none of the
results.

Two packages have to be on CRAN before rurl 4.0.0: **ssrfr 1.1.0** and **pagerankr
0.2.0**. Both are already planned in that order. The reason is not this design. The
versions on CRAN now fail some of their own tests with rurl 4.0.0 as it stands,
because addresses without a scheme are no longer read as `http://`. The design adds no
order conflict of its own. Section 7 names the calls.

There is also a reason not to wait. 4.0.0 already asks users of 3.1.0 to add
`scheme_policy` and `scheme_relative_handling` to their code. If the new names came
in 5.0.0, they would have to change the same lines twice, or rurl would have to carry
both sets of names from then on.

A user of 3.1.0 meets three answers that change without a message because of this
design: `resolve_url()`, as in example 5; `get_query()` with `params_keep` or
`params_drop`, which ignored these lists until now and will obey them; and
`profile = "seo"`, which drops every port, or leaves an http address on http if the call
keeps its port (decision 10).

### Decisions, 2026-12-25

Bart gave the list to three independent judges, who did not see each other's answers
or a recommendation (Claude Opus, GPT Astra and Gemini Neon, all on high): "if they all
agree, that's what we do; if there's disagreement, suggest the best pick or
combination." All three agreed on 1, 3, 4, 5, 6 and 9. Bart then answered "yes to all"
to the proposals for 2, 7 and 8. Decision 10 came later the same day, from Bart alone.

1. **A new function gives the tidy form, and `get_clean_url()` stays beside it.** Old
   code gets the same addresses as before, apart from decision 10. The price is two
   functions for a related job.
2. **Old option names: the middle way** (section 6, "mixed"). The 27 that can't change
   the answer stop with an error. The 28 with a replacement keep working, with a warning
   that gives the new way, until 5.0.0. The 6 that our packages on CRAN need keep
   working in silence. Opus and Astra chose this. Neon chose strict, so that old names
   don't live on unnoticed; the warning is there for that reason.
3. **All of it in 4.0.0**, after rurl-10 and before the release branch.
4. **`resolve_url()` returns the whole address**, as in example 5. The whole address
   also shows a user name, a password and the `#` part, if the page's address or the
   link has them. The help and `NEWS.md` say so.
5. **The column `clean_url` of `safe_parse_urls()` stays as it is, and the new function
   gets another name.** Without a profile, the column shows an older, half-clean form
   (http and `www.` stay). One name must not stand for two results. With
   `profile = "seo"`, the column follows decision 10.
6. **`keep` in the new function means "leave it alone".** Bart on the old options:
   "'keep' is a phrase I really regret. The idea was: 'keep if present, add if
   missing'". So `www_handling` and `trailing_slash_handling` get a second value for
   that, `"add"`. The help shows `"add"`, and `"keep"` keeps working with its old meaning,
   in silence.
7. **The new function is `tidy_url()`.** Astra chose this name. Neon preferred
   `canonicalize_url()`, because "tidy" in R often means "returns a table". But
   "canonical" suggests that the address still means the same page, and the tidy form
   can drop parts that matter.
8. **The whole query goes by default, and `tidy_url()` says so when it may matter.**
   Bart: "a clean URL is one that goes from the protocol to the potential trailing slash
   and no further". That is also ADR 0017. But some sites, Shopify for one, use
   parameters for content. So a call that names no option for the query shows one message
   if it dropped a parameter that is not a known tracker (section 4). Dropping only
   trackers is no good default: rurl can't know what matters on a site, and the short
   built-in list leaves `srsltid=` or Shopify's `_pos=`, `_sid=` and `_ss=` in place. For a shop,
   `params_keep = c("variant", "page")` is the better tool, and `query_param_summary()`
   shows what there is to choose from.
9. **punycoder keeps Unicode 16.0.0**, if its table rework delivers the saving
   (punycoder#24). It is not part of this design.
10. **A tidy address has no port** (rurl#107). `http://example.com:8080/a` became
    `https://example.com:8080/a`, which often doesn't open. Bart called that "a clear bug",
    and "most seo would find ports surprising when cleaning urls". So `tidy_url()` and
    `profile = "seo"` drop every port, and both give `https://example.com/a`.
    `tidy_url()` shows a message if a dropped port may matter, and `keep = "port"` keeps
    it (section 4). An http address that shows its port stays http, also in an old call
    that keeps ports with `port_handling`. `get_clean_url()` stays silent. The price: a site on `:8080` that is
    really another site gets the address of the main one. Without a profile,
    `get_clean_url()` already drops every port.

## 2. What goes wrong today

### What the options do

A run of 24 options of `safe_parse_urls()`, and of the options of the functions for
one part, over 452 URLs and both standards showed what each one can change (batch 6,
`334dbeaa`; batch 8, on top of it, changes only documentation):

- 15 options changed only the column `clean_url`, 8 changed how a URL is read, and
  one, `params_case_sensitive`, belongs to the first group but had no URL to show
  it. All stand in one list. `engine` and the second spelling
  `path_normalisation` were not run.
- 27 arguments on 13 functions change no answer, and the code shows why: they only
  reach the clean URL, which these functions don't return. For one of them, the second
  spelling `path_normalisation` in `get_path()`, only the code says so. The same goes
  for `engine` in `get_host()`, which makes 28.
- Three names choose the standard (`url_standard`, `standard`, `profile`), two
  choose the domain list (`source`, `tld_source`), and two decide about an address
  without a scheme (`scheme_policy`, `scheme_relative_handling`).

They are worse than useless, because **in 3.1.0 many of them worked**:

| Call | 3.1.0 | 4.0.0 as planned |
|---|---|---|
| `get_path("https://example.com/a/", trailing_slash_handling = "strip")` | `/a` | `/a/`, no message |
| `get_path("https://example.com/a/index.html", index_page_handling = "strip")` | `/a` | `/a/index.html`, no message |
| `get_scheme("http://example.com/", protocol_handling = "https")` | `https` | `http`, no message |
| `get_host("https://www.example.com/", www_handling = "strip")` | `example.com` | an error |

### What fresh readers do

**With the help pages, and free to run code**, three readers each solved ten tasks
with today's pages, as batch 8 rewrote them, and with the pages of the trial. All got
them right, apart from points that the task text left open. So batch 8's text already
prevents most mistakes, for a reader who reads it.

**With only the description and the argument list, and nothing run**, which is how
many calls get written, there were three rounds: ten readers on today's rurl and the
three designs of section 4, eight on today's rurl and a revised Design 1, and four on
its last version. Right answers:

| Task | Today | The last version of Design 1 |
|---|---|---|
| Leave `www.` and the slash | 0 of 7 | 4 of 4 |
| Host and domain of typed addresses, `//` rows included | 1 of 7 | 4 of 4 |
| Drop one parameter and keep the rest, trackers too | 1 of 4 | 4 of 4 |
| Parts with the host in readable letters | 3 of 7 | 4 of 4 |
| Join two tables, http = https | 4 of 7 | 3 of 4 |
| Links to download, no `ftp:` | 6 of 7 | 4 of 4 |
| The other six tasks | all right | all right |

What to know about these numbers:

- The groups are small, and 19 of the 22 readers were the same small model (Claude
  Haiku). The other three were in the later rounds (Claude Sonnet).
- The test shows that the whole of the new design is easier to guess: names,
  descriptions, defaults and shorter lists together. It doesn't show how much each
  of them adds.
- Two rules changed because of it, and that is what the later rounds were for. In
  round one, `query = "filter", params_keep = "id"` kept every parameter but the
  trackers, and all seven readers of the new designs had meant "only `id`". In
  round two, `query = "filter", params_drop = "session"` dropped the trackers too,
  and all four had meant "only `session`". Now a list means exactly itself, and
  `"filter"` is called `"drop_trackers"`.
- One row of one task has two defensible answers (`/a` or `/a/` for
  `/a/index.html` with the slash kept). Both count as right, for every design.
- The one wrong join on the new design is one row, a string that is not a URL. The
  reader used `match()` on keys that were `NA`. `url_left_join()` avoids that. In
  round one, five of the seven readers of the new designs made the same slip.

## 3. Rules the design follows

1. **One question, one function.** The tidy address, the exact address, the key for
   comparing and the parts are four questions.
2. **An option that does nothing is not offered.** Using it stops with an error that
   says what to write.
3. **One thing has one name** in every function. Until 5.0.0, 28 old names still work
   beside the new one, with a warning, and 6 in silence (section 6).
4. **`keep` means "leave it"** in the new function, and a list of parameters means exactly that list.
5. **Few options in the argument list, the rest behind `...`.** They are checked by
   name, and `?rurl_options` describes them.
6. **`...` comes right after the input**, so every option has to be written with its
   full name. R would otherwise take `safe_parse_urls(x, "https")`, which in 3.1.0
   set `protocol_handling`, as `missing_scheme = "https"` without a word, and
   `tidy_url(x, q = "k")` as `query = "keep"`. Both are errors in this design, and so
   is a name given twice. Four functions keep an argument before the `...`, because
   its place and meaning don't change: `check_schemes(x, "https")`,
   `check_hosts(x, "dns")`, `is_valid_host(x, "dns")` and `url_key_policy("rfc3986")`.
7. **The standards don't change** (ADR 0020). No parsed part, no URL key and no
   result of `serialize_url()` changes. This design is about names, and about the
   defaults of the cleaning.

## 4. Three designs

The ten tasks, in the words the readers got, shortened:

| | Task | Today |
|---|---|---|
| t1 | One tidy address per page | `get_clean_url(u, profile = "seo")` |
| t2 | The same, drop only trackers, some rows lack `https://` or `https:` | `get_clean_url(u, profile = "seo", query_handling = "filter", scheme_policy = "infer", scheme_relative_handling = "https")` |
| t3 | The same, keep only `id` and `page` | `get_clean_url(u, profile = "seo", query_handling = "allow", params_keep = c("id", "page"))` |
| t4 | The same, leave `www.` and the slash | `get_clean_url(u, profile = "seo", www_handling = "none", trailing_slash_handling = "none")` |
| t5 | Host and domain of typed addresses | `safe_parse_urls(u, scheme_policy = "infer", scheme_relative_handling = "https")[c("host", "domain")]` |
| t6 | The exact address a browser opens | `serialize_url(u)` |
| t7 | Join two tables, http and https are one | `url_left_join(a, b, by, policy = url_key_policy(scheme_equality = "http_https"))` |
| t8 | RFC 3986's own normalized form | `serialize_url(u, standard = "rfc3986", form = "normalized")` |
| t9 | Links on a page to full addresses | `resolve_url(l, p, output = "serialized")` |
| t10 | Parts, host in readable letters | `safe_parse_urls(u, host_encoding = "unicode")` |

`by` stands for the names of the two columns. t9 then needs one more line in every
design, which sets links other than http and https to `NA`. All three designs use the
last version of the names and rules, so that only their shape differs.

### Design 1: one function per question, few options each

`tidy_url()` is new and gives today's `profile = "seo"`, without the ports. The functions
that take `scheme_policy` today, the parse functions and `serialize_url()` get
`missing_scheme`, and so does `tidy_url()` (section 5). Everything else is either the
function's own question or rare.

```r
tidy_url(url, ..., keep = NULL, query = c("drop", "drop_trackers", "keep"),
          params_keep = NULL, params_drop = NULL,
          missing_scheme = NULL, url_standard = "whatwg")
safe_parse_urls(url, ..., missing_scheme = NULL, url_standard = "whatwg")
get_host(url, ..., missing_scheme = NULL,
         host_encoding = c("keep", "idna", "unicode"), url_standard = "whatwg")
```

`keep` takes any of `"http"`, `"www"`, `"port"`, `"trailing_slash"` and `"index_page"`. The
rules for parameters, with `?id=1&utm_source=2&ref=3`:

| Call | Query | Rule |
|---|---|---|
| no option | none | a message, if a dropped parameter is not a known tracker |
| `query = "drop"` | none | no message |
| `query = "drop_trackers"` | `id=1&ref=3` | drops the known trackers |
| `query = "keep"` | all | |
| `params_keep = "id"`, alone or with `query = "keep"` or `"drop"` | `id=1` | only these stay |
| `params_drop = "ref"`, alone or with `query = "keep"` | `id=1&utm_source=2` | only these go |
| `params_drop = "ref", query = "drop_trackers"` | `id=1` | these go, and the trackers |
| `params_keep` with `query = "drop_trackers"` | error | could mean "only these" or "spare these trackers" |
| `params_drop` with `query = "drop"`, or both lists | error | they contradict each other |
| `sort_params`, `empty_param_handling`, `params_case_sensitive` or `decode_plus` with `query = "drop"` or without `query`, if there is no list | error | the query is gone, so they would do nothing |
| `params_case_sensitive` with `query = "keep"` and no list | error | there are no names to compare |

`get_query()` follows the same rules, but there no option means `query = "keep"`, so
`get_query(x, sort_params = TRUE)` works. The
rules look at the options, not at what is left of one URL: `params_drop = "*"` with
`sort_params = TRUE` is allowed. `query` takes its three values in full, not
shortened. An empty list is a list: `params_keep = character()` keeps none, and
`params_drop = character()` drops none. `NULL` is the same as leaving the option out. `*` in a name stands for any text, and letter case doesn't
count unless `params_case_sensitive = TRUE`.

**The message about a dropped query** (decision 8):

```r
tidy_url(c("https://example.com/shoes?variant=42&utm_source=news",
           "https://example.com/shoes?page=2"))
#> Dropped the query, including: variant, page.
#> To keep some: params_keep = c("variant", "page"). To hide this message: query = "drop".
#> "https://example.com/shoes" "https://example.com/shoes"
```

- It comes only from `tidy_url()`, and only if the call names no option for the query:
  neither `query` nor `params_keep` or `params_drop` (`NULL` counts as not named). `get_clean_url()` stays silent.
- It is a `message()` of class `rurl_query_dropped`, not a warning, and there is at most one per
  call, however many URLs there are.
- It names parameters that the built-in tracker list doesn't know, those on the most URLs
  first, then in the order they appear, and at most five. If there are more, it gives their number and points to
  `query_param_summary()`.
- The names come from the URLs, so somebody else may have written them. The message
  shortens long ones and escapes control characters, line breaks and quotes. The advice
  `params_keep = c(...)` lists only names that are shown unchanged and hold no `*`. If
  there are none, that sentence is left out.
- Only trackers in the query, an empty query, or a row that gives `NA`: no message.

**Ports** (decision 10):

| Address | `tidy_url()` and `profile = "seo"` | with `keep = "port"` |
|---|---|---|
| `http://example.com:80/a` | `https://example.com/a` | `https://example.com/a` |
| `https://example.com:443/a` | `https://example.com/a` | `https://example.com/a` |
| `http://example.com:443/a` | `https://example.com/a` | `http://example.com:443/a` |
| `https://example.com:80/a` | `https://example.com/a` | `https://example.com:80/a` |
| `http://example.com:8080/a` | `https://example.com/a`, with a message from `tidy_url()` | `http://example.com:8080/a` |
| `https://example.com:8443/a` | `https://example.com/a`, with a message from `tidy_url()` | `https://example.com:8443/a` |

- `keep = "port"` shows a port unless it is the default one of the address's own scheme.
  An http address that shows a port stays http, because https on the same port is
  another address, and often one that doesn't open. https never becomes http.
- In `get_clean_url()`, and in the column `clean_url` of the two parse functions,
  `profile = "seo"` with `port_handling = "strip_default"` or `"keep"` follows the same
  rule: an http address that shows a port stays http. If the call also names
  `protocol_handling`, that value wins.
- An address without a scheme gets the one from `missing_scheme` first, and then follows
  the table.

```r
tidy_url(c("http://example.com:8080/a", "http://example.com:443/a"))
#> Dropped ports: 8080. To keep them: keep = "port".
#> "https://example.com/a" "https://example.com/a"
```

- The message comes only from `tidy_url()`, and only if it dropped a port other than 80,
  443 and the default one of the scheme. A row that gives `NA` doesn't count.
- It is a `message()` of class `rurl_port_dropped`, at most one per call. If there is also
  one about the query, that one comes first. It names at most five ports, those on the
  most URLs first, then in the order they appear, and gives the number of the others. If the call already names a `keep`, the advice repeats it
  with `"port"` added.
- No option hides it. `suppressMessages(tidy_url(x), classes = "rurl_port_dropped")` does,
  and the help says so.

| | Design 1 |
|---|---|
| t1 | `tidy_url(u)` |
| t2 | `tidy_url(u, query = "drop_trackers", missing_scheme = "https")` |
| t3 | `tidy_url(u, params_keep = c("id", "page"))` |
| t4 | `tidy_url(u, keep = c("www", "trailing_slash"))` |
| t5 | `get_host(u, missing_scheme = "https")`, `get_domain(u, missing_scheme = "https")` |
| t6 | `serialize_url(u)` |
| t7 | as today |
| t8 | `serialize_url(u, url_standard = "rfc3986", form = "normalized")` |
| t9 | `resolve_url(l, p)` |
| t10 | `safe_parse_urls(u, host_encoding = "unicode")` |

- **Mistakes a user can make.** Take `tidy_url()` for the address to download, or
  join tables on it. Use the column `clean_url` of `safe_parse_urls()` as if
  `tidy_url()` had made it. Use `missing_scheme` on a list that holds `tel:123`,
  which then reads as a host.
- **Old arguments.** `get_clean_url()` keeps all of them. Section 5 has the table.
- **A caller on CRAN** sees nothing, in either migration version.
- **Cost.** Two functions with close names. A setup used in many calls has to be
  repeated or wrapped.

### Design 2: one options object for all functions

```r
url_options(keep = NULL, query = "drop", params_keep = NULL, params_drop = NULL,
            missing_scheme = NULL, url_standard = "whatwg", form = "source",
            scheme_equality = "exact", host_encoding = "keep",
            tld_source = "all", ...)
tidy_url(url, options = url_options())
get_host(url, options = url_options())
```

| | Design 2 |
|---|---|
| t1 | `tidy_url(u)` |
| t2 | `tidy_url(u, url_options(query = "drop_trackers", missing_scheme = "https"))` |
| t3 | `tidy_url(u, url_options(params_keep = c("id", "page")))` |
| t4 | `tidy_url(u, url_options(keep = c("www", "trailing_slash")))` |
| t5 | `o <- url_options(missing_scheme = "https")`; `get_host(u, o)`, `get_domain(u, o)` |
| t6 | `serialize_url(u)` |
| t7 | `url_left_join(a, b, by, options = url_options(scheme_equality = "http_https"))` |
| t8 | `serialize_url(u, url_options(url_standard = "rfc3986", form = "normalized"))` |
| t9 | `resolve_url(l, p)` |
| t10 | `safe_parse_urls(u, url_options(host_encoding = "unicode"))` |

- **Strong point.** One setup for a whole analysis, written once and passed to every
  function. That suits a package such as pagerankr, and results that somebody else
  has to repeat.
- **Mistakes a user can make.** Set an option that the function doesn't use, as in
  `get_host(u, url_options(keep = "www"))`. rurl then has two bad choices. If it
  ignores the option, we are back at options that do nothing: one reader passed
  `query = "keep"` to the join keys, which never read it. If it refuses, one object
  can't serve all functions any more, which was the point.
- **Old arguments.** Every function would take `options` and, for callers on CRAN,
  the old names too. What wins when both are given needs a rule.
- **A caller on CRAN** sees nothing as long as the old names stay.

### Design 3: read first, then use the result

```r
r <- read_urls(url, missing_scheme = NULL, url_standard = "whatwg",
               host_encoding = "keep", tld_source = "all", ...)
tidy_url(r, keep = NULL, query = "drop", params_keep = NULL, params_drop = NULL, ...)
serialize_url(r, form = "source")
```

| | Design 3 |
|---|---|
| t1 | `tidy_url(u)` |
| t2 | `tidy_url(read_urls(u, missing_scheme = "https"), query = "drop_trackers")` |
| t3 | `tidy_url(u, params_keep = c("id", "page"))` |
| t4 | `tidy_url(u, keep = c("www", "trailing_slash"))` |
| t5 | `read_urls(u, missing_scheme = "https")[c("host", "domain")]` |
| t6 | `serialize_url(u)` |
| t7 | `url_left_join(a, b, by, scheme_equality = "http_https")` |
| t8 | `serialize_url(read_urls(u, url_standard = "rfc3986"), form = "normalized")` |
| t9 | `resolve_url(l, p)` |
| t10 | `read_urls(u, host_encoding = "unicode")[c("host", "port", "path", "query")]` |

- **Strong point.** The choice of standard and of a missing scheme is made once, and
  every later step uses the same reading. That is how rurl works inside. For a long
  crawl it could also save time, which the prototype does not show: it reads again.
- **Mistakes a user can make.** Change the table and expect the next step to use it.
  Both readers did: they set `r$port` or `r$fragment` to `NA` and passed `r` to
  `serialize_url()`. The prototype ignored that. An object that refuses such edits,
  with the table as a separate step, would avoid it, at the cost of one more thing
  to learn.
- **Old arguments.** The cleaning options move to another function, so
  `safe_parse_urls()` and its table would live on next to `read_urls()`.
- **A caller on CRAN** sees nothing only if both sets of functions stay.

### The small version

Design 1 without taking anything away: add `tidy_url()` and `missing_scheme`, and
leave every other argument list as it is. This fixes the mistakes of the quick test
that have to do with cleaning, in half the work. But `safe_parse_urls()` keeps 26
options and gets a 27th, and `get_path(x, trailing_slash_handling = "strip")` still
gives another answer than 3.1.0 without a word. I don't recommend it. It is the part to take
if two batches turn out to be too much before the release.

### Which one

| | Design 1 | Design 2 | Design 3 |
|---|---|---|---|
| Common call | shortest | one more function in most calls | short, two steps in some |
| Option that does nothing | error with the right one | silence, or one object no longer fits all | error |
| Many calls with one setup | repeat or wrap it | strongest | strong |
| New for the user | one function, a few names | an object | a table class and two steps |
| Work | two batches | two to three batches | the most: a class, printing, rules for edited rows |
| Released callers | unchanged | unchanged while old names stay | unchanged while old functions stay |

**Design 1.** The quick test can't decide this: in round one, three readers had
Design 1 and two had each of the others. Apart from the rule for `params_keep`, which
has changed since, only the join went wrong, in each of the three. What decides is what
each design adds. Design 1 adds the least, and a single call, which
is what most people write, is shortest and best checked in it. It also leaves the others
open: an options object can come later for people who repeat a setup.

## 5. Where every old argument goes

`get_clean_url()` keeps all 26 options and their defaults. It and the two parse functions
also take `"add"` for `www_handling` and `trailing_slash_handling` (decision 6): the same
as `"keep"` today, which means "add it if it is missing". As today, a numbered `www2.`
becomes `www.` too. `url_profile()` accepts `"add"` as well, and returns the word that the
call used. This table is for a call
with `profile = "seo"` that moves to `tidy_url()`. A call without a profile gives a
half-clean form that `tidy_url()` doesn't offer: keep `get_clean_url()` there, or
move to the tidy form on purpose. "Rare" means: still accepted, through `...`, and
described on `?rurl_options`.

| Old argument | In `tidy_url()` | Note |
|---|---|---|
| `profile = "seo"`, `"canonical"` | leave out | always on |
| `profile = "whatwg"`, `"browser"`, `"rfc-syntax"` | not offered | stay in `safe_parse_urls()` and `get_clean_url()`. For the exact address: `serialize_url()` |
| `protocol_handling = "https"` | leave out | |
| `protocol_handling = "keep"` | `keep = "http"` | |
| `protocol_handling = "http"`, `"strip"`, `"none"` | not offered | `get_clean_url()` |
| `www_handling = "strip"` | leave out | |
| `www_handling = "none"` | `keep = "www"` | |
| `www_handling = "keep"` (now also `"add"`), `"if_no_subdomain"` | not offered (they add `www.`) | `get_clean_url()` |
| `trailing_slash_handling = "strip"` | leave out | |
| `trailing_slash_handling = "none"` | `keep = "trailing_slash"` | `/a/index.html` then gives `/a/`, no longer `/a` |
| `trailing_slash_handling = "keep"` (now also `"add"`) | not offered (it adds a slash) | `get_clean_url()` |
| `index_page_handling = "strip"` | leave out | |
| `index_page_handling = "keep"` | `keep = "index_page"` | |
| `port_handling = "exclude"`, `"strip_all"` | leave out | |
| `port_handling = "strip_default"` | `keep = "port"` | an http address that shows a port stays http. To force https on it: `get_clean_url()` with this value and `protocol_handling = "https"` |
| `port_handling = "keep"` | not offered (it also shows a default port) | `get_clean_url()` |
| `query_handling = "drop"` | leave out, or `query = "drop"` | the second shows no message |
| `query_handling = "keep"` | `query = "keep"` | |
| `query_handling = "filter"` | `query = "drop_trackers"` | |
| `query_handling = "filter", params_drop = v` | `query = "drop_trackers", params_drop = v` | |
| `query_handling = "allow", params_keep = v` | `params_keep = v` | |
| `query_handling = "filter", params_keep = v` | not offered | "spare one tracker": `get_clean_url()` |
| `scheme_policy = "infer"`, `scheme_relative_handling = "http"` or `"https"` | `missing_scheme = "http"` or `"https"` | one setting for `example.com/a` and `//example.com/a`. The old pair read `example.com/a` as http first, so with `"https"` and `keep = "port"` a written `:80` now stays and a written `:443` goes. Without `keep = "port"` both go. Two different schemes for the two forms: `get_clean_url()` |
| `scheme_policy = "require"`, `scheme_relative_handling = "keep"` | leave out | the default |
| `scheme_relative_handling = "error"` | leave out | WHATWG refuses `//example.com/a` anyway. For RFC 3986: `get_clean_url()` |
| `url_standard` | the same | |
| `source` | rare, as `tld_source` | one name everywhere |
| `path_normalisation` | rare, as `path_normalization` | second spelling of the same argument |
| `case_handling`, `path_normalization`, `subdomain_levels_to_keep`, `host_encoding`, `path_encoding`, `sort_params`, `empty_param_handling`, `params_case_sensitive`, `decode_plus`, `credential_handling`, `scheme_acceptance`, `engine` | rare, same name | starting from the values of `profile = "seo"` |

Most settings translate in full. pagerankr 0.2.0's 22, for example, become

```r
tidy_url(u, keep = c("http", "www", "port", "trailing_slash", "index_page"),
          query = "drop_trackers", missing_scheme = "http",
          host_encoding = "idna", path_encoding = "keep", scheme_acceptance = "web")
```

and give the same 453 results in the trial, which kept these ports without
`keep = "port"`.

### The other functions

Not counting `canonical_join()`, which rurl#8 removes, and the alias
`serialise_url()`, the exported functions have 316 arguments today and 237 after,
`tidy_url()` included and `...` counted as one.

Outside the two parse functions, 92 arguments leave the visible lists. 31 of them
become rare options: `scheme_acceptance` on 21 functions, `engine` on 4, and six for
the query on `get_query()`. The other 61, of 16 names, are what the migration versions
treat differently. "Drops" in the table means: no longer offered. Section 6 says
which of these names still work.

| Function | Change |
|---|---|
| `safe_parse_urls()`, `safe_parse_url()` | From 26 visible options to 2 and `...`. All older options stay accepted, the second spelling `path_normalisation` too: users of pagerankr can pass it on through `rurl_params`. No result changes, the column `clean_url` included, except with `profile = "seo"` (decision 10): it drops every port, and an http address whose port the call keeps stays http. |
| `get_host()` | Drops `protocol_handling`, `www_handling`, `subdomain_levels_to_keep`, `case_handling`, `source`, `engine`: none can change a host. |
| `get_path()` | Drops `protocol_handling`, `case_handling`, `trailing_slash_handling`, `index_page_handling`, `path_normalization` and its second spelling. Same reason. |
| `get_domain()`, `get_subdomain()`, `get_parse_status()` | Drop `protocol_handling`, `www_handling` and, where they have it, `subdomain_levels_to_keep`. `source` becomes `tld_source`. |
| `get_tld()` | `source` becomes `tld_source`. |
| `get_scheme()`, `get_port()`, `get_query()`, `get_fragment()`, `get_user()`, `get_password()`, `get_userinfo()` | Drop `protocol_handling`: it cannot change a part. |
| `get_query()` | `query_handling` becomes the rare option `query`, with the rules of `tidy_url()` and `"keep"` as the default. `"filter"` becomes `"drop_trackers"`, and `"allow"` is left out next to `params_keep`. The other options for the query stay, as rare ones. Only `"filter"` with `params_keep` ("spare one tracker") has no exact replacement: `get_query(get_clean_url(x, query_handling = "filter", params_keep = v))` comes close. |
| The 21 other functions that take `scheme_policy` | `missing_scheme` replaces it, and also reads `//example.com/a`. Today only 3 of the 21 have an option for that. |
| `safe_parse_urls()`, `safe_parse_url()`, `serialize_url()` | Get `missing_scheme`. The first two still take the old pair. |
| `serialize_url()`, `url_key_policy()` | `standard` becomes `url_standard`. |
| `resolve_url()` | Returns the whole address. `output`, `form` and the cleaning options go. `output = "clean"` and the cleaning options stop with an error, because the answer they shaped is gone. |
| `get_url_key()`, the joins, `format_url()`, `url_readings()`, `query_param_summary()`, the cache functions | No change. |
| `url_profile()` | Also accepts `"add"` (decision 6). `url_profile("seo")` reports `port_handling = "exclude"` (decision 10). It still reports `protocol_handling = "https"`, and its help gives the exception for an http address that shows a port. |

For `resolve_url()`:

| Old call | New call |
|---|---|
| `resolve_url(l, p)` | Nothing gives exactly the same. `get_clean_url(resolve_url(l, p))` comes close, but writes characters outside ASCII and some others escaped: `/%C3%A9cole` where the old call gave `/école`, and `/a%5Eb` for `/a^b`. `tidy_url(resolve_url(l, p))` gives the tidy address. |
| `resolve_url(l, p, output = "serialized")` | `resolve_url(l, p)`. The old call still works. |
| `resolve_url(l, p, form = "normalized", ...)` under RFC 3986 | `serialize_url(resolve_url(l, p, url_standard = "rfc3986"), url_standard = "rfc3986", form = "normalized")` |

## 6. The migration

Three versions were compared. **Bart chose mixed.** All three leave `get_clean_url()` and
the two parse functions with every old option, and our released packages without an error
or a warning.

- **Careful.** All 61 old names in the other functions keep working or being ignored, in
  silence. 5.0.0 removes them.
- **Strict.** Only the 6 that a package on CRAN needs keep working. The other 55 stop.
- **Mixed.** The same 6 keep working in silence. Of the other 55, the 27 that can't
  change the answer stop with an error, and the 28 with a replacement keep working with a
  warning. 5.0.0 removes all of them.

```r
get_path("https://example.com/a/", trailing_slash_handling = "strip")
#> Error: `trailing_slash_handling = "strip"` is not an option of get_path(). It
#> changes only the clean URL. For the path of the clean URL, use
#> get_path(get_clean_url(x, trailing_slash_handling = "strip")).

get_domain("https://www.example.com/", source = "icann")
#> "example.com"
#> Warning: `source` is now called `tld_source`. The old name stops working in
#> rurl 5.0.0.
```

| | Careful | Strict | **Mixed** |
|---|---|---|---|
| `get_clean_url()`, `safe_parse_url()`, `safe_parse_urls()` | all old options | all old options | all old options |
| Old names in the other functions | 61 work or are ignored | 6 work, 55 errors | 6 work, 28 work with a warning, 27 errors |
| `get_path(x, trailing_slash_handling = "strip")` | another answer than in 3.1.0, no message | error | error |
| `get_domain(x, source = "icann")` | works | error | works, with a warning |
| Options without their name, as `get_domain(x, "keep")` | work only if the old order of the arguments stays too | error that asks for the name | error that asks for the name |
| Released packages of ours | no error, no warning | no error, no warning | no error, no warning |
| Next major release | removes 61 | removes 6 | removes 34 |

The six that keep working in silence, each for a named package. A warning would show up in
that package's checks:

| Function | Old name | Needed by |
|---|---|---|
| `get_parse_verdicts()` | `scheme_policy`, `scheme_relative_handling`, `protocol_handling` | ssrfr 1.0.0 |
| `get_url_diagnostics()` | `scheme_policy` | ssrfr 1.0.0 |
| `serialize_url()` | `standard` | ssrfr 1.0.0 |
| `resolve_url()` | `output`, only as `"serialized"` | ssrfr 1.0.0 |

The 28 that keep working with a warning:

| Old name | Functions |
|---|---|
| `scheme_policy` | the 19 others that have it: `check_hosts()`, `check_schemes()`, `is_valid_host()`, `get_domain()`, `get_fragment()`, `get_host()`, `get_host_type()`, `get_mailto_recipients()`, `get_parse_status()`, `get_password()`, `get_path()`, `get_port()`, `get_query()`, `get_scheme()`, `get_scheme_class()`, `get_subdomain()`, `get_tld()`, `get_user()`, `get_userinfo()` |
| `scheme_relative_handling` | `get_scheme()`, `get_url_diagnostics()` |
| `source` | `get_domain()`, `get_subdomain()`, `get_tld()`, `get_parse_status()` |
| `standard` | `url_key_policy()` |
| `query_handling` | `get_query()` |
| `form` | `resolve_url()` |

The rules for them:

- **An old name keeps its old meaning.** `scheme_policy = "infer"` still reads
  `example.com/a` as http and still gives `NA` for `//example.com/a`, and `query_handling =
  "filter"` with `params_keep` still spares a tracker in `get_query()`. The warning says so
  where the new way differs. The one exception is `form`: it now works with or without
  `output = "serialized"`, because `resolve_url()` always returns the whole address. Under
  WHATWG it changes nothing, as today.
- **An old and a new name for the same thing in one call are an error**, such as
  `source` with `tld_source`, or `scheme_policy` with `missing_scheme`.
  This also holds for the six silent names and in the two parse functions.
- They stand behind `...`, need their full name, and are not in the argument list. The
  help names them only in one table on `?rurl_options`.
- The warning is a `deprecatedWarning`, one per call and old name. rurl's own code never
  uses an old name, so nobody sees a warning for a call they didn't write.

The message depends on the function, the value and the options next to it, because one
advice per name is wrong in some calls: `query_handling = "allow"` must not become
`query = "allow"`. For an option that changed the answer in 3.1.0, the error names the call
that still gives that answer. In the build, a test runs every call that a message advises.

**Why mixed.** Of the 27, several did something in 3.1.0 (section 2), so silence would be
wrong there. The 28 still give the right answer, and an error would only cost their users
time. No released or coming package of ours uses one of the 28: with the strict trial,
which stops on them, the calls gave no error.

The parse functions can't drop their old options yet. pagerankr names 22 of the
old options, so `get_clean_url()` and the parse functions have to know them until
pagerankr has moved.

**What a script for 3.1.0 meets.** Most of it comes with 4.0.0 as it is and is on the
upgrade page: addresses without a scheme give `NA`, other schemes are read. This design
adds

- the 27 errors and the 28 warnings. All these names but one exist in 3.1.0. The one,
  `scheme_relative_handling` in `get_url_diagnostics()`, is new in 4.0.0;
- errors in `resolve_url()` for `output = "clean"` and for the options it passed on through
  `...`, such as `www_handling` or `profile`. They are not among the 27;
- an error for an option without its name, as in `get_domain(x, "keep")`, or with a
  shortened one, as in `safe_parse_urls(x, www = "strip")`. None of our packages does
  either;
- three silent changes. `profile = "seo"` treats ports as decision 10 says.
  `resolve_url()` returns the whole address. And `get_query()`
  ignored `params_keep` and `params_drop` unless `query_handling` was set too. Now it
  obeys them, and like today's filtered query, the result is put together from the
  parameters: `flag&&b=2` comes out as `flag=&b=2`.

## 7. What each package needs

### On CRAN today

| Package | rurl arguments it sets | First release that needs none of the old names |
|---|---|---|
| **pagerankr 0.1.1** | To `get_clean_url()` and `safe_parse_urls()`: `protocol_handling`, `case_handling`, `www_handling`, `trailing_slash_handling`, `index_page_handling`, `path_normalization`, `scheme_relative_handling`, `subdomain_levels_to_keep`, `host_encoding`, `path_encoding`, `url_standard`, `port_handling`, `query_handling`, `params_keep`, `params_drop`, `params_case_sensitive`, `sort_params`, `empty_param_handling`, `decode_plus`, `credential_handling`. To `safe_parse_urls()` also `tld_source`. Its users can add any option through `rurl_params`. | 0.3.0, the first after rurl 4.0.0. 0.2.0 sets the same and also `scheme_policy` and `scheme_acceptance`. |
| **robotstxtr 0.3.1** | `safe_parse_url()`: `host_encoding`, `url_standard` | none needed: both names stay |
| **ssrfr 1.0.0** | `get_parse_verdicts()`: `url_standard`, `scheme_policy`, `scheme_relative_handling`, `scheme_acceptance`, `protocol_handling`. `safe_parse_url()`: the same and `www_handling`, `index_page_handling`, `profile`, `host_encoding`. `get_url_diagnostics()`: `url_standard`, `scheme_policy`, `scheme_acceptance`. `serialize_url()`: `standard`. `resolve_url()`: `url_standard`, `output`. `get_host()`: `host_encoding`, `url_standard`. `safe_parse_urls()`: `url_standard`. | 1.2.0, the first after rurl 4.0.0. 1.1.0 sets the same, without `get_host()` and `safe_parse_urls()`. |

No other package on CRAN imports rurl, and I found no public code on GitHub that
calls it with `rurl::`.

### Not on CRAN yet

- **robotstxtr 0.4.0** adds `serialize_url(standard = )` and `resolve_url(output = )`.
  It can drop both in 0.5.0.
- **sitemapr 0.0.1** passes `url_standard`, `host_encoding`, `path_normalization`,
  `case_handling`, `path_encoding` to `safe_parse_urls()` and `output` to
  `resolve_url()`. It can drop `output` in its next release. Its names for the
  parse function stay.
- **seor** makes no rurl call.

### The order

1. ssrfr 1.1.0, sitemapr 0.0.1, robotstxtr 0.4.0 and **pagerankr 0.2.0** go to CRAN,
   as planned in seor#1. None of them needs a change for this design.
2. rurl 4.0.0.
3. The next release of each package takes the new names and asks for
   `rurl (>= 4.0.0)`. For pagerankr that includes `rurl_params`, which its users
   fill with old names. Most translate, as section 5 shows. For the few that don't,
   pagerankr has to decide.
4. The next major rurl can remove the old names that no package on CRAN passes any
   more, those of `safe_parse_urls()` included. Whether `get_clean_url()` goes too is a
   decision for then: it alone can add `www.` or a slash, force http, leave out the
   scheme, show a default port, force https on an address that shows a port, and spare
   one tracker.

**Fixed points, all from 4.0.0 as it stands and none from this design:**

- **pagerankr 0.2.0 before rurl 4.0.0.** With 4.0.0, 30 tests of 0.1.1 fail (38 checks),
  because `example.com/a` and `//example.com/a` now give `NA`. Its users would notice
  nothing: `filter_links_by_domain(edges, keep_hosts = "example.com")` with a host written that
  way keeps all rows. 0.2.0 asks rurl for the old reading by name.
- **ssrfr 1.1.0 before rurl 4.0.0.** With 4.0.0, a test of 1.0.0 fails that also runs on
  CRAN, and a redirect to `//134744072/`, a disguised IP address, is no longer refused
  (ssrfr#25, fixed for 1.1.0). A second test fails too, but CRAN skips it.
- **rurl#82 and pagerankr 0.2.0.** rurl 4.0.0 will write `+` where it now writes `%2B`.
  Tests of 0.2.0 expect `%2B` and don't skip on CRAN. pagerankr#68 changes the tests.
  It has to be in 0.2.0.

pagerankr's test of rurl's argument list (`names(formals(rurl::get_clean_url))`), which
looked like a third fixed point, passes: `get_clean_url()` has the same 27 arguments in
3.1.0, in 4.0.0 today and in this design. If `get_clean_url()` itself were changed
instead, it would fail in every version without the CRAN skip that
pagerankr#16 adds.

**What to know about pagerankr.** It reads the column `clean_url` of
`safe_parse_urls()`, imports `get_clean_url()`, `get_domain()` and `get_host()` by
name, and hands its users' `rurl_params` to `get_clean_url()`. So all of these have to
stay until 0.3.0 is on CRAN, and users of 0.2.0 can't use the new names in
`rurl_params`. Its help also names a function `rurl::clean_url()` that doesn't exist
(pagerankr#66). That should be fixed in 0.2.0.

## 8. What was checked

The trial is a copy of batch 8 in which the old functions run under new names, with
the argument lists, rules and errors of Design 1 in front of them. It shows that the
design can be built and what it changes. It is not the code to ship.

| Check | Result |
|---|---|
| The rurl calls of pagerankr 0.1.1 and 0.2.0, robotstxtr 0.3.1 and 0.4.0, ssrfr 1.0.0 and 1.1.0 and sitemapr 0.0.1, with their own arguments, in 19 groups on 449 URLs, before and after | identical, every column |
| The rows of section 5 that have a new wording, old call against new call, on 461 URLs, and those for `resolve_url()` on 8 links | identical, but for the two differences that the table names (6 URLs: the slash of a removed index page; 2 URLs: `:80`). Measured before decision 10 |
| pagerankr 0.2.0's settings in the new words, on 453 URLs | identical |
| Test suites of the packages above, with today's 4.0.0 state and with the trial | the same tests fail before and after, for reasons listed below |
| rurl's own suite with the trial | 241 of 2,398 tests fail, and none without the trial. By their messages, 224 of the 413 failed checks used a dropped name or an option without its name. The others pin the old argument lists, the old answer of `resolve_url()` or how rurl's code is split up. I found no other cause. |
| Two critical readers, one of them twice | They found flaws in the earlier versions of this design, which are fixed here: a column that changed its form when an option was named at its default, options read by position, a loss in `get_query()`, a wrong replacement for `resolve_url()`, a wrong reason for the release order, a refused spelling that pagerankr's users can pass, errors that advised a call that fails. |
| Fresh coding agents | section 2 |

The suites, in numbers of failed checks, each the same with today's 4.0.0 state and with
the trial:

| Package | Failed | Why |
|---|---|---|
| pagerankr 0.1.1 | 38 | addresses without a scheme (section 7) |
| pagerankr 0.2.0 (`1e9d2c9`) | 1 | a pinned number that depends on the processor (pagerankr#65) |
| robotstxtr 0.3.1 | 0 | |
| robotstxtr 0.4.0 (`ae760d4c`) | 1 | the wording of a message about Bing's crawlers, not a URL |
| ssrfr 1.0.0 | 5 | 1 for ssrfr#25, and 4 for examples that rurl 4.0.0 now reads right |
| ssrfr 1.1.0 (`34622b38`) | 5 | the same: this commit is older than the fix for ssrfr#25 |
| sitemapr 0.0.1 (`1c7c30a`) | 0 | |

These runs used the trial as it was before its last corrections. None of those corrections
touches a call that our packages make, and the calls were compared again after them. So
were the rows of section 5, pagerankr's settings and the counts.

**Not checked:** speed on real lists, `R CMD check` of the callers as CRAN runs it
(examples, vignettes and tests together), Windows, and the help text of the last
version with readers who can run code. Step 6 covers them.

## 9. Steps

After rurl-10 and before the release branch (rurl#21). S is a small change with its
tests, M takes several files and new tests. The change of `profile = "seo"` in decision 10 is
rurl#107 (S) and comes before step 2.

| | Step | Size |
|---|---|---|
| 1 | `missing_scheme` in the 21 functions that take `scheme_policy`, the parse functions and `serialize_url()`. In the parser that is three places: `R/options.R`, one line in `R/route.R`, the cache key in `R/parse.R`. `serialize_url()` has to read the same string as the other functions, and to check `missing_scheme` and `url_standard` before it reads anything. | S |
| 2 | `tidy_url()`, with the rules for parameters, the messages about a dropped query and a dropped port, `keep = "port"`, and the slash of a removed index page. The value `"add"` in the three old functions and `url_profile()`. | M |
| 3 | One name for the standard and the domain list. `resolve_url()` returns the whole address. The old names stay accepted until step 4. | S |
| 4 | Put `...` after the input. The 27 names stop, the 28 warn, the 6 stay silent, with one table that gives the message for each. The table also covers `output = "clean"` and the options that `resolve_url()` passed on: it advises `get_clean_url(resolve_url(l, p), ...)` or `tidy_url(resolve_url(l, p))`. Move or rewrite the tests that pin the old lists. With the strict trial about 240 of 2,398 fail, most of them about options, `resolve_url()` and the second spellings. With the 28 working it should be fewer, but that was not measured. | M |
| 5 | Help, README, vignettes, the upgrade page, `NEWS.md`, the surface contract, the glossary, an ADR. Batch 8's texts carry over with other names. | M |
| 6 | Our packages' test suites against the result, and a fresh test with readers | S |
| 7 | After 4.0.0 is on CRAN: the new names in pagerankr (M), ssrfr, robotstxtr and sitemapr (S each) | M |

Steps 1 to 3 make one batch and 4 to 6 another. Because the trial was strict, step 6 has
to repeat the comparison of our packages' calls with the built version, and to check that
none of them gets a warning or a new message.

## 10. Open points for the build

- `keep = "http"` could be `keep = "scheme"`. The first says what stays, the second
  matches `missing_scheme`.
- `keep` works on the address as the standard reads it. WHATWG writes `/` after a bare
  host, so `tidy_url("http://example.com", keep = "trailing_slash")` gives
  `https://example.com/`.
- Editors don't complete the names in `...`. The help of each function lists the
  rare options it takes, and an unknown name is an error with a suggestion.
- `tidy_url()` gives `NA` for `mailto:` and unknown schemes, and a clean URL for
  ftp and file, as `profile = "seo"` does today.
- `url_standard = NULL` means WHATWG everywhere (ADR 0020, D4), so also in
  `serialize_url()` and `url_key_policy()` under the new name. The old
  `standard = NULL` stays an error. `test-url-standard-null-is-whatwg.R` asks every
  function with an argument `url_standard` for this, and needs a case of its own for
  `url_key_policy()`, whose first argument is not a URL.
- Speed of the messages: the one about the query needs the names of parameters that
  the tidy form throws away. Measure both on a long list.
- rurl#82 (`+` becomes `%2B` in a clean URL) is planned for rurl-10, before this.
- Whether `missing_scheme` should say something when it turns `tel:123` into a host.
