# ADR 0021: One function per question, and only the options that belong to it

- **Status:** Accepted
- **Date:** 2026-12-27
- **Tracking:** #57 (the design, accepted by the maintainer on 2026-12-25), #105
  and #106 (the code)

## Context

In rurl 3.1.0, `safe_parse_urls()` had 26 options in one flat list, and most of the
functions for one part had several that could not change their answer. Fresh readers
who saw only the argument lists got common tasks wrong: none of seven kept `www.`
and a trailing slash as they were, because `"keep"` there means "add if missing".
The measurements, the ten tasks and two other designs are in
[`design/prd/simpler-options.md`](../prd/simpler-options.md).

## Decision

1. **One function answers one question.** `tidy_url()` gives the tidy address,
   `serialize_url()` and `resolve_url()` the whole one, `get_url_key()` the key, and
   the accessors one part each. `get_clean_url()` stays for the other clean forms.
2. **A function shows only the options that belong to its question.** The rare ones
   stand behind `...` and are described in `?rurl_options`.
3. **`...` comes right after the input,** so every other option needs its full name.
   A value without a name, an abbreviated name and an unknown one are errors.
   `get_clean_url()` keeps its argument list.
4. **One thing has one name:** `url_standard`, `tld_source`, `missing_scheme`, and
   `query` with `params_keep` and `params_drop`. A list of parameters means exactly
   that list.
5. **An option that can't change the answer is an error** that names the call to
   write.
6. **What the names of 3.1.0 do is one table,** `.OLD_OPTIONS` in
   `R/old-options.R`: 27 stop, 28 warn, and 6 that a package on CRAN passes work in
   silence. The parse functions and `get_clean_url()` keep every old name. The next
   major release removes the names in the table.

The full list of decisions, with the reasons, is section 1 of the design.

## Consequences

- No parsed part, no URL key and no result of `serialize_url()` changes. Three
  answers do: `resolve_url()` returns the whole address, `params_keep` and
  `params_drop` work in `get_query()`, and `profile = "seo"` drops every port (#107).
- A new option goes into the table `.OPTIONS`, and into the argument list only of the
  functions whose question it belongs to. Do not add one to a function whose answer
  it can't change.
- Do not use an old name in our own code, help or examples.
- Removing a name from `.OLD_OPTIONS` needs a check of the packages on CRAN that
  import rurl. The design lists what each of them passes.
- RUL-033 speaks of `case_handling` and `path_normalization` in `get_host()` and
  `get_path()`. These functions no longer have the two options; the rest of the
  ruling stands.
