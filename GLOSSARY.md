# Glossary

The terms rurl's code, tests and issues use for what a parse gives back and for
the options that shape it. Use them as defined here. `ARCHITECTURE.md` says
where each one lives in the code.

- **Parsed columns:** what `safe_parse_urls()` returns, except `clean_url`.
- **Clean URL:** the lossy output of [ADR 0017](design/adr/0017-clean-url-is-a-lossy-policy-projection.md),
  built in `R/clean-url.R`.
- **Cleaning option:** may change the clean URL but never a parsed column, such
  as `www_handling` or `query_handling`.
- **Rare option:** one that a function takes only by name behind its `...`, such as
  `scheme_acceptance` ([ADR 0021](design/adr/0021-one-function-per-question.md)).
- **Old option:** a name of rurl 3.1.0 that a function no longer shows. `.OLD_OPTIONS`
  in `R/old-options.R` says whether it stops, warns or works in silence.
- **Rendering option:** changes how both are spelled: `host_encoding` and
  `path_encoding`.
- **Route:** which parser owns a row: web, WHATWG file or general.
- **Refusal:** why no parser gets the row, such as a scheme the settings do not
  accept. It differs from a parse failure, where the owner read the row and found
  it invalid. `R/route.R` gives every row one route or one refusal.
- **Components:** the pieces as the owning parser read them, before the host rules
  and the domain lookup. They feed the parsed columns but are not the same thing.
  `.read_components()` returns them as one table.
- **Row facts:** what the parser knew about a row that decides which options may
  touch it: route, path kind, host kind and eligibility.

`case_handling` and `path_normalization` fit neither option group. Under
`whatwg`, a value the standard does not allow acts as a cleaning option. Under
`profile = "rfc-syntax"` they change both outputs.
