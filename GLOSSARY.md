# Glossary

The terms rurl's code, tests and issues use for what a parse gives back and for
the options that shape it. Use them as defined here. `ARCHITECTURE.md` says
where each one lives in the code.

- **Parsed columns:** what `safe_parse_urls()` returns, except `clean_url`.
- **Clean URL:** the lossy output of [ADR 0017](design/adr/0017-clean-url-is-a-lossy-policy-projection.md),
  built in Stage B (`._parse_stage_b_vec()`, `R/parse.R`).
- **Cleaning option:** may change the clean URL but never a parsed column, such
  as `www_handling` or `query_handling`.
- **Rendering option:** changes how both are spelled: `host_encoding` and
  `path_encoding`.
- **Row facts:** what the parser knew about a row that decides which options may
  touch it: route, path kind, host kind and eligibility.

`case_handling` and `path_normalization` fit neither option group. Under
`whatwg`, a value the standard does not allow acts as a cleaning option. Under
`profile = "rfc-syntax"` they change both outputs.
