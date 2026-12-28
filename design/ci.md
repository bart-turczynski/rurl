# Continuous integration

rurl runs fleet-ci's tiered CI (seor ADR 0012). `.gitlab-ci.yml` includes
fleet-ci's `templates/r-package.yml`, pinned by commit SHA, and sets only
package variables plus one job of its own, `x-fossa`; `.fleet-ci.yml` holds the local gate's
settings, and `.fleet-ci/` is fleet-ci's vendored gate (re-run fleet-ci's
`bin/vendor`, never edit it). The job names below are the template's.

| Tier | Where | What runs |
| --- | --- | --- |
| hygiene hooks | pre-commit, at commit and at push | `.pre-commit-config.yaml`. At commit and again at push: the hygiene fixers (end of file, trailing whitespace, line endings), the large-file, merge-conflict, YAML and case-conflict checks, and codespell. At push only: the citation, BugReports, NEWS and toolchain checks, the `check-news.py` and `bestpractices-url.py` self-tests when those scripts change, and the `fleet-ci-hook-installed` check (refuses the push when fleet-ci's hook is not installed) |
| T0 | every push whose diff against `main` is docs-only (`design/**/*.md` and the like, minus `.fleet-ci.yml`'s `docs_exclude`), locally, the pre-push hook | the gate's docs tier, `.fleet-ci/gate` in the fleet image (`fleet-r-idn2`): spelling and `pkgdown::check_pkgdown()` |
| T1 | every other push, locally, the pre-push hook | the gate's full tier: punycoder rebuilt from source with libidn2 and asserted (the gate's own step on `fleet-r-idn2`), T0's checks, the manifest gates and their self-tests (`tools/verify.R --gates`), docs drift, lintr, the NEWS heading, the URL check, the tests that need the source tree, from it, in UTF-8 and under `LC_ALL=C` (`tools/check-source-tests.R`), one `R CMD check --as-cran` (incoming checks off) against the rebuilt punycoder, and the test files on `.fleet-ci.yml`'s `gate_locale_tests` again under `LC_ALL=C` |
| T2 | the weekly `deep-check` schedule; every T3 run | `t2-check-release`, `t2-check-oldrel`, `t2-check-devel`, `t2-floor` (R 4.1.3), `t2-locale` (`R CMD check` under `LC_ALL=C`, the whole suite included), `t2-ascran`, `coverage` (fails below 95%), `osv-audit`, `security-audit`, `citation-version`, and rurl's `x-fossa` (`fossa analyze`, allowed to fail) |
| T3 | a `RELEASE=1` web pipeline on `main`; a `v*` tag | all of T2 plus `t3-manual`; the tag, or `RELEASE=1` on a tag, adds `pages` |

Pushes to `main` or a branch, merge requests and API pipelines (`glab ci run`)
create no pipeline at all. An empty pipeline list is not a pass: the merge
gate is the local gate (T0 or T1), run before the branch leaves the machine.

Before a CRAN submission, start T3 on `main` from **Build > Pipelines > Run
pipeline**, ref `main`, variable `RELEASE=1` (see
[release-deltas.md](release-deltas.md)). `PAGES=1` on a `v*` tag runs `pages`
alone.

## The hook, once per clone

```sh
pre-commit install
.fleet-ci/pre-push --install
```

It runs the gate on each pushed ref's tip, then the pre-commit pre-push
stage. Two commands drop it: `pre-commit install -f`, which installs every
hook type (`.pre-commit-config.yaml`'s `default_install_hook_types`), and
`pre-commit install -f --hook-type pre-push`; re-run the install after
either. Without `-f`, `pre-commit install` (with or without
`--hook-type pre-push`) moves the hook to `hooks/pre-push.legacy`
(pre-commit's migration mode), which still runs the gate first.
`.fleet-ci/gate auto` runs the gate by hand on `HEAD`. A pass is stamped by
tree, tier, classifier version, image and (full tier) resolved dependency
lock, and a stamped commit is skipped.

NOTEs from `R CMD check` don't fail the gate, as before: `.fleet-ci.yml`
sets no `allowed_notes`.

## Project settings CI depends on, which are not in this repository

These live in GitLab's project settings, so a clone does not carry them:

- **Pipeline schedule 4472809** (Build > Pipeline schedules), "Weekly deep
  check (fleet standard)", `0 21 * * 5` Europe/Warsaw on `main`, carrying
  `SCHEDULE_KIND=deep-check`. Required: it is T2's only unattended run, and
  every pipeline on `main` carries `coverage`, so the coverage badge reads
  it.
- **Pipeline schedule 4467472**, `SCHEDULE_KIND=dependency-audit`. The
  template starts no pipeline for it any more (the audits run in T2); its
  removal is owner-gated.
- **`OSSINDEX_USER` / `OSSINDEX_TOKEN`** (Settings > CI/CD > Variables;
  `OSSINDEX_TOKEN` masked; the user is the literal `x`). `security-audit`
  sets `OSSINDEX_AUDIT_REQUIRED=true`, so without them it fails rather than
  passing having audited nothing.
- **`FOSSA_API_KEY`** (masked), for `x-fossa`.
- **Pages**: the site lives at `https://bart-turczynski.gitlab.io/rurl/`,
  which `_pkgdown.yml` and `DESCRIPTION` name. `pages` publishes only the
  top-level `.md` files on `.fleet-ci.yml`'s `pages_keep`.

## Gaps accepted in the fleet-ci migration

- **Nothing asserts the fallback build of punycoder.** `t2-check-release`,
  `t2-ascran`, `coverage` and the local gate run on `fleet-r-idn2`
  (`FLEET_RELEASE_VARIANT`, which must equal `.fleet-ci.yml`'s `variant`),
  where fleet-ci rebuilds punycoder from source and asserts the libidn2
  backend, so coverage measures the libidn2 build. The fallback cell is
  the oldrel and locale legs, which install Posit Package Manager's binary,
  built without libidn2, and the floor leg, which compiles punycoder where
  libidn2 is missing. No job checks that they still are, and none reports
  which backend the devel leg compiles.
- **A defect that shows only under `LC_ALL=C` can surface up to a week after
  its merge** (Bart, 2026-12-25, rurl#81). Before a push, the gate runs only
  the files on `.fleet-ci.yml`'s `gate_locale_tests` under C;
  `tools/check-new-locale-tests.sh`, a host gate, refuses a push that adds a
  test file with non-ASCII text and does not list it. The whole suite runs
  under C in `t2-locale`, once a week, with punycoder built without libidn2:
  `tests/testthat.R` selects `en_US.UTF-8` elsewhere and leaves the locale
  alone under `LC_ALL=C`.
- **The floor leg is unproven.** `t2-floor` installs every dependency,
  `Suggests` included, from one dated snapshot (`FLEET_FLOOR_SNAPSHOT`), and
  rurl's floors (`pslr >= 1.2.2`, on CRAN 2026-10-24; `raddr >= 0.1.2`) put
  that snapshot in late 2026, after R 4.6.0. The former `floor-check` took a
  2025 snapshot and installed the five fleet packages from CRAN source; the
  template has no such mix. If the first T2 run shows a dependency that no
  longer supports R 4.1, move the date or record `FLEET_FLOOR: "false"`
  here with the reason.
- **`pages` deploys from a `v*` tag only**, not on every push to `main`, so
  the site documents the release CRAN serves.
- **`fossa analyze` runs weekly and at each release** (`x-fossa`), not on
  every push to `main`, and is allowed to fail, so a FOSSA outage cannot
  block `pages` on a tag.
- **No sanitizer leg** (`FLEET_SANITIZERS: "false"`): rurl has no compiled
  code of its own, and never had one.
- **`NOT_CRAN=true` in T1 and the T2 check legs.** `skip_on_cran()` tests run
  there; the T2 check legs and `t2-locale` also run
  `test-osv.R`, which needs no credentials and calls osv.dev. The template
  drops `OSSINDEX_USER` and `OSSINDEX_TOKEN` in every job that runs the
  suite with `NOT_CRAN=true` except `security-audit`, the one job that sets
  `OSSINDEX_AUDIT_REQUIRED`, so `test-security.R`'s audit skips in those
  legs and calls OSS Index only in `security-audit`. T1 excludes both
  files (`.fleet-ci.yml`'s `exclude_tests`); the offline allow-list tests
  are in `test-security-allowlist.R`, which T1 runs.
- **Pandoc** comes from the fleet image (`.fleet-ci/toolchain`, 3.10).
  `scripts/check-toolchain.R` checks a local pandoc against it, so a local
  `build_readme()` writes what the image reproduces. No gate re-knits
  `README.md`, as before.

## What CRAN runs

All test files together take almost seven minutes in one process, and CRAN's
whole check has to end in under ten. So with `NOT_CRAN` unset only a short set
of files runs (#147, the method of robotstxtr!352).

- **The set** is `cran_core` in `tests/testthat/test-cran-core.R`. Every other
  test file has `skip_on_cran()` as its first call, which skips the whole file.
  The two live audits, `test-osv.R` and `test-security.R`, skip themselves.
  A test there fails when a file is in neither group, so a new file needs a
  choice.
- **The choice**: the files were timed with `NOT_CRAN` unset, and those under
  two seconds taken, plus twelve longer ones that a main feature needs. A
  coverage run of the set then showed one gap, the methods for URL keys, which
  got a short test in `test-cran-core.R`; `format_url()` got another.
- **One process**: `tests/testthat.R` turns parallel tests off there.
- **The proof that the gate runs everything**: a skipped file says "On CRAN",
  `.fleet-ci.yml`'s `allowed_skips` doesn't have that reason and must never get
  it, and the gate fails on any other. `.gitlab-ci.yml` sets `NOT_CRAN` for
  every CI job; `t2-ascran` unsets it, to check as CRAN does. A test in
  `test-cran-core.R` fails in any other CI job without it.

Measured on 2026-12-28 with `NOT_CRAN` unset, on a CI server (Linux x86-64, one
process): 397 s of processor time for all test files, 153 s for the set, which
runs 97.6% of the lines in `R/`.
