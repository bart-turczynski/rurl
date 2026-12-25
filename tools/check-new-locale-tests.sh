#!/bin/sh
# A test file this push adds must be on .fleet-ci.yml's gate_locale_tests if it
# holds non-ASCII text, builds it from an escape, bytes, code points or a
# decoded URL, marks or converts an encoding, or asks for the locale: the gate
# runs only those under LC_ALL=C, and the rest wait for the weekly t2-locale
# job. Two such files once failed there alone, over a non-ASCII vector name that
# R writes as <U+3002> under C (rurl#81). Text from a fixture, or from a helper
# the pattern does not name, goes unseen. The files tools/check-source-tests.R
# names are exempt: the gate runs them under C too.
#
# A host gate: it needs the history, and the base the gate puts in
# FLEET_GATE_BASE (empty: nothing to compare with, so nothing to check).
[ -n "$FLEET_GATE_BASE" ] || exit 0
new=$(git -c core.quotePath=false diff --diff-filter=A --no-renames --name-only "$FLEET_GATE_BASE" HEAD -- 'tests/testthat/test*.[Rr]') || exit 1
text="$(printf '[\200-\377]')|\\\\[uU][{0-9A-Fa-f]|\\\\x[89A-Fa-f]|\\\\[23][0-7][0-7]"
text="$text|0x[89A-Fa-f][0-9A-Fa-f]([^0-9A-Fa-f]|\$)"
text="$text|rawToChar|as\\.raw|intToUtf8|URLdecode|ib_str"
text="$text|Encoding\\(|enc2|iconv\\(|LC_|setlocale|l10n_info"
bad=0
while IFS= read -r f; do
  [ -n "$f" ] || continue
  LC_ALL=C grep -qE "$text" "$f"
  case $? in
    0) ;;
    1) continue ;;
    *) exit 1 ;;
  esac
  grep -qxF -- "  - $f" .fleet-ci.yml && continue
  grep -qF -- "\"${f##*/}\"" tools/check-source-tests.R && continue
  echo "$f has or builds non-ASCII text, or depends on the locale: add it to gate_locale_tests in .fleet-ci.yml" >&2
  bad=1
done <<END
$new
END
exit $bad
