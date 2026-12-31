#!/bin/bash
# plant.sh NODE LIBRARY WORK CASES: plant each fault of run/plant.R in rurl, and see that compare.mjs notices. Then damage right answers.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); N=$1; L=$2; mkdir -p "$3"; W=$(cd "$3" && pwd); C=$(cd "$4" && pwd); missed=0
run() { FAULT=$1 Rscript "$here/run/rurl.R" "$L" "$C" "$W/$1.jsonl" "$here/run/plant.R" > "$W/$1.log" 2>&1; }
count() { "$N" "$here/compare.mjs" "$C" "$1" "$W/base.jsonl.psl" "$2" > "$2.txt" || true; grep -h '^without a known cause' "$2.txt" | grep -o '[0-9]*$'; }
Rscript "$here/run/rurl.R" "$L" "$C" "$W/base.jsonl" > /dev/null; base=$(count "$W/base.jsonl" "$W/base.json"); echo "rurl as it is: $base rows without a known cause"
for f in $(FAULT=list Rscript "$here/run/rurl.R" "$L" "$C" "$W/none" "$here/run/plant.R"); do
  if ! run "$f"; then echo "NOT PLANTED $f: $(tail -1 "$W/$f.log")"; missed=1; continue; fi
  n=$(count "$W/$f.jsonl" "$W/$f.json"); j=$(grep -h '^URLs joined' "$W/$f.json.txt" | sed 's/.*unannounced joins \([0-9]*\).*/\1/')
  if [ "${n:-0}" -gt "$base" ]; then echo "noticed  $f: $n rows, of these $j joins"; else echo "MISSED   $f"; missed=1; fi
done
"$N" "$here/damage.mjs" "$C" "$W/base.jsonl" "$W/base.jsonl.psl" "$base" || missed=1
exit $missed
