#!/bin/bash
# tools-run.sh TOOLS LIBRARY WORK SEED: every tool and rurl on the hand-written and on generated URLs, one after the other
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd); T=$1; L=$2; mkdir -p "$3"; W=$(cd "$3" && pwd)
export PATH=$T/node/bin:$T/jdk/bin:$PATH
cd "$here"; node tools-cases.mjs "$W" "$4"
PYTHONPATH=$T/py python3 -s run/py.py "$W/settings.json" "$W/urls.json" "$W/py.jsonl"
cp run/js.mjs "$T/js/js.mjs"; node "$T/js/js.mjs" "$W/settings.json" "$W/urls.json" "$W/js.jsonl"
"$T/purell" "$W/settings.json" "$W/urls.json" "$W/go.jsonl"
java -Xmx512m -cp "$T/classes:$T/jar/*" Crawler "$W/settings.json" "$W/urls.json" "$W/java.jsonl"
Rscript run/rurl.R "$L" "$W" "$W/rurl.jsonl"
node tools-compare.mjs "$W" "$W/rurl.jsonl.psl" "$W/tools.json" > "$W/tools.txt"
