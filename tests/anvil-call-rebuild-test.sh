#!/bin/bash
# One-shot `anvil-call defs-index-rebuild' leaves a complete index, in the database named by ANVIL_DEFS_DB.
set -eu; D=$(cd "$(dirname "$0")/.." && pwd); t=$(mktemp -d); trap 'find "$t" -delete' EXIT; mkdir -p "$t/src" "$t/home"
for i in $(seq 1 200); do echo "(defun rebuild-test-$i () $i)" > "$t/src/f$i.el"; done
export HOME=$t/home ANVIL_DEFS_DB=$t/own.db
"$D/bin/anvil-call" defs-index-rebuild paths="$t/src" | grep -q '"files":200' || { echo "FAIL: index incomplete"; exit 1; }
"$D/bin/anvil-call" defs-search name=rebuild-test-200 | grep -q 'f200.el' || { echo "FAIL: definition not found"; exit 1; }
[ -s "$t/own.db" ] || { echo "FAIL: ANVIL_DEFS_DB not used"; exit 1; }
echo "ok one-shot rebuild"
