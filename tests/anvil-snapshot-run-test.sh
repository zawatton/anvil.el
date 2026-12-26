#!/bin/bash
# Regression test for isolated snapshots, verdicts, and named products.
set -u; G=$(cd "$(dirname "$0")/../bin" && pwd)/anvil-snapshot-run
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT; mkdir "$W/source"; printf 'base\n' > "$W/source/input"; bad=0
o=$($G "$W/source" "$W/snapshot" --product result -- bash -c 'printf built > result; test -f input')
rc=$?; case "$o" in *PASS*"product: $W/snapshot/result (\"ready\")"*) echo 'ok snapshot and product' ;; *) echo "FAIL snapshot and product: $o"; bad=1 ;; esac
if [ "$rc" = 0 ] && [ "$(cat "$W/source/input")" = base ] && [ "$(cat "$W/snapshot/result")" = built ]; then echo 'ok source isolated'; else echo 'FAIL source isolated'; bad=1; fi
o=$($G "$W/source" "$W/failed" --product absent -- false 2>&1); rc=$?
case "$o" in *'FAIL (exit 1)'*'product:'*missing*) echo 'ok failure verdict' ;; *) echo "FAIL failure verdict: $o"; bad=1 ;; esac
exit "$bad"
