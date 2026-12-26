#!/bin/bash
# Regression test for deterministic and check-only golden runs.
set -u
G=$(cd "$(dirname "$0")/../bin" && pwd)/anvil-golden
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT; cd "$W" || exit 2
bad=0
is(){ if [ "$2" = "$3" ]; then echo "ok $1"; else echo "FAIL $1: got [$2] want [$3]"; bad=1; fi; }
$G golden -- printf 'stable output\n' >/dev/null; is "write" "$?" 0
$G --check golden -- printf 'stable output\n' >/dev/null; is "check equal" "$?" 0
before=$(cksum golden)
$G --check golden -- printf 'changed output\n' >/dev/null; is "check mismatch" "$?" 1
is "check did not write" "$(cksum golden)" "$before"
$G --check golden -- 'printf "%s\n" "$$"' >/dev/null 2>&1; is "pid refused" "$?" 1
$G --check golden -- 'printf "%s\n" "$HOME"' >/dev/null 2>&1; is "HOME refused" "$?" 1
$G --check missing -- true >/dev/null 2>&1; is "missing golden refused" "$?" 1
exit "$bad"
