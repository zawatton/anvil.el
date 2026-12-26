#!/bin/bash
# Regression test for one-pin updates and mandatory reason logging.
set -u; G=$(cd "$(dirname "$0")/../bin" && pwd)/anvil-repin
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT; cd "$W" || exit 2; bad=0
is(){ if [ "$2" = "$3" ]; then echo "ok $1"; else echo "FAIL $1: got [$2] want [$3]"; bad=1; fi; }
printf 'PIN_A = abc\nPIN_B = abc\n' > pins
PAT='expected=(?P<expected>[a-z]+) found=(?P<found>[a-z]+)'
$G pins PIN_A --pattern "$PAT" --reason 'refresh from source' --ledger ledger -- printf 'expected=abc found=def\n' >/dev/null
is "single pin update" "$(grep -c '^PIN_A = def$' pins)" 1
is "other pin preserved" "$(grep -c '^PIN_B = abc$' pins)" 1
is "reason logged" "$(grep -c 'refresh from source' ledger)" 1
$G pins PIN_B --pattern "$PAT" --reason '' --ledger ledger -- printf 'expected=abc found=ghi\n' >/dev/null 2>&1
is "empty reason refused" "$?" 2
printf 'PIN_A = def\n' >> pins
$G pins PIN_A --pattern "$PAT" --reason duplicate --ledger ledger -- printf 'expected=def found=ghi\n' >/dev/null 2>&1
is "duplicate named pin refused" "$?" 1
printf 'PIN_A = abc\n' >> pins
$G pins PIN_A --pattern "$PAT" --reason retry --ledger ledger -- printf 'expected=abc found=ghi\n' >/dev/null 2>&1
is "multi-target value refused" "$?" 1
exit "$bad"
