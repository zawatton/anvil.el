#!/bin/bash
# Regression test for direct and one-caller test ranking.
set -u; G=$(cd "$(dirname "$0")/../bin" && pwd)/anvil-affected
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT; cd "$W" || exit 2; bad=0
git init -q .; git config user.name t; git config user.email t@example.invalid
mkdir tests; printf '(defun changed-one () 1)\n(defun caller-one () (changed-one))\n' > source.el
printf '(ert-deftest direct () (changed-one))\n' > tests/direct.el
printf '(ert-deftest indirect () (caller-one))\n' > tests/indirect.el
git add .; git commit -qm base; printf '(defun changed-one () 2)\n(defun caller-one () (changed-one))\n' > source.el
o=$($G HEAD 'tests/*.el'); rc=$?
if [ "$rc" = 0 ] && [[ "$o" == *'1 changed definitions; 2 affected test files'* ]] && [[ "$o" == *'tests/direct.el  [direct 1'* ]] && [[ "$o" == *'tests/indirect.el  [direct 0, through caller 1'* ]]; then
    echo 'ok direct and one-caller ranking'
else echo "FAIL affected ranking: $o"; bad=1; fi
exit "$bad"
