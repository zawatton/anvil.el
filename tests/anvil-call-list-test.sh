#!/bin/bash
# The batch server must start and register its tools: unit tests of a tool pass even when its registration signals.
cd "$(dirname "$0")/.." || exit 1
n=$(bin/anvil-call --list | wc -l); [ "$n" -ge 40 ] || { echo "FAIL only $n tools"; exit 1; }
bin/anvil-call nested-defun-read file="$PWD/anvil-sexp.el" name=anvil-sexp--nested-owner | grep -q 'defun anvil-sexp--nested-owner' || { echo "FAIL nested-defun-read"; exit 1; }
echo "ok $n tools"
