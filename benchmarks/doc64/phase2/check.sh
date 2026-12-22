#!/usr/bin/env bash
# Recompute the frozen answers with both oracles and compare them with answers.json.
set -euo pipefail
ulimit -Sv 8388608
here=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
tip=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["subject_commit"])' "$here/tasks.json")
base=5277d78
mkdir -p "$repo/.lane-tmp"
work=$(mktemp -d "$repo/.lane-tmp/oracle-check.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
cd "$repo"
for pair in "$tip:tip" "$base:base"; do
  mkdir "$work/${pair#*:}"
  git archive "${pair%%:*}" | tar -x -C "$work/${pair#*:}" --wildcards --no-wildcards-match-slash 'anvil*.el'
done
git log --full-history --no-renames --no-merges -30 --format=tformat:@ --name-only "$tip" -- ':(glob)anvil*.el' > "$work/log.txt"
python3 "$here/oracle.py" --out "$work/py.json" & py=$!
emacs -Q --batch -l "$here/oracle.el" "$work/tip" "$work/base" "$work/log.txt" "$work/el.json" & el=$!
wait "$py"; wait "$el"
python3 - "$here/answers.json" "$work/py.json" "$work/el.json" <<'PY'
import json, sys
want, py, el = (json.load(open(p)) for p in sys.argv[1:])
bad = 0
for key in ('d', 'e', 'f', 'control'):
    for name, got in (('oracle.py', py), ('oracle.el', el)):
        ok = bool(want.get(key)) and got.get(key) == want[key]
        bad += not ok
        print(f"{'PASS' if ok else 'FAIL'} {key} {name}")
        if not ok:
            print('  want', json.dumps(want.get(key))[:300]); print('  got ', json.dumps(got.get(key))[:300])
sys.exit(bool(bad))
PY
