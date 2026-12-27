#!/usr/bin/env bash
set -euo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
for tree in "$tmp/base" "$tmp/work"; do
  mkdir -p "$tree/packages/emacs-lib-core/src" "$tree/packages/emacs-lib-core/test"
  : > "$tree/packages/emacs-lib-core/test/sample.el"
done
cat > "$tmp/fake-emacs" <<'SH'
#!/usr/bin/env bash
printf '%s\n' "$@" >> "$ANVIL_ARGS"
if [[ ${FAKE_MODE:-ok} == empty ]]; then exit 0; fi
if [[ ${FAKE_MODE:-ok} == fail ]]; then printf 'Could not load test file\n' >&2; exit 255; fi
printf '  passed 1/1 sample-test\n'
SH
chmod +x "$tmp/fake-emacs"
ANVIL_ARGS="$tmp/args" EMACS="$tmp/fake-emacs" \
  python3 "$repo/bin/anvil-ert-compare" "$tmp/base" "$tmp/work" \
  packages/emacs-lib-core/test/sample.el > "$tmp/out"
for tree in "$tmp/base" "$tmp/work"; do
  grep -F -- "-L" "$tmp/args" >/dev/null
  grep -F -- "$tree/packages/emacs-lib-core/src" "$tmp/args" >/dev/null
  grep -F -- "$tree/packages/emacs-lib-core/test" "$tmp/args" >/dev/null
done
grep -F '0 differing tests (1 compared)' "$tmp/out" >/dev/null
if FAKE_MODE=empty EMACS="$tmp/fake-emacs" python3 "$repo/bin/anvil-ert-compare" "$tmp/base" "$tmp/work" packages/emacs-lib-core/test/sample.el >"$tmp/out" 2>"$tmp/err"; then
  printf 'FAIL expected rejection for empty results\n' >&2; exit 1
fi
grep -F 'no ERT test states parsed' "$tmp/err" >/dev/null
if FAKE_MODE=fail EMACS="$tmp/fake-emacs" python3 "$repo/bin/anvil-ert-compare" "$tmp/base" "$tmp/work" packages/emacs-lib-core/test/sample.el >"$tmp/out" 2>"$tmp/err"; then
  printf 'FAIL expected rejection for failed ERT\n' >&2; exit 1
fi
grep -F 'no ERT test states parsed' "$tmp/err" >/dev/null
printf 'PASS package paths and failed/empty ERT detection\n'
