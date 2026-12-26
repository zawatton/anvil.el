#!/bin/bash
# anvil-gates -b: new findings are shown, old ones are not, and the exit code follows.
set -u; G=$(cd "$(dirname "$0")/../bin" && pwd)/anvil-gates; W=$(mktemp -d); trap 'find "$W" -delete' EXIT; cd "$W" || exit 2; bad=0
git init -q . && git config user.name t && git config user.email t@example.invalid
printf 'BAD old\nfine\n' > f; git add f; git commit -qm one; CHECK='! grep -n BAD f'
is(){ if [ "$2" = "$3" ]; then echo "ok $1"; else echo "FAIL $1: got [$2] want [$3]"; bad=1; fi; }
o=$($G -b HEAD "$CHECK"); is "unchanged rc" $? 0; is "unchanged" "${o%% *}" KNOWN
printf 'line\nBAD old\nBAD new\n' > f
o=$($G -b HEAD "$CHECK"); is "changed rc" $? 1; is "only the new line" "$(echo "$o" | tail -n +2)" "  3:BAD new"
printf 'BAD old\nBAD old\n' > f; o=$($G -b HEAD "$CHECK"); is "a second copy is new" "$(echo "$o" | tail -n +2)" "  2:BAD old"
$G "$CHECK" >/dev/null; is "without -b" $? 1
$G -b nosuch "$CHECK" >/dev/null 2>&1; is "unknown ref" $? 2
printf 'fine\n' > f; $G -b HEAD "$CHECK" >/dev/null; is "pass" $? 0
exit $bad
