Use lane-local `code-mode/lane-launch.sh CONFIG.json`; register nothing globally.
CONFIG grants fully exportable immutable files via named handles and a private state_root.
One tool, `anvil-code-run`: pass `skill` and `handle` for complete task answers:
- `gate-summary`: suite PASS/FAIL/skipped, unknown terminal counts, failing names and comparison statistics.
- `regexp-census`: all corpus/API/route groups, event and unique-pattern counts; missing routes stay unknown.
- `definition-callers`: add `symbol` for exact definition spans and syntactic call locations; dynamic calls stay unknown.
No search or source fetch is needed. Alternatively pass one Elisp `program`.
Skill output is complete JSON, without Lisp printer abbreviation; program output retains its Lisp contract.
Check `status` and `truncated`; errors include `next` guidance. A partial result is never complete.
Skills always use a 16384-byte reply budget and 30-second deadline; omit output_bytes and deadline.
Unknown counts are final observations, not missing work; complete:true needs no further call.
Programs default to 4096 bytes; explicit caps range 512–16384 and deadlines 1–30 seconds.
For shell lanes use `code-mode/bin/anvil-skill SKILL FILE [SYMBOL] --state-root LANE_DIR`.
Not inside a Codex sandbox: the nested bubblewrap cannot start there. Use the MCP tool instead.
The shell command uses the same confined worker and prints only the result JSON on success.
Under `codex exec`, set `-c 'mcp_servers.anvil-code-mode.tools.anvil-code-run.approval_mode="approve"'`.
