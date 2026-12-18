Use `code-mode/lane-launch.sh CONFIG.json` as a lane-local stdio MCP server.
CONFIG grants immutable inputs: `{"state_root":"/lane/private-state","inputs":{"source":{"path":"/lane/file.el","export":true}}}`.
The state directory must be private (0700); grant only fully exportable data.
Use `anvil-code-run` for multi-step reads, loops, filtering and small summaries.
Send one Elisp expression in `program`; use `progn` to group forms.
Three installed skills need no search or source fetch:
- `(anvil-api-definition-callers :handle "source" :symbol "NAME")`
- `(anvil-api-gate-summary :handle "logs")`
- `(anvil-api-regexp-census :handle "events")`
Handles refer only to configured inputs; choose matching grants in CONFIG.
Use `anvil-code-search` for short signatures; `source:true` explicitly fetches docs/source.
Pass the returned `workspace` on later runs to reuse artifacts/checkpoints.
Read `status` and `truncated` on every response; partial results are not complete.
`output_bytes` caps the ENTIRE UTF-8 MCP reply: 512–16384, default 4096.
`deadline` is 1–30 seconds, default 30; program size is at most 32768 bytes.
On truncation, narrow the result or page the artifact; never assume omitted rows passed.
Status, workspace, output, truncation and duration are returned; revision is opt-in via search.
GNU Emacs is the reference backend; optional NeLisp is configured in README.org.
Do not register this experiment in ~/.codex or ~/.claude.
