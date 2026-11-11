pi bg-bash: durable completion records.
Today a detached command's completion lives only in memory and a `$TMPDIR/pi-bg/<id>.status` file;
if pi crashes the wake is lost, and quitting pi kills detached commands
(as Claude Code does). Proposed by mimo and deepseek in the same round:
persist records with an announced marker, reconcile at `session_start`.
Cost: moderate extension code; no build. Only worth it if wakes go missing
in practice.
