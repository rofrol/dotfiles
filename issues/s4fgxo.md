mise: make the tracked global config need no trust, so node works in worktrees of this repository.
In a worktree, mise 2026.11.0 reads the checked-out `.config/mise/config.toml` as an untrusted project config and
every shim fails (node, pi, consult). Measured 2026-11-09 in a temp
worktree: only the `[settings]` table needs trust; without it `node -v`
works, and `idiomatic_version_file_enable_tools` still applies from an
untracked `~/.config/mise/config.local.toml` or from
`MISE_IDIOMATIC_VERSION_FILE_ENABLE_TOOLS=node`. Consult round
`20261109-143951-38d6` (sol, argon): both chose this over a post-checkout
hook (not cloned), a fixed worktree path, or asking each launcher (herdr,
rr2) to start in $HOME. Steps: move the setting out (the user picks local
file or env var); add a check that runs `node -v` in a fresh worktree
without trust when the mise config changes; then ask agent-kit to revert
its $HOME special case (00dd16d) and drop the note in `AGENTS.policy.md`.
Limits: a later `[settings]`, `[env]` or template brings the failure back
(the check catches it); paranoid mode is not covered; the worktree copy
still applies as a project config, so a branch that changes tool versions
changes the tools run inside that worktree. Cost: two small file edits, a
short check script, one request to agent-kit; no build.
