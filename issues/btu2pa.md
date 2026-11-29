Claude hook uncommitted-notes: dirty files in a repository other than the session's go unreported

`.claude/hooks/uncommitted-notes.sh`, `check` mode, runs `git -C "<session cwd>" status --porcelain -- "$path"` for every recorded path. For a path in another repository git fails, the error is discarded (`2>/dev/null`) and the empty output reads as clean, so the Stop hook stays silent. From code reading only: when no other path is dirty it then removes the session's ledger, and `snapshot`/`compare` look at the cwd's repository alone, so a shell command's changes in another repository are never recorded.

Reproduced 2026-11-29 with two fresh repositories `a` and `b` and a scratch `XDG_STATE_HOME`: `record` a Write of `a/f.txt` with cwd `a`, then `check` with cwd `a` and a final message that names no file: blocks. The same with `b/f.txt` (cwd still `a`): no output, exit 0.

Do: ask git about each recorded path in that path's own repository, with a regression test that fails first; reproduce the ledger removal and the shell case, and fix what holds. The same script has another defect (it blames a session for another session's edits), recorded in agent-kit's item lcfmfs; check it before editing so the two changes do not collide.

Asked by the user 2026-11-29: queue this defect in dotfiles.
