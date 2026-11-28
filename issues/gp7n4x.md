git: go back from the pinned Homebrew HEAD build to a released git once a release excludes `.lake` correctly

The user, 2026-11-28 (translated): 'brew pin git. add a task somewhere for moving to stable brew git.' Today the installed git is `HEAD-acba8bf` (version 2.56.1.712.gacba8bf975.dirty), pinned with `brew pin git`, because the released 2.56.0 and 2.56.1 list a nested repository under `.lake/packages/` although `.lake` is excluded, so rr2 records no PASS of a repository's check and runs it again at integration.

Test (2026-11-28: 2.56.0 and 2.56.1 print the line, HEAD-acba8bf prints nothing): in a new empty directory `git init w`; in `w` commit a `.gitignore` holding `.lake/`; `git init .lake/packages/nested`; add a file in it; run `git --no-optional-locks status --porcelain --untracked-files=all --ignored -- ':(top)' ':(top,exclude).lake'` with the candidate release's binary. It passes when nothing is printed.

WAITS ON AN OUTSIDE EVENT: a git release newer than 2.56.1. Without one, there is nothing to do.

Do: when `brew info git` offers a stable newer than 2.56.1, run the test on it without installing it (`brew fetch --force-bottle git`, unpack elsewhere; point its two Homebrew library paths at `/opt/homebrew/opt/...` with `install_name_tool`, sign it ad hoc, keep the binary's name `git`). If it passes: `brew unpin git`, replace the HEAD install with the stable, run the test with the installed git, check that a private fetch still works (the Keychain asks again for a new `git-credential-osxkeychain`). If it fails, leave the pin and say so here.
