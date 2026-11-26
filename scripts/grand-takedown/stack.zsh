#!/bin/zsh
# The Grand Takedown logo without its speed streaks, trimmed, on a transparent
# background, for a circle or a narrow strip: avatar.zsh and banner.zsh build
# on it. It is logo.zsh --no-streaks, so GRAND's proportions to TAKEDOWN are
# the logo's own. Usage: stack.zsh OUT.png
set -euo pipefail
D=${0:A:h}
$D/logo.zsh --no-streaks "$1" >/dev/null
