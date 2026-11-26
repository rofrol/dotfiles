#!/bin/zsh
# Grand Takedown channel picture: in a 120 px avatar the full logo's GRAND tab
# is too small to read, so it uses the restacked logo (stack.zsh), filling the
# circle's middle. Usage: avatar.zsh OUT.png (800x800).
set -euo pipefail
D=${0:A:h}; out=$1
t=$(mktemp -d)
$D/stack.zsh $t/stack.png
magick -size 800x800 radial-gradient:'#1c2026-#08090b' \( $t/stack.png -resize 710x \) \
  -gravity center -geometry +0+10 -composite -depth 8 "$out"
rm -rf $t
ls -la "$out"
