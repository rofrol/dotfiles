#!/bin/zsh
# Grand Takedown channel picture: the logo's parts restacked for a small circle.
# The full logo (logo.zsh) is a wide strip, and in a 120 px avatar its GRAND tab
# is too small to read, so here GRAND gets a tab as wide as TAKEDOWN, the speed
# streaks are left out (the circle would clip them), and the stack fills the
# circle's middle. Usage: avatar.zsh OUT.png (800x800).
# Fonts: as logo.zsh (fonts/, cut by split-fonts.py, not committed).
set -euo pipefail
D=${0:A:h}; out=$1
F=$D/fonts/Avenir-Next-Condensed-Heavy-Italic.ttf
t=$(mktemp -d)
# the logo's body without its GRAND tab and streaks
sed -e 's|\$t/streaks.png -compose Over -composite \$t/shadow.png|$t/shadow.png|' \
    -e 's|\$t/band2.png -composite \$t/grand.png -composite|$t/band2.png -composite|' \
    -e "s|D=\${0:A:h}; out=\$1|D=$D; out=\$1|" $D/logo.zsh > $t/body.zsh
grep -q 'shadow.png -composite \$t/outline.png' $t/body.zsh   # the edits above took
zsh $t/body.zsh $t/body.png >/dev/null
magick -size 1400x330 xc:none -fill '#d62828' -stroke black -strokewidth 16 \
  -draw "polygon 120,20 1380,20 1300,310 40,310" \
  -font $F -pointsize 250 -kerning 40 -fill white -stroke black -strokewidth 8 \
  -gravity center -annotate +0+0 GRAND -trim +repage $t/grand.png
magick $t/body.png -gravity north -background none -splice 0x277 \
  \( $t/grand.png -resize 92% \) -gravity north -geometry -40+0 -composite -trim +repage $t/stack.png
magick -size 800x800 radial-gradient:'#1c2026-#08090b' \( $t/stack.png -resize 710x \) \
  -gravity center -geometry +0+10 -composite -depth 8 "$out"
rm -rf $t
ls -la "$out"
