#!/bin/zsh
# The Grand Takedown logo restacked for small sizes: GRAND in a tab as wide as
# TAKEDOWN, over the logo's body (logo.zsh without its GRAND tab and speed
# streaks), trimmed, on a transparent background. avatar.zsh and banner.zsh
# build on it. Usage: stack.zsh OUT.png
# Fonts: as logo.zsh (fonts/, cut by split-fonts.py, not committed).
set -euo pipefail
D=${0:A:h}; out=$1
F=$D/fonts/Avenir-Next-Condensed-Heavy-Italic.ttf
t=$(mktemp -d)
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
  \( $t/grand.png -resize 92% \) -gravity north -geometry -40+0 -composite -trim +repage "$out"
rm -rf $t
