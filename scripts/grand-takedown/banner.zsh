#!/bin/zsh
# Grand Takedown channel banner, 2048x1152. YouTube shows only the middle
# 1235x338 on every device (on a phone the banner is that strip, a few hundred
# pixels wide), so the restacked logo (stack.zsh: GRAND as wide as TAKEDOWN)
# and the tagline with the address fill that strip, nothing outside it.
# Usage: banner.zsh OUT.png
set -euo pipefail
D=${0:A:h}; out=$1
B=$D/fonts/Avenir-Next-Condensed-Bold.ttf
t=$(mktemp -d)
$D/stack.zsh $t/stack.png
magick $t/stack.png -resize x284 $t/logo.png
magick -background none -fill '#e8e2d4' -font $B -pointsize 62 label:"IT'S COMING FOR YOU" -trim +repage $t/tag.png
magick -background none -fill '#ffd23f' -font $B -pointsize 55 label:'grandtakedown.com' -trim +repage $t/url.png
magick $t/tag.png $t/url.png -background none -gravity west -splice 0x0 \
  \( -size 1x24 xc:none \) -swap 1,2 -append -trim +repage $t/text.png
magick $t/logo.png \( -size 40x1 xc:none \) $t/text.png -background none -gravity center +append $t/row.png
w=$(magick identify -format %w $t/row.png); h=$(magick identify -format %h $t/row.png)
(( w <= 1175 && h <= 318 )) || { echo "row ${w}x$h exceeds the 1235x338 safe area less a 30 px margin" >&2; exit 1; }
magick -size 2048x1152 gradient:'#161a20-#08090b' $t/row.png -gravity center -composite -depth 8 "$out"
rm -rf $t
ls -la "$out"
