#!/bin/zsh
# Grand Persuit logo, original: a chase motif — a heavy italic PERSUIT with a
# sunset-chrome fill, a thick black outline and a hard shadow, GRAND in a red
# slanted tab above, and a police light bar (red | blue) with speed streaks under it.
# Usage: logo.zsh OUT.png
# Fonts: the heavy faces are cut out of macOS's own collections into fonts/ (not
# committed) by: uv run --script split-fonts.py fonts "/System/Library/Fonts/Avenir Next Condensed.ttc"
set -euo pipefail
D=${0:A:h}; out=$1
F=$D/fonts/Avenir-Next-Condensed-Heavy-Italic.ttf
W=1800 H=760
t=$(mktemp -d)
P=(-gravity center -font $F -pointsize 330 -kerning 6)
Y=+20+40   # PERSUIT's offset from the centre

# PERSUIT: shadow, outline, gradient fill, inner highlight
magick -size ${W}x${H} xc:none $P -fill black -stroke black -strokewidth 34 -annotate +30+54 PERSUIT \
  -channel A -evaluate multiply 0.6 +channel $t/shadow.png
magick -size ${W}x${H} xc:none $P -fill black -stroke black -strokewidth 26 -annotate +0+0$Y PERSUIT $t/outline.png
magick -size ${W}x${H} xc:none $P -fill white -annotate +0+0$Y PERSUIT $t/mask.png
magick -size ${W}x${H} gradient: -function Polynomial 1,0 \
  \( -size 1x${H} -define gradient:vector=0,250,0,560 gradient:'#ffffff-#ffb347' \) -delete 0 \
  -scale ${W}x${H}! $t/grad0.png
magick -size ${W}x${H} xc:'#ffffff' \
  \( -size 1x$((H)) -define gradient:vector=0,230,0,590 gradient:'#fff8e1-#ff8a1f' -scale ${W}x${H}! \) -composite \
  $t/grad.png
magick $t/grad.png $t/mask.png -alpha off -compose CopyOpacity -composite $t/fill.png
# a thin bright band across the letters' upper third, like chrome
magick -size ${W}x${H} xc:none -fill '#ffffffb0' -draw "rectangle 0,318 $W,332" $t/band.png
magick $t/band.png $t/mask.png -compose DstIn -composite $t/band2.png

# GRAND in a red slanted tab above PERSUIT
magick -size ${W}x${H} xc:none -fill '#d62828' -stroke black -strokewidth 10 \
  -draw "polygon 600,70 1240,70 1200,190 560,190" \
  -font $F -pointsize 120 -kerning 28 -fill white -stroke black -strokewidth 4 -gravity north -annotate +0+62 GRAND $t/grand.png

# light bar under PERSUIT: red | blue with glow, and speed streaks to the left
magick -size ${W}x${H} xc:none \
  -fill '#ff2b2b' -draw "polygon 520,580 896,580 884,610 508,610" \
  -fill '#2b6bff' -draw "polygon 906,580 1282,580 1270,610 894,610" $t/bar.png
magick $t/bar.png \( +clone -blur 0x18 \) -compose Screen -composite \( $t/bar.png -blur 0x40 \) -compose Screen -composite $t/barglow.png
magick -size ${W}x${H} xc:none -stroke '#ffffffcc' -strokewidth 8 \
  -draw "line 120,420 520,420" -draw "line 60,480 470,480" -draw "line 180,540 500,540" $t/streaks.png

magick -size ${W}x${H} xc:'srgba(0,0,0,0)' -colorspace sRGB -type TrueColorAlpha $t/streaks.png -compose Over -composite $t/shadow.png -composite $t/outline.png -composite \
  $t/fill.png -composite $t/band2.png -composite $t/grand.png -composite $t/barglow.png -composite \
  -trim +repage -bordercolor none -border 30 -colorspace sRGB -define png:color-type=6 "$out"
rm -rf $t
ls -la "$out"
