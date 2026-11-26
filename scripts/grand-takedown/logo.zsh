#!/bin/zsh
# Grand Takedown logo, original: a chase motif — a heavy italic TAKEDOWN with a
# sunset-chrome fill, a thick black outline and a hard shadow, GRAND in a red
# slanted tab above, and a police light bar (red | blue) with speed streaks under it.
# Usage: logo.zsh [--no-streaks] OUT.png
# GRAND's tab is as wide as TAKEDOWN, the same proportions everywhere the logo
# appears (the owner, 2026-11-26: as on the channel picture); --no-streaks
# leaves the speed streaks out, for a circle or a narrow strip (stack.zsh).
# Fonts: the heavy faces are cut out of macOS's own collections into fonts/ (not
# committed) by: uv run --script split-fonts.py fonts "/System/Library/Fonts/Avenir Next Condensed.ttc"
set -euo pipefail
D=${0:A:h}
streaks=1; [[ ${1-} == --no-streaks ]] && { streaks=0; shift }
out=$1
F=$D/fonts/Avenir-Next-Condensed-Heavy-Italic.ttf
W=2400 H=760
X=300   # TAKEDOWN is wider than PERSUIT: everything drawn at fixed x shifts right by X
t=$(mktemp -d)
P=(-gravity center -font $F -pointsize 330 -kerning 6)
Y=+20+40   # TAKEDOWN's offset from the centre

# TAKEDOWN: shadow, outline, gradient fill, inner highlight
magick -size ${W}x${H} xc:none $P -fill black -stroke black -strokewidth 34 -annotate +30+54 TAKEDOWN \
  -channel A -evaluate multiply 0.6 +channel $t/shadow.png
magick -size ${W}x${H} xc:none $P -fill black -stroke black -strokewidth 26 -annotate +0+0$Y TAKEDOWN $t/outline.png
magick -size ${W}x${H} xc:none $P -fill white -annotate +0+0$Y TAKEDOWN $t/mask.png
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

# GRAND in a red slanted tab as wide as TAKEDOWN, set above it at the end
magick -size 1400x330 xc:none -fill '#d62828' -stroke black -strokewidth 16 \
  -draw "polygon 120,20 1380,20 1300,310 40,310" \
  -font $F -pointsize 250 -kerning 40 -fill white -stroke black -strokewidth 8 \
  -gravity center -annotate +0+0 GRAND -trim +repage $t/grand.png

# light bar under TAKEDOWN: red | blue with glow, and speed streaks to the left
magick -size ${W}x${H} xc:none \
  -fill '#ff2b2b' -draw "polygon $((520+X)),580 $((896+X)),580 $((884+X)),610 $((508+X)),610" \
  -fill '#2b6bff' -draw "polygon $((906+X)),580 $((1282+X)),580 $((1270+X)),610 $((894+X)),610" $t/bar.png
magick $t/bar.png \( +clone -blur 0x18 \) -compose Screen -composite \( $t/bar.png -blur 0x40 \) -compose Screen -composite $t/barglow.png
magick -size ${W}x${H} xc:none -stroke '#ffffffcc' -strokewidth 8 \
  -draw "line 40,420 440,420" -draw "line 0,480 410,480" -draw "line 100,540 420,540" $t/streaks.png
# the body without the streaks: TAKEDOWN, its shadow and the light bar
magick -size ${W}x${H} xc:'srgba(0,0,0,0)' -colorspace sRGB -type TrueColorAlpha $t/shadow.png -compose Over -composite $t/outline.png -composite \
  $t/fill.png -composite $t/band2.png -composite $t/barglow.png -composite \
  -trim +repage -bordercolor none -border 30 -colorspace sRGB -define png:color-type=6 $t/body.png
dx=0
if (( streaks )); then
  # the streaks widen the body only to the left: centre GRAND over TAKEDOWN,
  # not over the streaks, by shifting it right by half of that extra width
  w0=$(magick identify -format %w $t/body.png)
  magick -size ${W}x${H} xc:'srgba(0,0,0,0)' -colorspace sRGB -type TrueColorAlpha $t/streaks.png -compose Over -composite $t/shadow.png -composite $t/outline.png -composite \
    $t/fill.png -composite $t/band2.png -composite $t/barglow.png -composite \
    -trim +repage -bordercolor none -border 30 -colorspace sRGB -define png:color-type=6 $t/body.png
  w1=$(magick identify -format %w $t/body.png)
  dx=$(( (w1 - w0) / 2 ))
fi

# GRAND's tab over the body: its top 277 px above, overlapping TAKEDOWN's top,
# centred over TAKEDOWN (-40 for the italic slant)
gx=$(( dx - 40 )); (( gx >= 0 )) && gx=+$gx
magick $t/body.png -gravity north -background none -splice 0x277 \
  \( $t/grand.png -resize 92% \) -gravity north -geometry ${gx}+0 -composite -trim +repage $t/stacked.png
# the full logo keeps the 30 px transparent margin it always had; the streakless
# one stays trimmed, as avatar.zsh and banner.zsh place it themselves
if (( streaks )); then magick $t/stacked.png -bordercolor none -border 30 "$out"; else cp $t/stacked.png "$out"; fi
rm -rf $t
ls -la "$out"
