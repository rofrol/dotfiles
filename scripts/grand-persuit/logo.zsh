#!/bin/zsh
# Texture logo.py's masks like spray paint on a wall: rough edges, a little
# overspray, grain and grime; colours bone, black and blood red.
# Usage: logo.zsh FONT.ttf OUT.png  (FONT: Futura Condensed ExtraBold, cut out of
# macOS's Futura.ttc by split-fonts.py)
set -euo pipefail
D=${0:A:h}; font=$1; out=$2
t=$(mktemp -d)
uv run -q --script $D/logo.py "$font" $t >/dev/null 2>&1
for n in fill outline shadow grand grand_out; do
  rsvg-convert $t/$n.svg -o $t/$n.png
done
read W H <<< "$(magick identify -format '%w %h' $t/fill.png)"
# a spray edge: jitter the mask's edge pixels, then soften slightly
rough() { magick $1 -alpha extract -spread ${2:-2} -blur 0x0.8 -level 35%,65% $3; }
# overspray: a soft halo of the same mask
mist() { magick $1 -alpha extract -blur 0x${2:-6} -evaluate multiply ${3:-0.35} $4; }
# paint a colour through a mask
paint() { magick -size ${W}x${H} xc:"$1" $2 -alpha off -compose CopyOpacity -composite $3; }
# grain: speckled noise that eats a little paint
magick -size ${W}x${H} xc:gray50 +noise Random -channel G -separate -blur 0x0.6 -level 20%,80% $t/grain.png
magick -size $((W/6))x$((H/6)) xc:gray50 +noise Random -channel G -separate -blur 0x2 -resize ${W}x${H}! -level 30%,70% $t/grime.png

rough $t/shadow.png 3 $t/m_shadow.png;   paint '#8E0F16' $t/m_shadow.png $t/l_shadow.png
mist  $t/shadow.png 9 0.30 $t/m_smist.png; paint '#8E0F16' $t/m_smist.png $t/l_smist.png
rough $t/outline.png 2 $t/m_out.png;     paint '#0E0D10' $t/m_out.png $t/l_out.png
rough $t/fill.png 2 $t/m_fill.png
# bone fill, dirtied by the grime, with grain knocked out of the paint
magick -size ${W}x${H} xc:'#F4EEDF' \( $t/grime.png +level 80%,100% \) -compose Multiply -composite $t/bone.png
magick $t/m_fill.png \( $t/grain.png -threshold 82% -negate \) -compose Multiply -composite $t/m_fill2.png
magick $t/bone.png $t/m_fill2.png -alpha off -compose CopyOpacity -composite $t/l_fill.png
rough $t/grand_out.png 2 $t/m_gout.png;  paint '#0E0D10' $t/m_gout.png $t/l_gout.png
rough $t/grand.png 2 $t/m_g.png
magick $t/m_g.png \( $t/grain.png -threshold 90% -negate \) -compose Multiply -composite $t/m_g2.png
paint '#C8141E' $t/m_g2.png $t/l_g.png
mist  $t/grand.png 5 0.25 $t/m_gmist.png; paint '#C8141E' $t/m_gmist.png $t/l_gmist.png

magick -size ${W}x${H} xc:'srgba(0,0,0,0)' -colorspace sRGB -type TrueColorAlpha \
  $t/l_smist.png -compose Over -composite $t/l_shadow.png -composite $t/l_out.png -composite \
  $t/l_fill.png -composite $t/l_gmist.png -composite $t/l_gout.png -composite $t/l_g.png -composite \
  -trim +repage -bordercolor none -border 20 -define png:color-type=6 "$out"
rm -rf $t
ls -la "$out"
