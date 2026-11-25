# /// script
# requires-python = ">=3.11"
# dependencies = ["fonttools==4.55.3", "uharfbuzz==0.45.0"]
# ///
"""Grand Persuit logo v2: upright, a light graffiti touch (consult round
20261125-164147-5a4b). Plain SVG paths, no filters: GRAND small and tracked
wide, flush left above PERSUIT; PERSUIT cream with a thick near-black outline,
a solid red off-register copy down-right, and one fat paint drip from a stem.
Usage: uv run --script logo.py FONT.ttf OUT.svg, then
  inkscape OUT.svg --export-type=png --export-filename=logo.png --export-width=1400
FONT: Futura Condensed ExtraBold, cut out of macOS's Futura.ttc by split-fonts.py."""
import sys
import uharfbuzz as hb
from fontTools.ttLib import TTFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen

font_path, out = sys.argv[1], sys.argv[2]
tt = TTFont(font_path)
gs = tt.getGlyphSet()
upem = tt["head"].unitsPerEm
blob = hb.Blob.from_file_path(font_path)
hbfont = hb.Font(hb.Face(blob))

def shaped(text, size, x0, y0, tracking=0.0):
    """SVG path data of `text` at `size` px, baseline at (x0, y0); returns (d, width, stems)."""
    buf = hb.Buffer(); buf.add_str(text); buf.guess_segment_properties()
    hb.shape(hbfont, buf, {"kern": True})
    s = size / upem
    pen = SVGPathPen(gs)
    x = 0.0; boxes = []
    for info, pos in zip(buf.glyph_infos, buf.glyph_positions):
        name = tt.getGlyphName(info.codepoint)
        tp = TransformPen(pen, (s, 0, 0, -s, x0 + (x + pos.x_offset) * s, y0 - pos.y_offset * s))
        gs[name].draw(tp)
        boxes.append((x0 + x * s, x0 + (x + pos.x_advance) * s))
        x += pos.x_advance + tracking * upem
    return pen.getCommands(), x * s, boxes

cap = tt["OS/2"].sCapHeight
S = 300                       # PERSUIT's size in px
capH = cap * S / upem
X0, Y0 = 60, 120 + 0.30 * S + capH + 40
p_d, p_w, p_boxes = shaped("PERSUIT", S, X0, Y0, tracking=0.01)
g_d, g_w, _ = shaped("GRAND", 0.42 * S, X0 + 6, 120 + 0.30 * S, tracking=0.32)

# one drip from the stem of I (the 6th letter), about 40% of cap height, with a bulb
ix0, ix1 = p_boxes[5]
cx = (ix0 + ix1) / 2
dw = (ix1 - ix0) * 0.40
dl = 0.40 * capH
r = dw * 0.72
drip = (f"M{cx-dw/2:.1f},{Y0-6:.1f} L{cx+dw/2:.1f},{Y0-6:.1f} L{cx+dw/2:.1f},{Y0+dl:.1f} "
        f"A{r:.1f},{r:.1f} 0 1 1 {cx-dw/2:.1f},{Y0+dl:.1f} Z")
off = 0.075 * S                # the red copy's offset
W = int(X0 + p_w + off + 80); H = int(Y0 + dl + 2 * r + off + 60)
ink = "#15131A"; cream = "#F3E8D0"; red = "#E0261B"
sw = 0.075 * capH * 2          # outline: stroke drawn behind, half of it shows
svg = f'''<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">
  <g stroke-linejoin="round" stroke-linecap="round">
    <g transform="translate({off:.1f},{off:.1f})">
      <path d="{p_d}" fill="{ink}" stroke="{ink}" stroke-width="{sw:.1f}"/>
      <path d="{drip}" fill="{ink}" stroke="{ink}" stroke-width="{sw:.1f}"/>
      <path d="{p_d}" fill="{red}"/>
      <path d="{drip}" fill="{red}"/>
    </g>
    <path d="{p_d}" fill="{ink}" stroke="{ink}" stroke-width="{sw:.1f}"/>
    <path d="{drip}" fill="{ink}" stroke="{ink}" stroke-width="{sw:.1f}"/>
    <path d="{p_d}" fill="{cream}"/>
    <path d="{drip}" fill="{cream}"/>
    <path d="{g_d}" fill="{ink}" stroke="{ink}" stroke-width="{sw*0.55:.1f}"/>
    <path d="{g_d}" fill="{red}"/>
  </g>
</svg>
'''
open(out, "w").write(svg)
print(out, W, H)
