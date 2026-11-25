# /// script
# requires-python = ">=3.11"
# dependencies = ["fonttools==4.55.3", "uharfbuzz==0.45.0", "shapely==2.0.6"]
# ///
"""Grand Persuit logo, gritty: sprayed street lettering, not candy.
Writes one SVG mask per layer (white on transparent) into OUTDIR, for
logo.zsh to texture: PERSUIT with chamfered corners, its outline, a hard
red block shadow, and GRAND as a stencil (cut bridges) in red.
Usage: uv run --script logo4.py FONT.ttf OUTDIR"""
import sys, os
import uharfbuzz as hb
from fontTools.ttLib import TTFont
from fontTools.pens.basePen import BasePen
from shapely.geometry import Polygon, MultiPolygon, box
from shapely.ops import unary_union
from shapely import affinity

font_path, outdir = sys.argv[1], sys.argv[2]
os.makedirs(outdir, exist_ok=True)
tt = TTFont(font_path); gs = tt.getGlyphSet(); upem = tt["head"].unitsPerEm
hbfont = hb.Font(hb.Face(hb.Blob.from_file_path(font_path)))

class Flat(BasePen):
    def __init__(self, gs): super().__init__(gs); self.rings = []; self.cur = []
    def _moveTo(self, p): self.cur = [p]
    def _lineTo(self, p): self.cur.append(p)
    def _curveToOne(self, a, b, c):
        p0 = self.cur[-1]
        for i in range(1, 13):
            t = i / 12; u = 1 - t
            self.cur.append((u**3*p0[0]+3*u*u*t*a[0]+3*u*t*t*b[0]+t**3*c[0], u**3*p0[1]+3*u*u*t*a[1]+3*u*t*t*b[1]+t**3*c[1]))
    def _qCurveToOne(self, a, b):
        p0 = self.cur[-1]
        for i in range(1, 9):
            t = i / 8; u = 1 - t
            self.cur.append((u*u*p0[0]+2*u*t*a[0]+t*t*b[0], u*u*p0[1]+2*u*t*a[1]+t*t*b[1]))
    def _closePath(self):
        if len(self.cur) > 2: self.rings.append(self.cur)
        self.cur = []
    _endPath = _closePath

def glyph(name, s, x, y):
    pen = Flat(gs); gs[name].draw(pen); g = Polygon()
    for r in pen.rings: g = g.symmetric_difference(Polygon([(x + a * s, y - b * s) for a, b in r]).buffer(0))
    return g

def word(text, size, x0, y0, track):
    buf = hb.Buffer(); buf.add_str(text); buf.guess_segment_properties()
    hb.shape(hbfont, buf, {"kern": True})
    s = size / upem; x = 0.0; out = []
    for info, pos in zip(buf.glyph_infos, buf.glyph_positions):
        out.append(glyph(tt.getGlyphName(info.codepoint), s, x0 + x * s, y0))
        x += pos.x_advance + track * upem
    return out

def chamfer(g, r):
    """Cut corners at 45 degrees: the hard, cut look of street lettering."""
    return g.buffer(-r, join_style=2, mitre_limit=1.0).buffer(r, join_style=3)

S = 300
P = unary_union([chamfer(l, 0.03 * S) for l in word("PERSUIT", S, 60, 420, -0.01)])
Graw = word("GRAND", 0.40 * S, 66, 120, 0.30)
# stencil bridges: a horizontal cut through each GRAND letter's middle
G = []
for l in Graw:
    minx, miny, maxx, maxy = l.bounds
    cut = box(minx - 5, miny + 0.50 * (maxy - miny) - 0.035 * S, maxx + 5, miny + 0.50 * (maxy - miny) + 0.0)
    G.append(chamfer(l, 0.015 * S).difference(cut))
G = unary_union(G)

ow = 0.045 * S
outline = P.buffer(ow, join_style=2, mitre_limit=1.5)
shadow = unary_union([affinity.translate(outline, 0.012 * S * i, 0.012 * S * i) for i in range(1, 8)])
G_out = G.buffer(0.025 * S, join_style=2, mitre_limit=1.5)

allg = unary_union([outline, shadow, G_out])
minx, miny, maxx, maxy = allg.bounds
pad = 50; W, H = int(maxx - minx + 2 * pad), int(maxy - miny + 2 * pad)
tx, ty = pad - minx, pad - miny

def d(g):
    gl = g.geoms if isinstance(g, MultiPolygon) else [g]; out = []
    for p in gl:
        if p.is_empty: continue
        for ring in [p.exterior, *p.interiors]:
            out.append("M" + " L".join(f"{a+tx:.1f},{b+ty:.1f}" for a, b in ring.coords) + " Z")
    return " ".join(out)

for name, g in [("fill", P), ("outline", outline), ("shadow", shadow), ("grand", G), ("grand_out", G_out)]:
    with open(f"{outdir}/{name}.svg", "w") as f:
        f.write(f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">'
                f'<path d="{d(g)}" fill="#FFFFFF" fill-rule="evenodd"/></svg>\n')
print(W, H)
