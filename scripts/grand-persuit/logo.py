# /// script
# requires-python = ">=3.11"
# dependencies = ["fonttools==4.55.3", "uharfbuzz==0.45.0", "shapely==2.0.6"]
# ///
"""Grand Persuit logo v3: an upright graffiti piece, readable (throw-up and 3D
piece cues, not wildstyle): rounded, inflated letters that overlap a little,
each with a thick outline, a 3D block extruded down-right, white shines on
each letter, a cloud behind the whole piece, two sparkles. Plain SVG paths.
Usage: uv run --script logo.py FONT.ttf OUT.svg, then
  inkscape OUT.svg --export-type=png --export-filename=logo.png --export-width=1400
FONT: Futura Condensed ExtraBold, cut out of macOS's Futura.ttc by split-fonts.py."""
import sys, math
import uharfbuzz as hb
from fontTools.ttLib import TTFont
from fontTools.pens.basePen import BasePen
from shapely.geometry import Polygon, MultiPolygon, LineString, Point
from shapely.ops import unary_union
from shapely import affinity

font_path, out = sys.argv[1], sys.argv[2]
tt = TTFont(font_path); gs = tt.getGlyphSet(); upem = tt["head"].unitsPerEm
hbfont = hb.Font(hb.Face(hb.Blob.from_file_path(font_path)))

class Flat(BasePen):
    """Flattens a glyph into closed rings of points."""
    def __init__(self, gs): super().__init__(gs); self.rings = []; self.cur = []
    def _moveTo(self, p): self.cur = [p]
    def _lineTo(self, p): self.cur.append(p)
    def _curveToOne(self, a, b, c):
        p0 = self.cur[-1]
        for i in range(1, 13):
            t = i / 12; u = 1 - t
            self.cur.append((u**3*p0[0]+3*u*u*t*a[0]+3*u*t*t*b[0]+t**3*c[0],
                             u**3*p0[1]+3*u*u*t*a[1]+3*u*t*t*b[1]+t**3*c[1]))
    def _qCurveToOne(self, a, b):
        p0 = self.cur[-1]
        for i in range(1, 9):
            t = i / 8; u = 1 - t
            self.cur.append((u*u*p0[0]+2*u*t*a[0]+t*t*b[0], u*u*p0[1]+2*u*t*a[1]+t*t*b[1]))
    def _closePath(self):
        if len(self.cur) > 2: self.rings.append(self.cur)
        self.cur = []
    _endPath = _closePath

def glyph_shape(name, s, x, y):
    pen = Flat(gs); gs[name].draw(pen)
    polys = []
    for r in pen.rings:
        polys.append(Polygon([(x + px * s, y - py * s) for px, py in r]))
    # outer rings and holes: even-odd by symmetric difference
    g = Polygon()
    for p in polys: g = g.symmetric_difference(p.buffer(0))
    return g

def word(text, size, x0, y0, squeeze, bounce=()):
    buf = hb.Buffer(); buf.add_str(text); buf.guess_segment_properties()
    hb.shape(hbfont, buf, {"kern": True})
    s = size / upem; x = 0.0; letters = []
    for info, pos in zip(buf.glyph_infos, buf.glyph_positions):
        dy = bounce[len(letters)] * size if len(letters) < len(bounce) else 0
        letters.append(glyph_shape(tt.getGlyphName(info.codepoint), s, x0 + x * s, y0 + dy))
        x += pos.x_advance * squeeze
    return letters

def bubble(g, r):
    """Inflate and round: the throw-up look, counters kept open."""
    return g.buffer(r, join_style=1).buffer(-r * 0.55, join_style=1)

def path(g):
    geoms = g.geoms if isinstance(g, MultiPolygon) else [g]
    d = []
    for p in geoms:
        if p.is_empty: continue
        for ring in [p.exterior, *p.interiors]:
            c = list(ring.coords)
            d.append("M" + " L".join(f"{a:.1f},{b:.1f}" for a, b in c) + " Z")
    return " ".join(d)

S = 260
P = [bubble(l, 0.040 * S) for l in word("PERSUIT", S, 90, 470, 0.86, (0, -0.03, 0.015, -0.02, 0.02, -0.015, 0.01))]
G = [bubble(l, 0.010 * S) for l in word("GRAND", 0.55 * S, 120, 215, 0.88, (0.02, -0.02, 0.01, -0.025, 0.015))]
ink, cream, orange, red, maroon, cloud = "#15131A", "#FFF4D6", "#FF9A1F", "#E0261B", "#5A0E12", "#232A3A"
ow = 0.05 * S                  # outline width (each side)
ex, ey, steps = 0.07 * S, 0.06 * S, 12

def extrude(g):
    return unary_union([affinity.translate(g, ex * i / steps, ey * i / steps) for i in range(steps + 1)])

def shines(g):
    """Two white strokes near a letter's upper left, kept inside it."""
    minx, miny, maxx, maxy = g.bounds
    inner = g.buffer(-0.035 * S)
    w, h = maxx - minx, maxy - miny
    a = LineString([(minx + 0.14*w, miny + 0.26*h), (minx + 0.30*w, miny + 0.09*h)]).buffer(0.014*S, cap_style=1)
    b = Point(minx + 0.40*w, miny + 0.08*h).buffer(0.013*S)
    return unary_union([a, b]).intersection(inner)

allL = P + G
piece = unary_union([l.buffer(ow) for l in allL] + [extrude(l).buffer(ow) for l in allL])
cl = piece.buffer(0.10 * S, join_style=1).simplify(1.0)
minx, miny, maxx, maxy = cl.bounds
pad = 40
W, H = int(maxx - minx + 2 * pad), int(maxy - miny + 2 * pad)
tx, ty = pad - minx, pad - miny

def stars():
    out = []
    for (cx, cy, r) in [(maxx - 0.05*S, miny + 0.22*S, 0.10*S), (minx + 0.12*S, maxy - 0.10*S, 0.065*S)]:
        pts = []
        for k in range(8):
            ang = math.pi / 4 * k; rr = r if k % 2 == 0 else r * 0.18
            pts.append((cx + rr * math.cos(ang), cy + rr * math.sin(ang)))
        out.append(Polygon(pts))
    return out

L = []
L.append(f'<path d="{path(cl)}" fill="{cloud}" stroke="#FFFFFF" stroke-opacity="0.85" stroke-width="{0.018*S:.1f}"/>')
def letter_group(letters, top, bottom, ext):
    for g in letters:  # left to right: each later letter overlaps the one before
        e = extrude(g)
        L.append(f'<path d="{path(unary_union([g, e]).buffer(ow, join_style=1))}" fill="{ink}"/>')
        L.append(f'<path d="{path(e.difference(g))}" fill="{ext}"/>')
        L.append(f'<path d="{path(g)}" fill="url(#{top})"/>')
        L.append(f'<path d="{path(shines(g))}" fill="#FFFFFF"/>')
letter_group(G, "gG", None, maroon)
letter_group(P, "gP", None, maroon)
for st in stars():
    L.append(f'<path d="{path(st)}" fill="#FFFFFF"/>')

y0P, y1P = P[0].bounds[1], P[0].bounds[3]
y0G, y1G = G[0].bounds[1], G[0].bounds[3]
svg = f'''<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}">
  <defs>
    <linearGradient id="gP" gradientUnits="userSpaceOnUse" x1="0" y1="{y0P:.0f}" x2="0" y2="{y1P:.0f}">
      <stop offset="0" stop-color="{cream}"/><stop offset="0.55" stop-color="#FFD36B"/><stop offset="1" stop-color="{orange}"/>
    </linearGradient>
    <linearGradient id="gG" gradientUnits="userSpaceOnUse" x1="0" y1="{y0G:.0f}" x2="0" y2="{y1G:.0f}">
      <stop offset="0" stop-color="#FF5A4A"/><stop offset="1" stop-color="{red}"/>
    </linearGradient>
  </defs>
  <g transform="translate({tx:.1f},{ty:.1f})" stroke-linejoin="round">
    {chr(10).join(L)}
  </g>
</svg>
'''
open(out, "w").write(svg)
print(out, W, H)
