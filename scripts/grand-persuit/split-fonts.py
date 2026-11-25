# /// script
# dependencies = ["fonttools==4.55.3"]
# ///
import sys, pathlib
from fontTools.ttLib import TTCollection
out = pathlib.Path(sys.argv[1])
for p in sys.argv[2:]:
    c = TTCollection(p)
    for i, f in enumerate(c.fonts):
        n = f["name"].getDebugName(4)
        if any(k in n for k in ("Heavy", "ExtraBold", "Black", "Condensed Bold")):
            dst = out / (n.replace(" ", "-") + ".ttf"); f.save(dst); print(dst.name)
