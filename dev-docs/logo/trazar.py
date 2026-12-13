import numpy as np, potrace
from PIL import Image
im = Image.open('/tmp/giflast.png').convert('RGB')
W, H = im.size
UP = 6
big = im.resize((W*UP, H*UP), Image.LANCZOS)
a = np.asarray(big).astype(float)
r, g, b = a[..., 0], a[..., 1], a[..., 2]
lum = 0.299*r + 0.587*g + 0.114*b
# oscuro (letras) y dorado (punto)
dark = lum < 128
goldness = (r - b)          # el dorado tiene r mucho mayor que b
gold = (goldness > 45) & (lum > 90) & (lum < 215)
def trace(mask):
    bm = potrace.Bitmap(~mask)
    path = bm.trace(turdsize=40, turnpolicy=potrace.POTRACE_TURNPOLICY_MINORITY, alphamax=1.0, opticurve=True, opttolerance=0.2)
    d = []
    for curve in path:
        sp = curve.start_point
        d.append(f"M{sp.x/UP:.3f},{sp.y/UP:.3f}")
        for seg in curve.segments:
            if seg.is_corner:
                d.append(f"L{seg.c.x/UP:.3f},{seg.c.y/UP:.3f}L{seg.end_point.x/UP:.3f},{seg.end_point.y/UP:.3f}")
            else:
                d.append(f"C{seg.c1.x/UP:.3f},{seg.c1.y/UP:.3f} {seg.c2.x/UP:.3f},{seg.c2.y/UP:.3f} {seg.end_point.x/UP:.3f},{seg.end_point.y/UP:.3f}")
        d.append("Z")
    return "".join(d)
dd = trace(dark); gd = trace(gold)
ys, xs = np.where(dark | gold)
x0, y0, x1, y1 = xs.min()/UP, ys.min()/UP, xs.max()/UP, ys.max()/UP
pad = 4
vb = f"{x0-pad:.1f} {y0-pad:.1f} {x1-x0+2*pad:.1f} {y1-y0+2*pad:.1f}"
svg = f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="{vb}">
<path fill="#23251f" fill-rule="evenodd" d="{dd}"/>
<path fill="#ba9450" fill-rule="evenodd" d="{gd}"/>
</svg>'''
open('comet-logo.svg', 'w').write(svg)
print("viewBox", vb, len(svg))

# Solo la «o» (con su punto): región de la letra en la imagen original.
OX0, OX1 = 228, 470
cols = np.arange(W*UP) / UP
region = (cols >= OX0) & (cols <= OX1)
od = trace(dark & region[None, :])
og = trace(gold & region[None, :])
ys, xs = np.where((dark | gold) & region[None, :])
x0, y0, x1, y1 = xs.min()/UP, ys.min()/UP, xs.max()/UP, ys.max()/UP
side = max(x1 - x0, y1 - y0)
cx, cy = (x0 + x1)/2, (y0 + y1)/2
vb = f"{cx-side/2:.2f} {cy-side/2:.2f} {side:.2f} {side:.2f}"
open('comet-o.svg', 'w').write(f'''<svg xmlns="http://www.w3.org/2000/svg" viewBox="{vb}">
<path fill="#23251f" fill-rule="evenodd" d="{od}"/>
<path fill="#ba9450" fill-rule="evenodd" d="{og}"/>
</svg>''')
print("o", vb)
