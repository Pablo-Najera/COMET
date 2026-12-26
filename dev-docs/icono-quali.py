# Icono de QUALIA: la «O» de COMET con la Q de Major Mono Display en su interior.
# Uso: python3 dev-docs/icono-quali.py   (necesita rsvg-convert y Pillow)
# Crea inst/app/www/quali-favicon*.{svg,png} e installer/quali.ico. En los tamaños
# pequeños, los trazos son más gruesos, para que se lean en la barra de tareas.
import io, re, subprocess
from PIL import Image
www = "inst/app/www/"
base = open(www + "favicon.svg", encoding="utf8").read()
q = re.search(r' d="(.*?Z)M829', open(www + "quali-logo-white.svg", encoding="utf8").read(), re.S).group(1)
def svg(stroke, size, ring=0, small=False):
    # La Q ocupa x 81-655, y -712-33: se centra en el anillo (128, 128) con altura `size`.
    k = size / 745
    letter = f'<g transform="translate(128 128) scale({k:.5f}) translate(-368 339.5)"><path fill="#23251f" stroke="#23251f" stroke-width="{stroke}" stroke-linejoin="round" d="{q}"/></g>'
    s = base[:base.rindex("</svg>")] + letter + "</svg>"
    if small:  # anillo del mismo tamaño que en comet.ico
        s = s.replace('x="10" y="10" width="236" height="236"', 'x="22" y="22" width="212" height="212"', 1)
    if ring:
        s = s.replace('<path fill="#23251f" fill-rule', f'<path stroke="#23251f" stroke-width="{ring}" fill="#23251f" fill-rule', 1)
    return s
def png(s, px):
    return Image.open(io.BytesIO(subprocess.run(["rsvg-convert", "-w", str(px), "-h", str(px)], input=s.encode(), capture_output=True, check=True).stdout)).convert("RGBA")
def pick(px): return svg(75, 128, 9) if px <= 24 else svg(48, 122, 4) if px <= 32 else svg(40, 112, 2, True) if px <= 48 else svg(30, 106, 0, True)
if __name__ == "__main__":
    open(www + "quali-favicon.svg", "w", encoding="utf8").write(svg(34, 118))
    for px, name in ((32, "-32"), (192, "-192"), (256, "")): png(pick(px), px).save(www + f"quali-favicon{name}.png")
    sizes = (16, 20, 24, 32, 40, 48, 64, 128, 256)
    ims = [png(pick(s), s) for s in sizes]
    ims[-1].save("installer/quali.ico", sizes=[(s, s) for s in sizes], append_images=ims[:-1])
