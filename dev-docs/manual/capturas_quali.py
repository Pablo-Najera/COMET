# Capturas de QUALIA para su manual (inst/manual/img/quali-*.png), con el proyecto de ejemplo.
# Uso: con COMET en marcha en http://127.0.0.1:8765 (sin proyecto abierto):
#   python3 dev-docs/manual/capturas_quali.py inst/manual/img es
#   python3 dev-docs/manual/capturas_quali.py inst/manual/img/en en
# El ejemplo está en español también con la interfaz en inglés. Necesita Playwright, PyYAML, Pillow y Google Chrome.
import os, re, sys
import yaml
from PIL import Image
from playwright.sync_api import sync_playwright

ROOT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")
OUT = sys.argv[1] if len(sys.argv) > 1 else "inst/manual/img"
LANG = sys.argv[2] if len(sys.argv) > 2 else "es"
ONLY = sys.argv[3].split(",") if len(sys.argv) > 3 else None
URL = "http://127.0.0.1:8765"
TX = yaml.safe_load(open(os.path.join(ROOT, "inst/i18n", LANG + ".yaml"), encoding="utf-8"))["quali"]["js"]
ANNOTATE = re.search(r'ANNOTATE = """(.*?)"""', open(os.path.join(os.path.dirname(os.path.abspath(__file__)), "capturas.py"), encoding="utf-8").read(), re.S).group(1)
HIDE = "#shiny-notification-panel,.shiny-notification,.cm-tooltip,.tooltip{display:none!important} *{caret-color:transparent!important}"
made = []


def t(key, **kw):
    v = TX
    for k in key.split("."):
        v = v[k]
    for k, x in kw.items():
        v = v.replace("{" + k + "}", str(x))
    return v


def main():
    os.makedirs(OUT, exist_ok=True)
    with sync_playwright() as pw:
        b = pw.chromium.launch(channel="chrome", args=["--no-sandbox"])
        cx = b.new_context(viewport={"width": 1280, "height": 800}, device_scale_factor=1.25)
        cx.add_init_script("localStorage.setItem('comet.settings', JSON.stringify({lang: '%s', results_lang: '%s'}))" % (LANG, LANG))
        pg = cx.new_page(); pg.goto(URL); pg.wait_for_selector(".cm-tab"); pg.wait_for_timeout(3000)
        if pg.locator("#quali_discard").count():
            pg.click("#quali_discard"); pg.wait_for_timeout(600)
        pg.click(".cm-tab[data-view=analyses]")
        with cx.expect_page() as pi:
            pg.click(".cm-module")
        q = pi.value
        q.set_viewport_size({"width": 1280, "height": 800}); q.wait_for_selector(".cq-welcome"); q.add_style_tag(content=HIDE)

        def shot(name, sel=None, clip=None, pad=0):
            q.wait_for_timeout(500)
            path = os.path.join(OUT, "quali-" + name + ".png")
            if sel:
                r = q.locator(sel).first.bounding_box()
                x, y = max(0, r["x"] - pad), max(0, r["y"] - pad)
                clip = {"x": x, "y": y, "width": min(1280 - x, r["width"] + 2 * pad), "height": min(800 - y, r["height"] + 2 * pad)}
            q.screenshot(path=path, clip=clip); made.append(path)

        def tab(name):
            q.click(f"[data-cq-tab={name}]"); q.wait_for_timeout(700)

        def esc():
            q.keyboard.press("Escape"); q.wait_for_timeout(350)

        def doc(i):
            q.locator(".cq-doc").nth(i).click(); q.wait_for_timeout(700)

        def hl(i):
            return q.evaluate("i=>{const c=document.querySelectorAll('#cq-text .cq-hl')[i].getClientRects()[0];return [c.left+15,c.top+c.height/2]}", i)

        def select(text):
            r = q.evaluate("""f=>{for(const e of document.querySelectorAll('#cq-text [data-s]')){const i=e.textContent.indexOf(f);if(i>=0){const r=document.createRange();r.setStart(e.firstChild,i);r.setEnd(e.firstChild,i+f.length);e.scrollIntoView({block:'center'});const c=r.getClientRects(),a=c[0],b=c[c.length-1];return [a.left+1,a.top+a.height/2,b.right-1,b.top+b.height/2]}}return null}""", text)
            q.mouse.move(r[0], r[1]); q.mouse.down(); q.mouse.move(r[2], r[3], steps=6); q.mouse.up(); q.wait_for_selector("#cq-pop:not([hidden])")

        def button(key, **kw):
            q.locator("button:visible", has_text=t(key, **kw)).first.click(); q.wait_for_timeout(700)

        q.locator(".cq-welcome .btn", has_text=t("example")).click(); q.wait_for_selector("#cq-text .cq-hl"); q.wait_for_timeout(1500)
        env = dict(q=q, pg=pg, shot=shot, tab=tab, esc=esc, doc=doc, hl=hl, select=select, button=button)
        for f in STEPS:
            if ONLY and f.__name__ not in ONLY:
                continue
            f(**env)
        b.close()


def partes(q, shot, **k):
    q.evaluate(ANNOTATE, [["[data-cq-tab=docs]", 1, "bl", False], [".cq-side", 2, "tr", True], [".cq-status-select", 3, "tr", False],
                          ["[data-mode=link]", 4, "tr", False], ["#cq-text .cq-hl", 5, "tr", False], [".cq-link-label", 6, "tr", False],
                          [".cq-panel", 7, "tr", True], ["#cq-status", 8, "tr", False], ["#cq-to-comet", 9, "bl", False]])
    shot("partes"); q.evaluate("document.querySelectorAll('.m-ann').forEach(e => e.remove())")


def datos(q, shot, button, **k):
    button("doc_details"); shot("datos", clip={"x": 0, "y": 40, "width": 1280, "height": 470}); button("doc_details")


def participantes(q, shot, button, esc, **k):
    button("people"); shot("participantes", ".cq-dialog", pad=8); esc()


def seudonimizar(q, shot, button, esc, **k):
    button("pseudo"); q.wait_for_selector(".cq-pseudo-table"); shot("seudonimizar", ".cq-dialog", pad=8); esc()


def codificar(q, shot, doc, select, esc, **k):
    doc(3); select("duermo cuatro o cinco horas"); q.keyboard.type("f"); q.wait_for_timeout(400)
    shot("codificar", clip={"x": 292, "y": 88, "width": 988, "height": 480}); esc(); esc(); doc(0)


def segmento(q, shot, doc, hl, esc, **k):
    doc(0); q.mouse.click(*hl(0)); q.wait_for_selector("#cq-pop:not([hidden])"); shot("segmento", "#cq-pop", pad=70); esc()


def buscar(q, shot, button, esc, **k):
    button("search_all"); q.fill("#cq-find-term", "beca, exam*"); q.wait_for_timeout(1500); shot("buscar", ".cq-dialog", pad=8); esc()


def resaltar(q, shot, doc, esc, **k):
    doc(0); q.locator("#cq-codes-panel [data-code]", has_text="Manifestaciones").first.click(); q.wait_for_timeout(1800); shot("resaltar"); esc()


def codigos(q, shot, tab, **k):
    tab("codes"); q.locator(".cq-node", has_text="Físicas").first.click(); shot("codigos")


def dividir(q, shot, tab, button, esc, **k):
    tab("codes"); q.locator(".cq-node", has_text="Apoyo social").first.click(); q.wait_for_timeout(400); button("split")
    q.wait_for_selector("[data-split]")
    for n in ("Familia y amistades", "Profesorado"):
        q.fill("#cq-split-name", n); q.keyboard.press("Enter"); q.wait_for_timeout(200)
    shot("dividir", ".cq-dialog", pad=8); esc()


def relacionar(q, shot, tab, doc, hl, esc, **k):
    tab("docs"); doc(0); q.click("[data-mode=link]"); q.wait_for_timeout(400)
    a, b = hl(0), hl(q.locator("#cq-text .cq-hl").count() - 1)
    q.mouse.move(*a); q.mouse.down(); q.mouse.move(*b, steps=8); q.mouse.up(); q.wait_for_selector(".cq-dialog")
    shot("relacionar"); esc(); q.click("[data-mode=code]")


def tipos(q, shot, tab, **k):
    tab("codes"); q.click("[data-code-view=types]"); q.wait_for_timeout(400); q.locator(".cq-node", has_text="Provoca").first.click()
    shot("tipos"); q.click("[data-code-view=codes]")


def mapa(q, shot, tab, esc, **k):
    tab("codes"); q.click("[data-code-view=map]"); q.wait_for_selector(".cq-map-node"); q.wait_for_timeout(600)
    q.locator("#cq-map [data-edge]").first.dispatch_event("click"); q.wait_for_timeout(600); shot("mapa", clip={"x": 0, "y": 0, "width": 1280, "height": 480}); esc(); q.click("[data-code-view=codes]")


def matriz(q, shot, tab, **k):
    tab("matrix"); q.click("#cq-mx-0-0"); q.wait_for_timeout(600)
    q.keyboard.type("Duerme mal y le da vueltas a lo que falta. Se imagina suspendiendo."); q.keyboard.press("Tab"); q.wait_for_timeout(700)
    q.click("#cq-mx-0-0"); q.wait_for_timeout(500); shot("matriz", clip={"x": 0, "y": 0, "width": 1280, "height": 640})


def memos(q, shot, tab, button, **k):
    tab("memos"); q.fill("#cq-diary-new", "La culpa hacia la familia aparece junto al dinero en dos entrevistas. Leo las otras dos con esa pregunta antes de crear un código propio.")
    button("diary_add"); q.wait_for_timeout(500); shot("memos")


def analisis(q, shot, tab, **k):
    tab("analysis"); q.evaluate("document.querySelectorAll('#cq-an-side details').forEach(d=>{d.open=true})")
    # Por defecto no hay ningún análisis marcado.
    for n in ("segments", "freq", "matrix"): q.check(f"[data-an={n}]"); q.wait_for_timeout(200)
    q.wait_for_selector("#cq_results table"); q.wait_for_timeout(2500); shot("analisis")


def cruzada(q, shot, tab, **k):
    tab("analysis"); q.evaluate("document.querySelectorAll('#cq-an-side details').forEach(d=>{d.open=true})")
    for n in q.evaluate("[...document.querySelectorAll('[data-an]:checked')].map(e => e.dataset.an)"):
        q.uncheck(f"[data-an={n}]"); q.wait_for_timeout(200)
    q.check("[data-an=cross]"); q.wait_for_timeout(600)
    q.select_option("#cq-cross_rows", label=t("cross_cat", n="Manifestaciones")); q.select_option("#cq-cross_cols", label=t("cross_lev", n="Intensidad"))
    q.select_option("#cq-cross_by", "segment"); q.wait_for_timeout(3000); q.locator("#cq-cross_rows").evaluate("e => e.scrollIntoView({block: 'center'})"); shot("cruzada", clip={"x": 0, "y": 0, "width": 1280, "height": 560})


def exportar(q, shot, tab, button, esc, **k):
    tab("docs"); button("docs_export"); shot("exportar", ".cq-dialog", pad=8); esc()


def llevar(q, shot, tab, **k):
    tab("analysis"); q.evaluate("document.querySelectorAll('#cq-an-side details').forEach(d=>{d.open=true})")
    b = q.locator("button", has_text=t("an_to_new")).first
    b.evaluate("e => e.scrollIntoView({block: 'center'})"); q.wait_for_timeout(400)
    r = q.locator("#cq-an-side details", has=q.locator("button", has_text=t("an_to_new"))).last.bounding_box()
    shot("llevar", clip={"x": 0, "y": max(44, r["y"] - 6), "width": r["x"] + r["width"] + 12, "height": min(760 - max(44, r["y"] - 6), r["height"] + 12)})


STEPS = [partes, datos, participantes, seudonimizar, codificar, segmento, buscar, resaltar, codigos, dividir, tipos, relacionar, mapa, matriz, memos, analisis, cruzada, exportar, llevar]
main()
# 256 colores: pesan mucho menos y se ven igual.
for path in made:
    Image.open(path).convert("RGB").quantize(256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE).save(path, optimize=True)
print(len(made), "capturas,", sum(os.path.getsize(p) for p in made) // 1024, "KB")
