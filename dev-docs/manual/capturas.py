# Capturas de la interfaz para el manual (inst/manual/img/).
# Uso: con COMET en marcha en http://127.0.0.1:8765, python3 dev-docs/manual/capturas.py [carpeta] [idioma]
#   Español: python3 dev-docs/manual/capturas.py inst/manual/img es
#   Inglés:  python3 dev-docs/manual/capturas.py inst/manual/img/en en
# Necesita Playwright para Python y Google Chrome.
import asyncio, os, sys
from playwright.async_api import async_playwright

OUT = sys.argv[1] if len(sys.argv) > 1 else "inst/manual/img"
LANG = sys.argv[2] if len(sys.argv) > 2 else "es"
CANCEL = "Cancelar" if LANG == "es" else "Cancel"
URL = "http://127.0.0.1:8765"
HIDE = "#shiny-notification-panel,.tabulator-tooltip,.cm-tooltip{display:none!important}"

async def shot(pg, name, clip=None):
    await pg.mouse.move(2, 890)
    await pg.wait_for_timeout(600)
    await pg.screenshot(path=os.path.join(OUT, name + ".png"), clip=clip)

# Marca partes de la interfaz con números (y un recuadro en las zonas grandes).
ANNOTATE = """(items) => {
  document.querySelectorAll('.m-ann').forEach(e => e.remove());
  for (const [sel, n, pos, outline] of items) {
    const el = document.querySelector(sel); if (!el) continue;
    const r = el.getBoundingClientRect();
    if (outline) {
      const o = document.createElement('div'); o.className = 'm-ann';
      o.style.cssText = `position:fixed;left:${r.left+2}px;top:${r.top+2}px;width:${r.width-4}px;height:${r.height-4}px;` +
        'border:2px dashed #e3a92b;border-radius:6px;pointer-events:none;z-index:9998';
      document.body.appendChild(o);
    }
    const b = document.createElement('div'); b.className = 'm-ann'; b.textContent = n;
    const x = pos.includes('r') ? r.right - 14 : pos.includes('c') ? r.left + r.width / 2 - 13 : r.left - 4;
    const y = pos.includes('b') ? r.bottom - 14 : pos.includes('m') ? r.top + r.height / 2 - 13 : r.top - 6;
    const cx = Math.min(Math.max(x, 2), innerWidth - 30), cy = Math.min(Math.max(y, 2), innerHeight - 30);
    b.style.cssText = `position:fixed;left:${cx}px;top:${cy}px;width:26px;height:26px;border-radius:50%;` +
      'background:#e3a92b;color:#1f2a35;font:700 13px/22px "IBM Plex Sans",sans-serif;text-align:center;' +
      'border:2px solid #fff;box-shadow:0 1px 4px rgba(0,0,0,.35);z-index:9999;pointer-events:none';
    document.body.appendChild(b);
  }
}"""

async def fresh(b):
    pg = await b.new_page(viewport={"width": 1440, "height": 900}, device_scale_factor=1.25)
    # Idioma del programa y de los resultados (ajustes guardados en el navegador).
    await pg.add_init_script("localStorage.setItem('comet.settings', JSON.stringify({lang: '%s', results_lang: '%s'}))" % (LANG, LANG))
    await pg.goto(URL); await pg.wait_for_timeout(3500)
    await pg.add_style_tag(content=HIDE)
    return pg

async def example(pg):
    await pg.evaluate("Shiny.setInputValue('ribbon_action', {action:'example', nonce: Math.random()}, {priority:'event'})")
    await pg.wait_for_timeout(2500)

async def main():
    os.makedirs(OUT, exist_ok=True)
    async with async_playwright() as p:
        b = await p.chromium.launch(executable_path="/usr/bin/google-chrome", args=["--no-sandbox"])
        pg = await fresh(b)
        await shot(pg, "bienvenida")
        await example(pg)
        await pg.locator("#cm-grid .tabulator-col[tabulator-field=f5]").click(); await pg.wait_for_timeout(800)
        await shot(pg, "hoja")
        # Calcular y filtrar
        await pg.evaluate("Shiny.setInputValue('ribbon_action', {action:'compute', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(1500)
        await pg.mouse.move(2, 890); await pg.wait_for_timeout(500)
        await pg.locator(".modal.show .modal-content").screenshot(path=os.path.join(OUT, "calcular.png"))
        await pg.locator(".modal.show .modal-footer button", has_text=CANCEL).click(); await pg.wait_for_timeout(800)
        await pg.evaluate("Shiny.setInputValue('ribbon_action', {action:'filter', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(1500)
        await pg.mouse.move(2, 890); await pg.wait_for_timeout(500)
        await pg.locator(".modal.show .modal-content").screenshot(path=os.path.join(OUT, "filtro.png"))
        await pg.locator(".modal.show .modal-footer button", has_text=CANCEL).click(); await pg.wait_for_timeout(800)
        # Reestructurar, con tres columnas elegidas.
        await pg.set_viewport_size({"width": 1440, "height": 1300})
        await pg.evaluate("Shiny.setInputValue('ribbon_action', {action:'restructure', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(1500)
        await pg.evaluate("$('select[id^=rs_cols_]')[0].selectize.setValue(['ansiedad_pre', 'ansiedad_post', 'ansiedad_seguimiento'])")
        await pg.wait_for_timeout(3000)
        await pg.mouse.move(2, 890); await pg.wait_for_timeout(500)
        await pg.locator(".modal.show .modal-content").screenshot(path=os.path.join(OUT, "reestructurar.png"))
        await pg.locator(".modal.show .modal-footer button", has_text=CANCEL).click(); await pg.wait_for_timeout(800)
        await pg.set_viewport_size({"width": 1440, "height": 900})
        # Un análisis con su resultado
        await pg.locator(".cm-tab[data-view=analyses]").click(); await pg.wait_for_timeout(1000)
        await pg.evaluate("Shiny.setInputValue('new_analysis', {id:'ttest_ind', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(2500)
        await pg.evaluate("$('select[id$=_vars]')[0].selectize.setValue(['ansiedad_post']); $('select[id$=_group]')[0].selectize.setValue('grupo')")
        await pg.wait_for_timeout(6000)
        await shot(pg, "lista-variables", clip={"x": 0, "y": 100, "width": 460, "height": 470})
        # Panel de opciones replegado (franja con los iconos).
        await pg.locator(".cm-fold").click(); await pg.wait_for_timeout(1200)
        await shot(pg, "panel-replegado", clip={"x": 0, "y": 100, "width": 900, "height": 330})
        await pg.locator(".cm-fold").click(); await pg.wait_for_timeout(1200)
        # Partes de la interfaz, numeradas (capítulo «La interfaz»).
        await pg.mouse.move(2, 890)
        await pg.evaluate(ANNOTATE, [
            [".cm-appbar", 1, "cm", True], [".cm-filebtn", 2, "tr", False], [".cm-tabs", 3, "tr", False],
            [".cm-ribbon-analysis", 4, "bl", True], [".cm-ribbon-analysis .dropdown:nth-of-type(1) .cm-rbtn", 5, "tr", False],
            [".cm-ribbon-analysis .cm-soon", 6, "tr", False], ["[data-action=assistant_analysis]", 7, "tr", False],
            [".cm-ribbon-analysis .cm-module", 8, "tr", False],
            [".cm-ribbon-analysis .cm-search", 9, "tr", False], ["[data-cm-do=redo]", 10, "bl", False],
            [".cm-iconbtn[data-cm-manual]", 11, "bl", False],
            [".cm-iconbtn[data-cm-drawer-tab]", 12, "bl", False], ["#pane-options-analysis", 13, "bl", True],
            [".cm-stack-item.is-open .cm-stack-head", 14, "tr", False], [".cm-stack-item.is-open .cm-varlist", 15, "tr", False],
            [".cm-opt-variables", 16, "tr", False], [".cm-opt-section:not(.cm-opt-section-variables)", 17, "tr", False],
            [".cm-results", 18, "bl", True], [".cm-result", 19, "tr", False], [".cm-result figure", 20, "tl", False]])
        await pg.wait_for_timeout(400)
        await pg.screenshot(path=os.path.join(OUT, "partes-analisis.png"))
        await pg.evaluate("document.querySelectorAll('.m-ann').forEach(e => e.remove())")
        await pg.locator(".cm-iconbtn[data-cm-drawer-tab=options]").click(); await pg.wait_for_timeout(1500)
        await shot(pg, "preferencias")
        await pg.locator(".offcanvas .btn-close").click(); await pg.wait_for_timeout(800)
        # Vista de datos numerada.
        await pg.locator(".cm-tab[data-view=data]").click(); await pg.wait_for_timeout(1200)
        await pg.locator("#cm-grid .tabulator-col[tabulator-field=f5]").click(); await pg.wait_for_timeout(800)
        await pg.mouse.move(2, 890)
        await pg.evaluate(ANNOTATE, [
            [".cm-view:not([style*=none]) .cm-ribbon", 1, "bl", True], [".cm-grid-pane", 2, "bl", True],
            ["#cm-grid .tabulator-col[tabulator-field=f5]", 3, "tr", False], ["#cm-grid .tabulator-row:nth-child(3) .tabulator-row-header", 4, "tl", False],
            ["#pane-variable", 5, "br", True], [".cm-statusbar", 6, "cm", False]])
        await pg.wait_for_timeout(400)
        await pg.screenshot(path=os.path.join(OUT, "partes-datos.png"))
        await pg.evaluate("document.querySelectorAll('.m-ann').forEach(e => e.remove())")
        await b.close()

asyncio.run(main())

# Reduce las capturas a 256 colores (pesan mucho menos y se ven igual).
from PIL import Image
for f in os.listdir(OUT):
    if f.endswith(".png"):
        path = os.path.join(OUT, f)
        Image.open(path).convert("RGB").quantize(256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE).save(path, optimize=True)
