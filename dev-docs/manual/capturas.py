# Capturas de la interfaz para el manual (inst/manual/img/).
# Uso: con COMET en marcha en http://127.0.0.1:8765, python3 dev-docs/manual/capturas.py
# Necesita Playwright para Python y Google Chrome.
import asyncio, os, sys
from playwright.async_api import async_playwright

OUT = sys.argv[1] if len(sys.argv) > 1 else "inst/manual/img"
URL = "http://127.0.0.1:8765"
HIDE = "#shiny-notification-panel,.tabulator-tooltip,.cm-tooltip{display:none!important}"

async def shot(pg, name, clip=None):
    await pg.mouse.move(2, 890)
    await pg.wait_for_timeout(600)
    await pg.screenshot(path=os.path.join(OUT, name + ".png"), clip=clip)

async def fresh(b):
    pg = await b.new_page(viewport={"width": 1440, "height": 900}, device_scale_factor=1.25)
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
        await pg.locator(".modal.show .modal-footer button", has_text="Cancelar").click(); await pg.wait_for_timeout(800)
        await pg.evaluate("Shiny.setInputValue('ribbon_action', {action:'filter', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(1500)
        await pg.mouse.move(2, 890); await pg.wait_for_timeout(500)
        await pg.locator(".modal.show .modal-content").screenshot(path=os.path.join(OUT, "filtro.png"))
        await pg.locator(".modal.show .modal-footer button", has_text="Cancelar").click(); await pg.wait_for_timeout(800)
        # Un análisis con su resultado
        await pg.locator(".cm-tab[data-view=analyses]").click(); await pg.wait_for_timeout(1000)
        await pg.evaluate("Shiny.setInputValue('new_analysis', {id:'ttest_ind', nonce: Math.random()}, {priority:'event'})")
        await pg.wait_for_timeout(2500)
        await pg.evaluate("$('select[id$=_vars]')[0].selectize.setValue(['ansiedad_post']); $('select[id$=_group]')[0].selectize.setValue('grupo')")
        await pg.wait_for_timeout(6000)
        await shot(pg, "interfaz")
        await pg.locator(".cm-varlist-toggle").first.click(); await pg.wait_for_timeout(600)
        await shot(pg, "lista-variables", clip={"x": 0, "y": 100, "width": 400, "height": 520})
        await pg.locator(".cm-varlist-toggle").first.click()
        await pg.locator(".cm-iconbtn[data-cm-drawer-tab=options]").click(); await pg.wait_for_timeout(1500)
        await shot(pg, "opciones")
        await b.close()

asyncio.run(main())

# Reduce las capturas a 256 colores (pesan mucho menos y se ven igual).
from PIL import Image
for f in os.listdir(OUT):
    if f.endswith(".png"):
        path = os.path.join(OUT, f)
        Image.open(path).convert("RGB").quantize(256, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE).save(path, optimize=True)
