# Capturas de las tarjetas de Modelos mixtos (inst/manual/img/ y img/en/).
# Uso: python3 dev-docs/manual/capturas_mixtos.py   (arranca COMET con datos simulados)
import asyncio, subprocess, time
from playwright.async_api import async_playwright

R = r'''
set.seed(5); e <- expand.grid(alumno = 1:6, aula = 1:3, col = 1:12, ejercicio = 1:5); n <- nrow(e)
k <- function(...) interaction(..., drop = TRUE); u <- function(f, s) rnorm(nlevels(f), 0, s)[f]
e$horas <- round(rnorm(n, 10, 3), 1); e$renta <- round(rnorm(12, 20, 4), 1)[e$col]
e$nota <- round(6 + .17 * e$horas + u(factor(e$col), 1) + u(k(e$col, e$aula), .7) + u(k(e$col, e$aula, e$alumno), .8) + u(factor(e$ejercicio), .6) + rnorm(n), 2)
e$alumno <- as.integer(k(e$col, e$aula, e$alumno)); e$colegio <- paste0("C", e$col); e$ejercicio <- paste0("E", e$ejercicio)
comet::run_app(comet::comet_dataset(e[c("colegio", "aula", "alumno", "ejercicio", "renta", "horas", "nota")]), launch.browser = FALSE, port = 8766)
'''

async def main():
    async with async_playwright() as p:
        b = await p.chromium.launch(executable_path="/usr/bin/google-chrome", args=["--no-sandbox"])
        for lang, out in [("es", "inst/manual/img"), ("en", "inst/manual/img/en")]:
            pg = await b.new_page(viewport={"width": 1440, "height": 2400}, device_scale_factor=1.25)
            await pg.add_init_script("localStorage.setItem('comet.settings', JSON.stringify({lang: '%s', results_lang: '%s'}))" % (lang, lang))
            await pg.goto("http://127.0.0.1:8766"); await pg.wait_for_timeout(4000)
            await pg.locator(".cm-tab[data-view=analyses]").click(); await pg.wait_for_timeout(800)
            await pg.evaluate("Shiny.setInputValue('new_analysis', {id:'mixed', nonce: Math.random()}, {priority:'event'})"); await pg.wait_for_timeout(2500)
            for k, v in [("cluster", ["colegio", "aula", "ejercicio"]), ("dv", "nota"), ("covariates", ["horas", "renta"])]:
                await pg.evaluate("([k,v]) => $('select[id$=_' + k + ']')[0].selectize.setValue(v)", [k, v]); await pg.wait_for_timeout(1500)
            await pg.evaluate("document.querySelector('.cm-mixed').closest('details').open = true"); await pg.wait_for_timeout(500)
            async def click(sel, n=0):
                await pg.locator(sel).nth(n).click(); await pg.wait_for_timeout(1500)
            await pg.locator("select[data-k=in][data-a=aula]").select_option("colegio"); await pg.wait_for_timeout(1500)
            await click("input[data-k=slope][data-a=colegio][data-b=horas]")
            await click("input[data-k=mod][data-a=renta][data-b=horas]")
            await click(".cm-mx-all .cm-mx-act")
            await click(".cm-mx-card.is-crossed .cm-mx-note .cm-mx-act")
            await pg.wait_for_timeout(3000)
            await pg.locator(".cm-mixed").screenshot(path=out + "/modelos-mixtos.png")
        await b.close()

app = subprocess.Popen(["Rscript", "-e", R])
try:
    time.sleep(12); asyncio.run(main())
finally:
    app.terminate()
