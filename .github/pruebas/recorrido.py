"""Recorrido por la ventana cualitativa en un Chrome real, con COMET instalado y
arrancado como programa de escritorio (run_desktop). Cada paso comprueba su
resultado; al final, la lista de fallos."""
import os, pathlib, subprocess, sys, tempfile, time, traceback, urllib.request
from playwright.sync_api import sync_playwright
sys.stdout.reconfigure(encoding="utf-8")
HERE = pathlib.Path(__file__).parent; DOCS = HERE / "archivos"
OUT = pathlib.Path(os.environ.get("OUT", "capturas")); OUT.mkdir(exist_ok=True)
PORT = 7799; URL = f"http://127.0.0.1:{PORT}"
home = tempfile.mkdtemp(); env = dict(os.environ)
if sys.platform == "win32": env["LOCALAPPDATA"] = home
elif sys.platform != "darwin": env["R_USER_DATA_DIR"] = home
rec = (pathlib.Path(home) / "COMET" / "recuperar" if sys.platform == "win32" else
       pathlib.Path.home() / "Library/Application Support/COMET/recuperar" if sys.platform == "darwin" else pathlib.Path(home) / "R/comet/COMET/recuperar")
log = open(OUT / "r.log", "w", encoding="utf-8")
def start():
    p = subprocess.Popen([os.environ.get("RSCRIPT", "Rscript"), "--vanilla", "-e", f"comet::run_desktop(port={PORT}, open_window=FALSE)"], env=env, stdout=log, stderr=subprocess.STDOUT)
    for _ in range(120):
        try: urllib.request.urlopen(URL, timeout=2); return p
        except Exception: time.sleep(1)
    raise RuntimeError("COMET no arranca")
fails = []; n = 0
def ok(name, cond, extra=""):
    global n; n += 1
    print(("  bien   " if cond else "  FALLO  ") + name, "" if cond else extra, flush=True)
    if not cond: fails.append(f"{name} {extra}")
def until(f, t=15):
    end = time.time() + t; v = None
    while time.time() < end:
        try:
            v = f()
            if v: return v
        except Exception: pass
        try: (pg if q.is_closed() else q).wait_for_timeout(150)
        except Exception: time.sleep(.15)
    return v
def status(): return q.inner_text("#cq-status")
def has(x): return until(lambda: x in status())
def step(f):
    print("==", f.__name__, flush=True)
    try: f()
    except Exception as e:
        ok(f.__name__, False, traceback.format_exc(limit=-2)[-700:])
        try: q.screenshot(path=str(OUT / f"fallo_{f.__name__}.png"))
        except Exception: pass
        try: q.keyboard.press("Escape"); q.keyboard.press("Escape")
        except Exception: pass
def tab(t): q.click(f"[data-cq-tab={t}]"); q.wait_for_timeout(300)
def esc(): q.keyboard.press("Escape"); q.wait_for_timeout(250)
def select(text):
    r = q.evaluate("""f=>{for(const e of document.querySelectorAll('#cq-text [data-s]')){const i=e.textContent.indexOf(f);if(i>=0){const r=document.createRange();r.setStart(e.firstChild,i);r.setEnd(e.firstChild,i+f.length);e.scrollIntoView({block:'center'});const c=r.getClientRects(),a=c[0],b=c[c.length-1];return [a.left+1,a.top+a.height/2,b.right-1,b.top+b.height/2]}}return null}""", text)
    assert r, "no está: " + text
    q.mouse.move(r[0], r[1]); q.mouse.down(); q.mouse.move(r[2], r[3], steps=6); q.mouse.up(); q.wait_for_selector("#cq-pop:not([hidden])")
def hl(i):
    r = q.evaluate("i=>{const e=document.querySelectorAll('#cq-text .cq-hl')[i];const c=e.getClientRects()[0];return [c.left+15,c.top+c.height/2]}", i); return r
def node(t):
    b = q.locator(".cq-map-node", has=q.locator("text", has_text=t)).bounding_box(); return b["x"] + b["width"] / 2, b["y"] + b["height"] / 2
def drag(a, b): q.mouse.move(*a); q.mouse.down(); q.mouse.move(*b, steps=8); q.mouse.up(); q.wait_for_timeout(400)
def save_as(click, name):
    with q.expect_download(timeout=60000) as d: click()
    p = OUT / name; d.value.save_as(p); return p

def abrir_ejemplo():
    q.click("text=Abrir el ejemplo"); q.wait_for_selector("#cq-text .cq-hl")
    ok("ejemplo", has("4 documentos · 12 códigos · 16 segmentos · 5 relaciones"), status()); ok("versión", "cuali.03" in status())
def codificar():
    q.click(".cq-doc >> nth=3"); until(lambda: "Diego" in q.inner_text("#cq-text"))
    select("duermo cuatro o cinco horas"); q.keyboard.press("1"); ok("código con la tecla 1", has("17 segmentos"), status())
    ok("pasa a En codificación", until(lambda: q.eval_on_selector(".cq-status-select", "e=>e.value") == "coding"))
    q.click(".cq-levels button >> nth=2"); ok("nivel", until(lambda: q.eval_on_selector(".cq-applied select", "e=>e.value") == "3"))
    q.fill("#cq-s-memo", "Duerme poco: ñ, á, ü"); esc(); ok("memo", until(lambda: q.locator(".cq-mark").count() == 1))
    select("Es un círculo"); q.keyboard.type("Círculo vicioso"); q.wait_for_timeout(200); q.keyboard.press("Enter"); ok("código nuevo con tildes", has("13 códigos · 18 segmentos"), status()); esc()
    select("Voy justo, pero voy"); q.click("text=En vivo"); ok("en vivo", has("14 códigos · 19 segmentos"), status()); esc()
def deshacer():
    for _ in range(2): q.keyboard.press("ControlOrMeta+z"); q.wait_for_timeout(500)
    ok("deshacer", has("12 códigos · 17 segmentos") or has("13 códigos · 18 segmentos"), status())
    for _ in range(2): q.keyboard.press("ControlOrMeta+y" if sys.platform != "darwin" else "Meta+Shift+z"); q.wait_for_timeout(500)
    ok("rehacer", has("14 códigos · 19 segmentos"), status())
def relacionar():
    q.click("[data-mode=link]"); q.wait_for_timeout(300); drag(hl(0), hl(q.locator("#cq-text .cq-hl").count() - 1)); q.wait_for_selector(".cq-dialog")
    ok("pregunta el código", q.locator("[data-end]").count() == 1); q.locator(".cq-type-list button", has_text="Provoca").click(); ok("relación arrastrando", has("6 relaciones"), status())
    q.mouse.click(*hl(0)); q.wait_for_selector(".cq-banner"); q.click(".cq-doc >> nth=0"); until(lambda: "Lucía" in q.inner_text("#cq-text")); q.wait_for_timeout(300)
    q.mouse.click(*hl(0)); q.wait_for_selector(".cq-dialog"); q.fill(".cq-type-new input", "Se parece a"); q.click(".cq-type-new .btn-primary"); ok("relación entre documentos", has("7 relaciones"), status()); q.click("[data-mode=code]")
def importar():
    q.set_input_files("#cq_files", [str(DOCS / x) for x in ("diario.docx", "entrevista.pdf", "escaneado.pdf")]); ok("importa Word y PDF", has("6 documentos"), status())
    ok("avisa del escaneado", until(lambda: any("parece escaneado" in x for x in q.locator(".shiny-notification").all_inner_texts())))
    q.locator(".cq-doc", has_text="diario").click(); until(lambda: "jueves" in q.inner_text("#cq-text")); ok("texto de Word", "¿Qué tal la semana?" in q.inner_text("#cq-text"))
    select("fatal en clase"); q.keyboard.press("2"); ok("segmento tras un emoji", until(lambda: "fatal en clase" in q.locator(".cq-hl").all_inner_texts())); esc()
    q.locator(".cq-doc", has_text="entrevista").last.click(); until(lambda: "Pregunta número 11" in q.inner_text("#cq-text")); ok("párrafos del PDF", q.locator("#cq-text p[data-n]").count() == 33, str(q.locator("#cq-text p[data-n]").count()))
    q.screenshot(path=str(OUT / "documentos.png"))
def filtrar():
    q.click("#cq-filters"); q.select_option("[data-filter-add=cq-f]", "Edad"); q.fill("#cq-f-min-0", "20"); q.keyboard.press("Enter"); ok("filtro numérico", until(lambda: q.locator(".cq-doc").count() == 3), str(q.locator(".cq-doc").count()))
    q.select_option("#cq-group", "Curso"); ok("agrupar", until(lambda: q.locator(".cq-group").count() == 2)); q.select_option("#cq-group", ""); q.click(".cq-filter-count .btn"); ok("quitar filtros", until(lambda: q.locator(".cq-doc").count() == 6)); q.click("#cq-filters")
def mapa():
    tab("codes"); q.click("[data-code-view=map]"); ok("mapa", until(lambda: q.locator(".cq-map-node").count() == 6 and q.locator("[data-edge]").count() == 6))
    a = node("Familia"); drag(a, (a[0] + 50, a[1] + 220)); b = node("Familia"); ok("mover", abs(b[1] - a[1] - 220) < 3, str((a, b))); q.keyboard.press("ControlOrMeta+z"); q.wait_for_timeout(500); ok("deshacer el movimiento", abs(node("Familia")[1] - a[1]) < 3)
    q.locator(".cq-map-codes label", has_text="Planificación").click(); ok("añadir al mapa", until(lambda: q.locator(".cq-map-node").count() == 7)); q.click("[data-map-mode=link]"); q.wait_for_timeout(300)
    drag(node("Planificación"), node("Cognitivas")); q.locator(".cq-type-list button", has_text="Alivia").click(); ok("relación entre códigos", until(lambda: q.locator("[data-edge]").count() == 7))
    q.locator("[data-edge]").first.dispatch_event("click"); ok("respaldo de la flecha", until(lambda: "«" in q.inner_text("#cq-pop")), q.inner_text("#cq-pop")[:200]); q.screenshot(path=str(OUT / "mapa.png")); esc()
    ok("imagen del mapa", save_as(lambda: q.click("text=Descargar imagen"), "mapa_descargado.png").stat().st_size > 5000)
def dividir_fusionar():
    q.click("[data-code-view=codes]"); q.locator(".cq-node", has_text="Intensidad").click(); q.click("text=Dividir…"); q.wait_for_selector("[data-split]"); q.fill("#cq-split-name", "Propia"); q.keyboard.press("Enter"); q.check("[data-split] >> nth=0"); q.check("[data-split] >> nth=1"); q.click("[data-part=Propia]"); q.click(".cq-dialog .btn-primary")
    ok("dividir", until(lambda: any(x.replace("\n", " ").strip() in ("Propia 2", "Propia2") for x in q.locator(".cq-node").all_inner_texts())), str(q.locator(".cq-node").all_inner_texts()))
    q.keyboard.press("ControlOrMeta+z"); until(lambda: q.locator(".cq-node", has_text="Propia").count() == 0)
    q.locator(".cq-node", has_text="Círculo vicioso").drag_to(q.locator(".cq-node", has_text="Fuentes de presión")); q.wait_for_timeout(600); q.locator(".cq-node", has_text="Círculo vicioso").click(); q.wait_for_timeout(300)
    ok("meter en una categoría", q.eval_on_selector("#cq-c-parent", "e=>e.options[e.selectedIndex].text").strip() == "Fuentes de presión")
def analizar():
    tab("analysis"); until(lambda: q.locator("#cq_results table").count() > 1); ok("por defecto, los codificados", "3 de 6" in q.inner_text("#cq-an-total"), q.inner_text("#cq-an-total"))
    for k in ("cross", "cooc", "map", "relations", "line", "codebook"): q.check(f"[data-an={k}]"); q.wait_for_timeout(60)
    q.select_option("#cq-cross_rows", label="Códigos de «Manifestaciones»"); q.select_option("#cq-cross_cols", label="Niveles de «Intensidad»"); q.select_option("#cq-cross_by", "segment")
    q.click('summary:has-text("Palabras")')
    for k in ("words", "cloud", "kwic"): q.check(f"[data-an={k}]"); q.wait_for_timeout(60)
    q.fill("#cq-an-term", "exam*")
    want = ["Frecuencia de los códigos", "Niveles de los códigos con escala", "Manifestaciones por Intensidad", "Mapa de coocurrencias", "Mapa de códigos", "Relaciones entre segmentos, según sus códigos", "Línea de los documentos", "Palabras más frecuentes", "Nube de palabras", "«exam*» en contexto", "Libro de códigos"]
    caps = lambda: q.locator("#cq_results figcaption").all_inner_texts()
    ok("todos los resultados", until(lambda: all(x in caps() for x in want), 40), str([x for x in want if x not in caps()])); ok("sin errores en los resultados", q.locator("#cq_results .res-error").count() == 0)
    t = q.locator("#cq_results figure", has=q.locator("figcaption", has_text="Manifestaciones por Intensidad")).inner_text(); ok("valores de la tabla cruzada", "2 (66.7 %)" in t.replace("\u00a0", " ") and "1 (25.0 %)" in t.replace("\u00a0", " "), t)
    ok("figuras con contenido", all(q.eval_on_selector_all("#cq_results img", "l=>l.map(e=>e.complete&&e.naturalWidth>100)"))); q.screenshot(path=str(OUT / "analisis.png"))
    figs = q.locator("#cq_results figure.res-figure")
    for i in range(figs.count()): figs.nth(i).screenshot(path=str(OUT / f"figura_{i + 1}.png"))
    ok("Word", save_as(lambda: q.click("text=Exportar a Word"), "resultados.docx").stat().st_size > 20000)
def llevar():
    q.click('summary:has-text("Llevar a COMET")'); csv = save_as(lambda: q.click("text=Descargar CSV"), "base.csv").read_bytes().decode("utf-8-sig"); ok("CSV con tildes", "intensidad_media_n" in csv and "físicas_p" in csv and "Lucía" in csv, csv[:200]); ok("CSV con tres casos", len(csv.strip().splitlines()) == 4)
    q.click("text=Abrir como base nueva"); ok("base nueva en COMET", until(lambda: "3 casos" in pg.inner_text("#status_data")), pg.inner_text("#status_data"))
    pg.click(".cm-tab[data-view=data]"); pg.click(".cm-ribbon-action[data-action=example] >> nth=0"); until(lambda: "120 casos" in pg.inner_text("#status_data"))
    q.locator("#cq-an-side label", has_text="Participante").first.click(); q.wait_for_timeout(500); until(lambda: q.locator("#cq-key option[value=id]").count()); q.select_option("#cq-key", "id"); q.click("text=Añadir a la base abierta"); ok("unión por identificador", until(lambda: any("3 casos unidos" in x for x in q.locator(".shiny-notification").all_inner_texts())))
def copia_y_guardar():
    ok("copia de seguridad", until(lambda: list(rec.glob("cuali-*.rds")), 10), str(rec)); r = pg.context.request.get(URL + "/" + pg.get_attribute("#save_project", "href")); (OUT / "guardado.comet").write_bytes(r.body()); ok("guarda", len(r.body()) > 2000); ok("la copia se borra al guardar", until(lambda: not list(rec.glob("cuali-*.rds")), 10))
def seudonimizar():
    tab("docs"); q.click("text=Seudonimizar"); q.wait_for_selector(".cq-pseudo-table"); names = q.locator(".cq-pseudo-table strong").all_inner_texts(); ok("propuestas", names[:4] == ["Lucía", "Marcos", "Aitana", "Diego"], str(names)); q.locator(".cq-dialog .btn-primary").click(); until(lambda: "Descargar la tabla" in q.inner_text(".cq-dialog"))
    k = save_as(lambda: q.click("text=Descargar la tabla"), "equivalencias.csv").read_bytes().decode("utf-8-sig"); ok("tabla de equivalencias", '"Lucía";"[Participante 1]"' in k, k); q.click(".cq-dialog >> text=Cerrar"); q.locator(".cq-doc >> nth=0").click(); q.wait_for_timeout(600)
    ok("ya no está el nombre", "Lucía" not in q.inner_text(".cq-app")); ok("los segmentos siguen en su sitio", q.locator("#cq-text .cq-hl").first.inner_text().startswith("no duermo igual"))
def reabrir():
    pg.set_input_files("#project_file", str(OUT / "guardado.comet")); ok("reabre lo guardado", has("6 documentos · 14 códigos · 20 segmentos · 7 relaciones"), status()); ok("con los nombres de antes", until(lambda: "Lucía" in q.inner_text("#cq-docs-side")))
    pg.set_input_files("#project_file", str(DOCS / "cuali01.comet")); ok("abre un proyecto de cuali.01", has("6 documentos · 13 códigos · 20 segmentos · 7 relaciones"), status())
def idioma_tema():
    pg.click("[data-cm-drawer-tab=options]"); pg.wait_for_timeout(700); pg.click("input[name=set_ui_theme][value=dark]"); pg.click("input[name=set_lang][value=en]"); ok("en inglés", until(lambda: "documents" in status())); tab("docs"); q.screenshot(path=str(OUT / "oscuro_ingles.png")); ok("tema oscuro", q.evaluate("document.documentElement.getAttribute('data-bs-theme')") == "dark"); pg.keyboard.press("Escape")
def comet_normal():
    pg.click(".cm-tab[data-view=analyses]"); pg.click(".cm-new-analysis[data-analysis=descriptives]"); ok("descriptivos en COMET", until(lambda: pg.locator(".cm-result").count() >= 1)); pg.screenshot(path=str(OUT / "comet.png"))
def recuperar():
    global q, p
    tab("docs"); q.click("text=Paste text"); q.fill(".cq-dialog input", "Nuevo"); q.fill(".cq-dialog textarea", "Texto sin guardar"); q.click(".cq-dialog .btn-primary"); has("7 documents"); until(lambda: list(rec.glob("cuali-*.rds")), 10)
    # En Windows, Rscript lanza otro proceso: se cierra el árbol entero.
    if sys.platform == "win32": subprocess.run(["taskkill", "/F", "/T", "/PID", str(p.pid)], capture_output=True)
    p.kill(); p.wait(); time.sleep(2)
    if sys.platform == "win32": pass
    elif sys.platform != "win32": subprocess.run(["pkill", "-f", f"run_desktop.port={PORT}"], capture_output=True)
    time.sleep(2); p = start(); pg2 = cx.new_page(); pg2.goto(URL); pg2.wait_for_selector("#quali_recover", timeout=30000); pg2.click("#quali_recover"); pg2.wait_for_timeout(1000); pg2.click(".cm-tab[data-view=analyses]")
    with cx.expect_page() as pi: pg2.click(".cm-new-analysis[data-analysis=qualitative]")
    q = pi.value; q.wait_for_selector(".cq-doc"); ok("recupera el trabajo tras un cierre brusco", until(lambda: status().startswith("7 doc")), status())
    pg2.close(run_before_unload=False); ok("al cerrar COMET se cierra la ventana cualitativa", until(lambda: q.is_closed()))
    end = time.time() + 25
    while time.time() < end and p.poll() is None: time.sleep(1)
    ok("y R termina", p.poll() is not None)

p = start()
try:
    with sync_playwright() as pw:
        b = pw.chromium.launch(channel="chrome", args=["--no-sandbox"]); print("Chrome", b.version, sys.platform)
        cx = b.new_context(viewport={"width": 1440, "height": 900}, locale="es-ES", accept_downloads=True); errs = []
        cx.on("weberror", lambda e: errs.append(str(e.error)))
        pg = cx.new_page(); pg.goto(URL); pg.wait_for_selector(".cm-tab"); pg.wait_for_timeout(2500)
        if pg.locator("#quali_discard").count(): pg.click("#quali_discard"); pg.wait_for_timeout(500)
        pg.click(".cm-tab[data-view=analyses]")
        with cx.expect_page() as pi: pg.click(".cm-new-analysis[data-analysis=qualitative]")
        q = pi.value; q.set_viewport_size({"width": 1440, "height": 900}); q.wait_for_selector(".cq-empty")
        for f in (abrir_ejemplo, codificar, deshacer, relacionar, importar, filtrar, mapa, dividir_fusionar, analizar, llevar, copia_y_guardar, seudonimizar, reabrir, comet_normal, idioma_tema): step(f)
        ok("sin errores de JavaScript", not errs, str(errs[:3]))
        step(recuperar)
finally:
    try: p.kill()
    except Exception: pass
    log.close()
r = (OUT / "r.log").read_text(encoding="utf-8", errors="replace"); bad = [x for x in r.splitlines() if x.startswith(("Error", "Warning: Error"))]; ok("sin errores en la consola de R", not bad, str(bad[:5]))
print(f"\n{n - len(fails)} de {n} comprobaciones bien"); [print(" -", x) for x in fails]
# Capturas en el registro (JPEG en base64), para poder verlas sin descargar nada.
if os.environ.get("VER"):
    from PIL import Image
    import base64, io
    for f in sorted(OUT.glob("*.png")):
        if f.stem.startswith("figura") and f.stem not in ("figura_1", "figura_2", "figura_3"): continue
        im = Image.open(f).convert("RGB"); im.thumbnail((1100, 1100)); b_ = io.BytesIO(); im.save(b_, "JPEG", quality=55)
        t = base64.b64encode(b_.getvalue()).decode(); [print(f"@@{f.stem}@{t[i:i + 4000]}") for i in range(0, len(t), 4000)]
sys.exit(1 if fails else 0)
