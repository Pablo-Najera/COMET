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
    b = until(lambda: q.locator(".cq-map-node", has=q.locator("text", has_text=t)).bounding_box()); return b["x"] + b["width"] / 2, b["y"] + b["height"] / 2
def drag(a, b): q.mouse.move(*a); q.mouse.down(); q.mouse.move(*b, steps=8); q.mouse.up(); q.wait_for_timeout(400)
# La ventana de guardar del sistema no se puede manejar aquí: se sustituye por
# una que da un archivo del navegador (mismo tipo de acceso) y apunta el nombre.
PICK = """window.__asked=[];window.showSaveFilePicker=async o=>{window.__asked.push(o.suggestedName);const d=await navigator.storage.getDirectory();return d.getFileHandle(o.suggestedName,{create:true})}"""
READ = """async n=>{const d=await navigator.storage.getDirectory();const f=await(await d.getFileHandle(n)).getFile();const b=new Uint8Array(await f.arrayBuffer());let s='';for(let i=0;i<b.length;i+=8192)s+=String.fromCharCode.apply(null,b.subarray(i,i+8192));return btoa(s)}"""
def asked(): return q.evaluate("window.__asked")
def notes(): return q.locator(".shiny-notification").all_inner_texts()
def save_as(click, name):
    import base64
    q.evaluate("document.querySelectorAll('.shiny-notification').forEach(e=>e.remove())"); n0 = len(asked()); click(); assert until(lambda: len(asked()) == n0 + 1), "no pregunta dónde guardar"
    f = asked()[-1]; assert until(lambda: any(f"Guardado: {f}" in x for x in notes()), 90), str(notes())
    p = OUT / name; p.write_bytes(base64.b64decode(q.evaluate(READ, f))); return p
def codes(): return q.locator(".cq-tree .cq-code-name").all_inner_texts()

def abrir_ejemplo():
    ok("inicio como el de COMET", q.inner_text(".cq-welcome h2") == "Bienvenido a QUALI" and q.locator(".cq-welcome-logo img").count() == 2 and q.locator(".cq-welcome .btn .cm-ico svg").count() == 3); q.screenshot(path=str(OUT / "inicio_quali.png")); q.click(".cq-welcome .btn:has-text('Ejemplo')"); q.wait_for_selector("#cq-text .cq-hl")
    ok("ejemplo", has("4 documentos · 12 códigos · 16 segmentos · 5 relaciones"), status()); ok("versión", "COMET 0.2.2" in status() and "cuali" not in status())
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
    tab("codes"); q.click("[data-code-view=map]"); ok("mapa", until(lambda: q.locator(".cq-map-node").count() == 6 and q.locator("#cq-map [data-edge]").count() == 6))
    a = node("Familia"); drag(a, (a[0] + 50, a[1] + 220)); b = node("Familia"); ok("mover", abs(b[1] - a[1] - 220) < 3, str((a, b))); q.keyboard.press("ControlOrMeta+z"); q.wait_for_timeout(500); ok("deshacer el movimiento", abs(node("Familia")[1] - a[1]) < 3)
    q.locator(".cq-map-codes label", has_text="Planificación").click(); ok("añadir al mapa", until(lambda: q.locator(".cq-map-node").count() == 7)); q.click("[data-map-mode=link]"); q.wait_for_timeout(300)
    drag(node("Planificación"), node("Cognitivas")); q.locator(".cq-type-list button", has_text="Alivia").click(); ok("relación entre códigos", until(lambda: q.locator("#cq-map [data-edge]").count() == 7))
    q.locator("#cq-map [data-edge]").first.dispatch_event("click"); ok("respaldo de la flecha", until(lambda: "«" in q.inner_text("#cq-pop")), q.inner_text("#cq-pop")[:200]); q.screenshot(path=str(OUT / "mapa.png")); esc()
    ok("imagen del mapa", save_as(lambda: q.click("text=Descargar imagen"), "mapa_descargado.png").stat().st_size > 5000)
def dividir_fusionar():
    q.click("[data-code-view=codes]"); q.locator(".cq-node", has_text="Intensidad").click(); q.click("text=Dividir…"); q.wait_for_selector("[data-split]"); q.fill("#cq-split-name", "Propia"); q.keyboard.press("Enter"); q.check("[data-split] >> nth=0"); q.check("[data-split] >> nth=1"); q.click("[data-part=Propia]"); q.click(".cq-dialog .btn-primary")
    ok("dividir", until(lambda: any(x.replace("\n", " ").strip() in ("Propia 2", "Propia2") for x in q.locator(".cq-node").all_inner_texts())), str(q.locator(".cq-node").all_inner_texts()))
    q.keyboard.press("ControlOrMeta+z"); until(lambda: q.locator(".cq-node", has_text="Propia").count() == 0)
    q.locator(".cq-node", has_text="Círculo vicioso").drag_to(q.locator(".cq-node", has_text="Fuentes de presión")); q.wait_for_timeout(600); q.locator(".cq-node", has_text="Círculo vicioso").click(); q.wait_for_timeout(300)
    ok("meter en una categoría", q.eval_on_selector("#cq-c-parent", "e=>e.options[e.selectedIndex].text").strip() == "Fuentes de presión")
def results_docx():
    q.click('summary:has-text("Exportar resultados")'); q.uncheck("[data-ex='Libro de códigos']"); p = save_as(lambda: q.click("#cq-ex-go"), "resultados.docx")
    import zipfile; x = zipfile.ZipFile(p).read("word/document.xml").decode("utf-8"); ok("no exporta lo desmarcado", "Nube de palabras" in x and "Libro de códigos" not in x)
    for f, mark in (("pdf", b"%PDF"), ("html", b"<!DOCTYPE")):
        q.click(f"input[name=cq-ex-format][value={f}]"); b = save_as(lambda: q.click("#cq-ex-go"), "resultados." + f).read_bytes(); ok("resultados en " + f, b.startswith(mark) and len(b) > 20000, str(len(b)))
    return p.stat().st_size > 20000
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
    ok("Word", results_docx())
def llevar():
    q.click('summary:has-text("Llevar a COMET")'); csv = save_as(lambda: q.click("text=Descargar CSV"), "base.csv").read_bytes().decode("utf-8-sig"); ok("CSV con tildes", "intensidad_media_n" in csv and "físicas_p" in csv and "Lucía" in csv, csv[:200]); ok("CSV con tres casos", len(csv.strip().splitlines()) == 4)
    q.click("text=Abrir como base nueva"); ok("base nueva en COMET", until(lambda: "3 casos" in pg.inner_text("#status_data")), pg.inner_text("#status_data"))
    pg.click(".cm-tab[data-view=data]"); pg.click(".cm-ribbon-action[data-action=example] >> nth=0"); until(lambda: "120 casos" in pg.inner_text("#status_data"))
    until(lambda: q.locator("#cq-key option[value=id]").count()); q.select_option("#cq-key", "id"); q.click("text=Añadir a la base abierta"); ok("unión por identificador", until(lambda: any("3 casos unidos" in x for x in q.locator(".shiny-notification").all_inner_texts())))
def copia_y_guardar():
    import base64
    ok("copia de seguridad", until(lambda: list(rec.glob("cuali-*.rds")), 10), str(rec)); n0 = len(asked()); m0 = len(pg.evaluate("window.__asked"))
    q.keyboard.press("ControlOrMeta+s"); ok("la primera vez pregunta en QUALI", until(lambda: len(asked()) == n0 + 1) and len(pg.evaluate("window.__asked")) == m0)
    ok("avisa en QUALI", until(lambda: any("Proyecto guardado" in x or "guardado" in x.lower() for x in notes())), str(notes())); f = asked()[-1]
    ok("queda ligado en COMET", until(lambda: pg.title().startswith(f[:-6])), pg.title()); ok("la copia se borra al guardar", until(lambda: not list(rec.glob("cuali-*.rds")), 10))
    size = len(q.evaluate(READ, f)); tab("memos"); q.fill("#cq-diary-new", "Decisión: fusionar dos códigos. " * 60); q.click("text=Añadir al diario"); until(lambda: q.locator("[data-memo^=diary]").count() == 1)
    q.fill("#cq-m-project-p", "Memo a medio escribir"); q.keyboard.press("ControlOrMeta+s"); ok("la segunda guarda sin preguntar", until(lambda: len(q.evaluate(READ, f)) != size) and len(asked()) == n0 + 1)
    q.wait_for_timeout(1500); b = base64.b64decode(q.evaluate(READ, f)); (OUT / "guardado.comet").write_bytes(b); ok("guarda", len(b) > 2000)
def seudonimizar():
    tab("docs"); q.click("text=Seudonimizar"); q.wait_for_selector(".cq-pseudo-table"); names = q.locator(".cq-pseudo-table strong").all_inner_texts(); ok("propuestas", names[:4] == ["Lucía", "Marcos", "Aitana", "Diego"], str(names)); q.locator(".cq-dialog .btn-primary").click(); until(lambda: "Descargar la tabla" in q.inner_text(".cq-dialog"))
    k = save_as(lambda: q.click(".cq-dialog >> text=Descargar la tabla"), "equivalencias.csv").read_bytes().decode("utf-8-sig"); ok("tabla de equivalencias", '"Lucía";"[Participante 1]"' in k, k); q.click(".cq-dialog >> text=Cerrar"); q.locator(".cq-doc >> nth=0").click(); q.wait_for_timeout(600)
    ok("ya no está el nombre", "Lucía" not in q.inner_text(".cq-app")); ok("los segmentos siguen en su sitio", q.locator("#cq-text .cq-hl").first.inner_text().startswith("no duermo igual"))
def reabrir():
    pg.set_input_files("#project_file", str(OUT / "guardado.comet")); ok("reabre lo guardado", has("6 documentos · 14 códigos · 20 segmentos · 7 relaciones"), status()); ok("con los nombres de antes", until(lambda: "Lucía" in q.inner_text("#cq-docs-side")))
    pg.set_input_files("#project_file", str(DOCS / "cuali01.comet")); ok("abre un proyecto de cuali.01", has("6 documentos · 13 códigos · 20 segmentos · 7 relaciones"), status())
def reabrir_guardado():
    pg.set_input_files("#project_file", str(OUT / "guardado.comet")); ok("vuelve a abrir", has("14 códigos · 20 segmentos"), status()); tab("memos"); ok("diario y memo guardados", q.input_value("#cq-m-project-p") == "Memo a medio escribir" and q.locator("[data-memo^=diary]").count() == 1)
    q.screenshot(path=str(OUT / "memos.png"))
def resaltar():
    tab("docs"); q.locator(".cq-doc >> nth=0").click(); q.wait_for_timeout(500); q.click("#cq-codes-panel [data-code]:has-text('Manifestaciones')"); n1 = until(lambda: q.locator("#cq-text .is-emph").count())
    ok("resalta toda la categoría", n1 >= 3 and "de 3 segmentos" in q.inner_text(".cq-emph-bar"), q.inner_text(".cq-emph-bar")); q.wait_for_timeout(1700); q.screenshot(path=str(OUT / "resaltar.png")); esc(); ok("Esc quita el resaltado", q.locator(".is-emph").count() == 0)
def etiqueta():
    b = q.locator(".cq-link-label").first.bounding_box(); box = lambda: q.locator(".cq-link-label").first.bounding_box()
    drag((b["x"] + b["width"] / 2, b["y"] + b["height"] / 2), (b["x"] + b["width"] / 2 - 130, b["y"] + b["height"] / 2 + 25)); q.wait_for_timeout(500); c = box()
    ok("mueve la etiqueta", abs(c["x"] - b["x"] + 130) < 4 and abs(c["y"] - b["y"] - 25) < 4, str((b, c))); ok("sin abrir el diálogo", q.locator(".cq-dialog").count() == 0)
    r0 = hl(0); q.set_viewport_size({"width": 1180, "height": 900}); q.wait_for_timeout(500); d = box(); r1 = hl(0); ok("sigue a los segmentos al estrechar", d["x"] > 200 and abs(d["y"] - c["y"]) < 220, str((c, d))); q.set_viewport_size({"width": 1440, "height": 900}); q.wait_for_timeout(400)
    q.locator(".cq-link-label").first.click(); q.click("text=Volver a colocar la etiqueta"); ok("vuelve a su sitio", until(lambda: abs(box()["x"] - b["x"]) < 3))
def corregir():
    seg = q.locator("#cq-text .cq-hl").first.inner_text(); n0 = status(); q.click("text=Corregir texto"); v = until(lambda: q.input_value("#cq-edit")); q.fill("#cq-edit", v.replace("Me acuesto", "Yo me acuesto", 1)); q.click("text=Guardar texto")
    ok("corrige un texto codificado", until(lambda: "Yo me acuesto" in q.locator("#cq-text").inner_text()) and q.locator("#cq-text .cq-hl").first.inner_text().startswith(seg[:15]) and status() == n0, q.locator("#cq-text .cq-hl").first.inner_text())
    q.click("text=Corregir texto"); v = until(lambda: q.input_value("#cq-edit")); q.fill("#cq-edit", v.replace("que no me va a dar tiempo, que voy a suspender", "", 1)); q.click("text=Guardar texto"); ok("avisa si borra un segmento", until(lambda: "1 segmentos" in q.inner_text(".cq-dialog"))); q.click(".cq-dialog >> text=Cancelar"); q.click(".cq-toolbar >> text=Cancelar")
    q.click("text=Datos del documento"); b = q.locator(".cq-doc-delete").bounding_box(); ok("papelera a la vista", b and b["y"] < 260, str(b)); q.screenshot(path=str(OUT / "datos.png")); q.click("text=Datos del documento")
def buscar():
    q.click("text=Buscar en los textos"); q.fill("#cq-find-term", "beca, exam*"); ok("encuentra en todos", until(lambda: q.locator("[data-find]").count() >= 7), str(q.locator("[data-find]").count())); k = q.locator("[data-find]").count(); q.locator("[data-find]").first.uncheck(); ok("se desmarca", until(lambda: f"{k - 1} marcados de {k}" in q.inner_text(".cq-dialog"))); q.screenshot(path=str(OUT / "buscar.png"))
    q.fill(".cq-dialog #cq-adder", "Exámenes y beca"); q.keyboard.press("Enter"); ok("codifica lo encontrado", until(lambda: "15 códigos" in status()), status()); esc(); q.wait_for_timeout(200)
def participantes():
    q.click("text=Participantes >> nth=0"); q.wait_for_selector(".cq-people-table"); q.click("#cq-pe-base"); q.select_option("#cq-pe-key", "id"); q.check("[data-var=sexo]"); q.check("[data-var=ansiedad_pre]"); q.click("#cq-pe-go"); ok("trae atributos de COMET", until(lambda: "ansiedad_pre" in q.inner_text(".cq-people-table thead")), q.inner_text(".cq-people-table thead"))
    q.locator("#cq-pe-0-0").fill("Segundo"); q.keyboard.press("Tab"); q.wait_for_timeout(500); ok("cambia un atributo", q.input_value("#cq-pe-0-0") == "Segundo"); q.screenshot(path=str(OUT / "participantes.png"))
    q.fill("#cq-pe-id-1", "P001"); q.keyboard.press("Tab"); ok("dos documentos de una persona", until(lambda: "Entrevista 1 (Lucía), Entrevista 2 (Marcos)" in q.inner_text(".cq-people-table"))); esc(); tab("analysis"); ok("ahora se puede contar por participantes", until(lambda: q.locator("input[name=cq-an-unit]").count() == 2)); q.keyboard.press("ControlOrMeta+z"); ok("y al deshacer, no", until(lambda: q.locator("input[name=cq-an-unit]").count() == 0))
def tipos():
    tab("codes"); ok("orden de las vistas", q.locator("[data-code-view]").all_inner_texts() == ["Códigos", "Tipos de relación", "Mapa"]); q.click("[data-code-view=types]"); q.locator(".cq-node", has_text="Provoca").click(); q.fill("#cq-t-def", "A antecede a B"); q.keyboard.press("Tab"); q.wait_for_timeout(400); ok("ficha del tipo", q.locator("#cq-t-inc, #cq-t-exc, #cq-t-exa, #cq-t-memo").count() == 4 and q.input_value("#cq-t-def") == "A antecede a B"); q.screenshot(path=str(OUT / "tipos.png"))
    q.click("text=Dividir…"); q.fill("#cq-split-name", "Agrava"); q.keyboard.press("Enter"); q.check("[data-split] >> nth=0"); q.click("[data-part=Agrava]"); q.click(".cq-dialog .btn-primary"); ok("divide un tipo", until(lambda: q.locator(".cq-node", has_text="Agrava").count() == 1))
    q.locator(".cq-node", has_text="Agrava").click(); q.select_option("#cq-t-merge", label="Provoca"); q.click(".cq-dialog .btn-primary"); ok("lo fusiona", until(lambda: q.locator(".cq-node", has_text="Agrava").count() == 0))
def seleccion_mapa():
    q.click("[data-code-view=map]"); q.wait_for_timeout(400); q.click("[data-map-mode=move]"); q.wait_for_timeout(300); r = q.locator("#cq-map").bounding_box(); a = node("Familia"); m = node("Dinero y becas"); c = node("Cognitivas")
    drag((r["x"] + 4, r["y"] + 4), (max(a[0], m[0]) + 10, max(a[1], m[1]) + 12)); ok("selecciona una zona", q.locator(".cq-map-node.is-selected").count() == 2, str(q.locator(".cq-map-node.is-selected").all_inner_texts())); q.screenshot(path=str(OUT / "mapa_seleccion.png"))
    drag(a, (a[0] + 40, a[1] + 60)); a2 = node("Familia"); m2 = node("Dinero y becas"); c2 = node("Cognitivas"); ok("se mueven juntos", abs(a2[0] - a[0] - 40) < 3 and abs(m2[0] - m[0] - 40) < 3 and abs(m2[1] - m[1] - 60) < 3 and abs(c2[0] - c[0]) < 2, str((a, a2, m, m2))); q.keyboard.press("ControlOrMeta+z"); q.wait_for_timeout(500); ok("se deshace de una vez", until(lambda: abs(node("Familia")[1] - a[1]) < 3 and abs(node("Dinero y becas")[1] - m[1]) < 3)); esc(); ok("Esc quita la selección", q.locator(".cq-map-node.is-selected").count() == 0)
def libro():
    q.click("[data-code-view=codes]"); q.set_input_files("#cq_book", str(DOCS / "cuali01.comet")); q.wait_for_selector("#cq-book-go"); same = q.locator(".cq-book-list li", has_text="ya existe").count(); q.screenshot(path=str(OUT / "libro.png")); ok("reconoce los que ya existen", same >= 12, str(same)); q.click("#cq-book-go"); ok("importa el libro", until(lambda: any("Códigos añadidos" in x for x in notes())), str(notes()))
def matriz():
    tab("matrix"); q.wait_for_selector(".cq-matrix"); b_ = q.locator(".cq-mx-n").first; k_ = int(b_.inner_text().split()[0]); b_.click(); ok("el número muestra los segmentos en la celda", until(lambda: q.locator(".cq-mx-list .cq-quote").count() == k_ and "…" != q.locator(".cq-mx-list .cq-quote p").first.inner_text())); q.screenshot(path=str(OUT / "matriz_segmentos.png")); q.locator(".cq-mx-n").first.click(); ok("y los oculta", until(lambda: q.locator(".cq-mx-list").count() == 0)); q.click("#cq-mx-0-0"); ok("segmentos de la celda", until(lambda: q.locator("#cq-mx-side .cq-quote").count() >= 3)); q.keyboard.type("Duerme mal y teme suspender."); q.keyboard.press("Tab"); q.wait_for_timeout(500); ok("resumen y paso a la siguiente", q.input_value("#cq-mx-0-0") == "Duerme mal y teme suspender." and q.evaluate("document.activeElement.id") == "cq-mx-0-1", q.evaluate("document.activeElement.id"))
    q.locator("#cq-mx-side .cq-star").first.click(); ok("marca una cita", until(lambda: q.locator("#cq-mx-side .cq-star.is-on").count() >= 1)); q.screenshot(path=str(OUT / "matriz.png"))
    tab("analysis"); q.check("[data-an=summary]"); q.check("[data-an=quotes]"); ok("matriz y citas en Análisis", until(lambda: "Duerme mal y teme suspender." in q.inner_text("#cq_results") and "P001, Entrevista 1" in q.inner_text("#cq_results")), str([x for x in q.locator("#cq_results").inner_text().splitlines() if "P00" in x or "Duerme" in x or "cita" in x][:8]))
    q.wait_for_timeout(2500); f = q.locator("#cq_results figure.res-resizable").first; f.locator(".res-resize-handle").scroll_into_view_if_needed(); q.wait_for_timeout(300); g = f.locator("img").bounding_box(); t = f.locator("figcaption").inner_text(); e = f.locator(".res-resize-handle").bounding_box(); drag((e["x"] + e["width"] / 2, e["y"] + e["height"] / 2), (e["x"] + e["width"] / 2 - 160, e["y"] - 90))
    ok("reduce una figura", until(lambda: q.locator("#cq_results figure.res-resizable").first.locator("img").bounding_box()["width"] < g["width"] - 100), t)
    ok("opciones de palabras en su sitio", q.evaluate("(()=>{const a=document.querySelector('[data-an=words]').closest('.cq-an-item').nextElementSibling;return a&&a.id==='cq-word-options'})()"))
def exportar_documentos():
    import zipfile
    tab("docs"); q.click("text=Exportar documentos codificados"); q.check("#cq-dx-memos"); q.locator("input[name=cq-dx-where]").nth(1).check(); p = save_as(lambda: q.click("#cq-dx-go"), "documentos_comentarios.docx"); z = zipfile.ZipFile(p); ok("Word con comentarios", "word/comments.xml" in z.namelist())
    for f in ("docx", "pdf", "html"):
        q.click("text=Exportar documentos codificados"); q.click(f"input[name=cq-dx-format][value={f}]"); ok("documentos en " + f, save_as(lambda: q.click("#cq-dx-go"), "documentos_" + f + "." + f).stat().st_size > 6000)
def moverse():
    q.click(".cq-appbar button[data-cm-manual]" if q.locator(".cq-appbar").count() else "button[data-cm-manual]"); ok("manual de QUALI", until(lambda: "QUALI es el módulo" in q.inner_text(".cm-manual-page")) and q.locator(".cm-manual-link").count() == 11); q.screenshot(path=str(OUT / "manual.png")); q.click("[data-win=close]")
    ok("botón de COMET", q.locator("#cq-to-comet img").count() == 1); q.click("#cq-to-comet"); q.wait_for_timeout(500); ok("no abre otra ventana", len(cx.pages) == 2, str(len(cx.pages)))
    ok("QUALI resaltado en COMET", pg.evaluate("document.body.classList.contains('has-quali')")); pg.click(".cm-tab[data-view=analyses]"); pg.click(".cm-soon"); pg.wait_for_timeout(400); ok("Próximamente", pg.locator("[data-soon]").all_inner_texts() == ["Modelos mixtos", "Agrupación", "Clasificación", "TRI", "MDC", "Caso único (N = 1)", "Modelos de estado-espacio", "Meta-análisis"]); pg.screenshot(path=str(OUT / "cinta.png")); pg.keyboard.press("Escape")
def barra():
    mac = sys.platform == "darwin"; k = ("⌘Z", "⇧⌘Z", "⌘S") if mac else ("Ctrl + Z", "Ctrl + Y", "Ctrl + S")
    def tips(x): return [b_.get_attribute("title") for b_ in x.locator("#header_actions button").all() if b_.is_visible()]
    com = [f"Deshacer ({k[0]})", f"Rehacer ({k[1]})", f"Guardar proyecto ({k[2]})"]
    ok("botones de COMET", tips(pg) == ["Ir a la ventana de QUALI"] + com + ["Manual de COMET", "Preferencias"], str(tips(pg))); ok("botones de QUALI", tips(q) == ["Ir a la ventana de COMET"] + com + ["Manual de QUALI", "Preferencias"], str(tips(q)))
    pg.click("#cm-to-quali"); pg.wait_for_timeout(500); ok("ir a QUALI no abre otra ventana", len(cx.pages) == 2)
    m = "Meta" if mac else "Control"; pg.click(".cm-tab[data-view=analyses]"); pg.click(".cm-new-analysis[data-analysis=descriptives]"); pg.wait_for_selector(".cm-stack-item"); pg.wait_for_timeout(1500); n0 = pg.locator(".cm-stack-item").count()
    pg.keyboard.press(m + "+z"); ok("deshacer en COMET con el teclado", until(lambda: pg.locator(".cm-stack-item").count() == n0 - 1)); pg.keyboard.press(m + ("+Shift+z" if mac else "+y")); ok("rehacer con el teclado", until(lambda: pg.locator(".cm-stack-item").count() == n0)); pg.wait_for_timeout(800)
    pg.click("[data-cm-do=undo]"); ok("deshacer con el botón", until(lambda: pg.locator(".cm-stack-item").count() == n0 - 1)); pg.screenshot(path=str(OUT / "barra_comet.png")); q.screenshot(path=str(OUT / "barra_quali.png"))
    q.click("[data-cm-drawer-tab]"); q.wait_for_timeout(900); q.screenshot(path=str(OUT / "preferencias_quali.png")); q.click("input[name=set_decimal][value=',']"); ok("preferencias de QUALI en COMET", until(lambda: pg.evaluate("JSON.parse(localStorage['comet.settings']).decimal") == ",")); q.click("input[name=set_decimal][value='.']"); q.wait_for_timeout(1000); q.keyboard.press("Escape"); q.wait_for_timeout(600)
def cerrar_quali():
    global q
    q.close(); pg.wait_for_timeout(6500); ok("sin QUALI, sin botón para ir", not pg.locator("#cm-to-quali").is_visible()); ok("al cerrar QUALI, COMET sigue", pg.locator(".cm-ribbon").count() > 0 and p.poll() is None)
    with cx.expect_page() as pi: pg.click(".cm-module[data-module=quali]")
    q = pi.value; q.set_viewport_size({"width": 1440, "height": 900}); q.wait_for_selector(".cq-doc"); ok("se vuelve a abrir con todo", has("6 documentos"), status())
def idioma_tema():
    pg.click("[data-cm-drawer-tab=options]"); pg.wait_for_timeout(700); pg.click("input[name=set_ui_theme][value=dark]"); pg.click("input[name=set_lang][value=en]"); ok("en inglés", until(lambda: "documents" in status())); tab("docs"); q.screenshot(path=str(OUT / "oscuro_ingles.png")); ok("tema oscuro", q.evaluate("document.documentElement.getAttribute('data-bs-theme')") == "dark"); pg.keyboard.press("Escape")
def comet_normal():
    pg.click(".cm-tab[data-view=analyses]"); pg.click(".cm-new-analysis[data-analysis=descriptives]"); ok("descriptivos en COMET", until(lambda: pg.locator(".cm-result").count() >= 1)); pg.screenshot(path=str(OUT / "comet.png"))
def recuperar():
    global q, p
    tab("docs"); q.click("text=Paste text"); q.fill(".cq-dialog input", "Nuevo"); q.fill(".cq-dialog textarea", "Texto sin guardar"); q.click(".cq-dialog .btn-primary"); has("7 documents"); time.sleep(3); until(lambda: list(rec.glob("cuali-*.rds")), 10)
    # En Windows, Rscript lanza otro proceso: se cierra el árbol entero.
    if sys.platform == "win32": subprocess.run(["taskkill", "/F", "/T", "/PID", str(p.pid)], capture_output=True)
    p.kill(); p.wait(); time.sleep(2)
    if sys.platform == "win32": pass
    elif sys.platform != "win32": subprocess.run(["pkill", "-f", f"run_desktop.port={PORT}"], capture_output=True)
    time.sleep(2); p = start(); pg2 = cx.new_page(); pg2.goto(URL); pg2.wait_for_selector("#quali_recover", timeout=30000); pg2.click("#quali_recover"); pg2.wait_for_timeout(1000); pg2.click(".cm-tab[data-view=analyses]")
    with cx.expect_page() as pi: pg2.click(".cm-module[data-module=quali]")
    q = pi.value; q.wait_for_selector(".cq-doc"); ok("recupera el trabajo tras un cierre brusco", until(lambda: status().startswith("7 doc")), status())
    pg2.close(run_before_unload=False); ok("al cerrar COMET se cierra la ventana cualitativa", until(lambda: q.is_closed()))
    end = time.time() + 25
    while time.time() < end and p.poll() is None: time.sleep(1)
    ok("y R termina", p.poll() is not None)

ALIN = """()=>{const v=[...document.querySelectorAll('#cm-work-view .cm-ribbon-analysis .cm-rbtn')].map(b=>{const r=document.createRange(),s=b.querySelector(':scope > span:not(.cm-ico)');r.setStart(s.firstChild,0);r.setEnd(s.firstChild,1);return [b.querySelector('.cm-ico svg').getBoundingClientRect().top.toFixed(1),r.getBoundingClientRect().top.toFixed(1)].join('/')});return [...new Set(v)]}"""
def cinta():
    pg.wait_for_selector(".cm-module"); pg.wait_for_timeout(500); a = pg.evaluate(ALIN); ok("iconos y nombres alineados", len(a) == 1, str(a))
    names = [x.strip() for x in pg.locator(".cm-ribbon-analysis .cm-rbtn").all_inner_texts()]; ok("orden de la cinta", names[-3:] == ["Próximamente", "¿Qué análisis hago?", "QUALI"], str(names))
    st = pg.evaluate("(()=>{const s=getComputedStyle(document.querySelector('.cm-module'));return [s.borderTopColor,s.borderTopStyle,s.backgroundColor]})()"); ok("borde azul pizarra", st[0] == "rgb(47, 61, 76)" and st[1] == "solid", str(st))
def abrir_solo():
    """Al abrir un proyecto con QUALI se abre su ventana; sin QUALI, no."""
    d = pathlib.Path(__file__).parent / "archivos"; c = b.new_context(viewport={"width": 1440, "height": 900}, locale="es-ES"); c.on("weberror", lambda e: errs.append(str(e.error)))
    k = c.new_page(); k.goto(URL); k.wait_for_selector(".cm-tab"); k.wait_for_timeout(2500)
    if k.locator("#quali_discard").count(): k.click("#quali_discard"); k.wait_for_timeout(500)
    ok("sin usar QUALI, botón sin resaltar", not k.evaluate("document.body.classList.contains('has-quali')"))
    k.set_input_files("#project_file", str(d / "sinquali.comet")); k.wait_for_timeout(4000); ok("proyecto sin QUALI: una ventana", len(c.pages) == 1)
    for f in ("conquali.comet", "cuali01.comet"):
        k.set_input_files("#project_file", str(d / f)); k.wait_for_timeout(1500)
        if k.locator("#confirm_open_project").count(): k.click("#confirm_open_project")
        ok("se abre QUALI con " + f, until(lambda: len(c.pages) == 2, 20)); w = c.pages[-1]; w.wait_for_selector(".cq-doc", timeout=20000); ok("con su contenido: " + f, w.locator(".cq-doc").count() > 0, w.inner_text("#cq-status")); ok("botón en amarillo", k.evaluate("document.body.classList.contains('has-quali')")); w.close(); k.wait_for_timeout(800)
    ok("sigue en amarillo al cerrar QUALI", k.evaluate("document.body.classList.contains('has-quali')")); c.close()

p = start()
try:
    with sync_playwright() as pw:
        b = pw.chromium.launch(channel="chrome", args=["--no-sandbox"]); print("Chrome", b.version, sys.platform)
        cx = b.new_context(viewport={"width": 1440, "height": 900}, locale="es-ES", accept_downloads=True); errs = []; cx.add_init_script(PICK)
        cx.on("weberror", lambda e: errs.append(str(e.error)))
        pg = cx.new_page(); pg.goto(URL); pg.wait_for_selector(".cm-tab"); pg.wait_for_timeout(2500)
        if pg.locator("#quali_discard").count(): pg.click("#quali_discard"); pg.wait_for_timeout(500)
        pg.click(".cm-tab[data-view=analyses]")
        step(cinta)
        with cx.expect_page() as pi: pg.click(".cm-module[data-module=quali]")
        q = pi.value; q.set_viewport_size({"width": 1440, "height": 900}); q.wait_for_selector(".cq-welcome")
        for f in (abrir_ejemplo, codificar, deshacer, relacionar, importar, filtrar, mapa, dividir_fusionar, analizar, llevar, copia_y_guardar, seudonimizar, reabrir, reabrir_guardado, resaltar, etiqueta, corregir, buscar, participantes, tipos, seleccion_mapa, libro, matriz, exportar_documentos, moverse, barra, cerrar_quali, comet_normal, idioma_tema): step(f)
        ok("sin errores de JavaScript", not errs, str(errs[:3]))
        step(recuperar); p = start(); step(abrir_solo); ok("sin errores de JavaScript al abrir proyectos", not errs, str(errs[:3]))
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
