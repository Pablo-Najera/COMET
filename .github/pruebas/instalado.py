"""COMET instalado: el lanzador de verdad abre COMET, solo y con un proyecto que tiene QUALI."""
import os, pathlib, subprocess, sys, time, urllib.request
from playwright.sync_api import sync_playwright
sys.stdout.reconfigure(encoding="utf-8")
win = sys.platform == "win32"
data = pathlib.Path(os.environ["LOCALAPPDATA"]) / "COMET" if win else pathlib.Path.home() / "Library/Application Support/COMET"
if win: subprocess.Popen(["wscript.exe", str(pathlib.Path(os.environ["LOCALAPPDATA"]) / "Programs/COMET/COMET.vbs")])
else: subprocess.Popen(["open", "/Applications/COMET.app"])
def espera():
    end = time.time() + 120
    while time.time() < end:
        time.sleep(1)
        try: port = int((data / "instancia.txt").read_text(errors="replace").split("\t")[0])
        except Exception: continue
        for k in range(5):
            try: urllib.request.urlopen(f"http://127.0.0.1:{port + k}/comet-www/favicon-32.png", timeout=2); return f"http://127.0.0.1:{port + k}"
            except Exception: pass
def ventanas():
    """Títulos de las ventanas de COMET que se ven en la pantalla."""
    if win:
        import ctypes
        from ctypes import wintypes
        u = ctypes.windll.user32; out = []
        @ctypes.WINFUNCTYPE(wintypes.BOOL, wintypes.HWND, wintypes.LPARAM)
        def f(h, _):
            if u.IsWindowVisible(h):
                b = ctypes.create_unicode_buffer(300); u.GetWindowTextW(h, b, 300)
                if b.value: out.append(b.value)
            return True
        u.EnumWindows(f, 0); return out
    # macOS no deja leer los títulos sin permiso: se cuentan las ventanas del navegador.
    import Quartz
    w = Quartz.CGWindowListCopyWindowInfo(Quartz.kCGWindowListOptionOnScreenOnly | Quartz.kCGWindowListExcludeDesktopElements, Quartz.kCGNullWindowID)
    return [str(x.get("kCGWindowName") or "ventana") for x in w if x.get("kCGWindowLayer") == 0 and "Chrome" in str(x.get("kCGWindowOwnerName")) and x["kCGWindowBounds"]["Height"] > 300]
def cerrar():
    if win:
        for x in ("msedge.exe", "chrome.exe", "Rscript.exe", "Rterm.exe", "comet-ventana.exe"): subprocess.run(["taskkill", "/F", "/T", "/IM", x], capture_output=True)
    else: subprocess.run(["pkill", "-f", "launch.R"]); subprocess.run(["pkill", "-f", "COMET/ventana"])
    time.sleep(5); (data / "instancia.txt").unlink(missing_ok=True)
url = espera(); print("abre con su lanzador:", url); assert url
with sync_playwright() as pw:
    b = pw.chromium.launch(channel="chrome"); pg = b.new_page(viewport={"width": 1440, "height": 900}); pg.goto(url); pg.wait_for_selector(".cm-status-version"); v = pg.inner_text(".cm-status-version"); print("versión:", v); assert "0.2.1" in v and "cuali" not in v
    pg.click(".cm-ribbon-action[data-action=example] >> nth=0"); t0 = time.time(); pg.wait_for_function("document.querySelector('#status_data').innerText.includes('120 casos')", timeout=30000); print("ejemplo cargado en", round(time.time() - t0, 1), "s")
    pg.click(".cm-tab[data-view=analyses]"); pg.wait_for_timeout(800); n = pg.locator(".cm-module[data-module=quali]").count(); print("botón QUALI:", n); assert n == 1
    pg.click("text=SEM >> nth=0"); pg.wait_for_selector(".cm-result"); pg.click(".cm-new-analysis[data-analysis=descriptives]"); pg.wait_for_timeout(3000); print("análisis abiertos:", pg.locator(".cm-result").count()); assert pg.locator(".cm-result").count() == 2
    b.close()
print("LANZADOR BIEN")
for nombre, dos in (("sinquali", False), ("conquali", True)):
    cerrar(); proy = str(pathlib.Path(__file__).parent.resolve() / "archivos" / (nombre + ".comet"))
    if win: subprocess.Popen(["wscript.exe", str(pathlib.Path(os.environ["LOCALAPPDATA"]) / "Programs/COMET/COMET.vbs"), proy])
    else: subprocess.Popen(["/Applications/COMET.app/Contents/MacOS/COMET", proy])
    print(nombre, "abre:", espera()); v = []
    for _ in range(40):
        time.sleep(1); v = ventanas()
        if (any(nombre in x for x in v) and (not dos or "QUALI" in v)) if win else len(v) >= 1 + dos: break
    time.sleep(3); v = ventanas(); print("ventanas:", v)
    if not win: subprocess.run(["screencapture", "-x", "/tmp/pantalla.png"])
    if win: assert any(nombre in x for x in v), "no se abre el proyecto"; assert ("QUALI" in v) == dos, "ventana de QUALI"
    else:
        if dos: time.sleep(10); v = ventanas(); subprocess.run(["screencapture", "-x", "/tmp/pantalla.png"])
        import base64, io
        from PIL import Image
        im = Image.open("/tmp/pantalla.png").convert("RGB"); im.thumbnail((1100, 1100)); b_ = io.BytesIO(); im.save(b_, "JPEG", quality=55); t = base64.b64encode(b_.getvalue()).decode()
        [print(f"@@pantalla_{nombre}@{t[i:i + 4000]}") for i in range(0, len(t), 4000)]
        assert len(v) == 1 + dos, "ventanas en Mac"
cerrar(); print("PROYECTOS BIEN")
