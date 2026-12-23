"""COMET instalado: el lanzador de verdad abre COMET. Uso: instalado.py [si|no]
(si tiene que estar el botón Cualitativo)."""
import os, pathlib, subprocess, sys, time, urllib.request
from playwright.sync_api import sync_playwright
sys.stdout.reconfigure(encoding="utf-8")
win = sys.platform == "win32"; quali = sys.argv[1] == "si"
data = pathlib.Path(os.environ["LOCALAPPDATA"]) / "COMET" if win else pathlib.Path.home() / "Library/Application Support/COMET"
if win: subprocess.Popen(["wscript.exe", str(pathlib.Path(os.environ["LOCALAPPDATA"]) / "Programs/COMET/COMET.vbs")])
else: subprocess.Popen(["open", "/Applications/COMET.app"])
url = None; end = time.time() + 120
while time.time() < end and not url:
    time.sleep(1)
    try: port = int((data / "instancia.txt").read_text(errors="replace").split("\t")[0])
    except Exception: continue
    for k in range(5):
        try: urllib.request.urlopen(f"http://127.0.0.1:{port + k}/comet-www/favicon-32.png", timeout=2); url = f"http://127.0.0.1:{port + k}"; break
        except Exception: pass
print("abre con su lanzador:", url); assert url
with sync_playwright() as pw:
    b = pw.chromium.launch(channel="chrome"); pg = b.new_page(viewport={"width": 1440, "height": 900}); pg.goto(url); pg.wait_for_selector(".cm-status-version"); v = pg.inner_text(".cm-status-version"); print("versión:", v); assert "0.1.14" in v
    pg.click(".cm-ribbon-action[data-action=example] >> nth=0"); t0 = time.time(); pg.wait_for_function("document.querySelector('#status_data').innerText.includes('120 casos')", timeout=30000); print("ejemplo cargado en", round(time.time() - t0, 1), "s")
    pg.click(".cm-tab[data-view=analyses]"); pg.wait_for_timeout(800); n = pg.locator("[data-analysis=qualitative]").count(); print("botón Cualitativo:", n); assert (n > 0) == quali
    pg.click("text=SEM >> nth=0"); pg.wait_for_selector(".cm-result"); pg.click(".cm-new-analysis[data-analysis=descriptives]"); pg.wait_for_timeout(3000); print("análisis abiertos:", pg.locator(".cm-result").count()); assert pg.locator(".cm-result").count() == 2
    b.close()
print("LANZADOR BIEN")
