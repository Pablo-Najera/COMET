// Prueba del programa ya instalado, como lo usaría una persona: abrir COMET,
// abrir otro proyecto con doble clic, crear un PDF, cerrar y volver a abrirlo con
// doble clic en un proyecto. Deja capturas de pantalla.
// Uso: node probar.mjs <COMET.exe|COMET.app> <R o Rscript incluido> <carpeta de capturas>
import { execFileSync, spawn, spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';

const [app, r, shots] = process.argv.slice(2);
const WIN = process.platform === 'win32', MAC = process.platform === 'darwin';
const exe = MAC ? path.join(app, 'Contents/MacOS/COMET') : app;
const data = process.env.COMET_DATA || (MAC ? path.join(os.homedir(), 'Library/Application Support/COMET') : path.join(process.env.LOCALAPPDATA || '', 'COMET'));
const extra = (process.env.COMET_APP_ARGS || '').split(' ').filter(Boolean);
const dir = path.join(os.tmpdir(), 'Prueba de año'); fs.mkdirSync(dir, { recursive: true }); fs.mkdirSync(shots, { recursive: true });
const sleep = ms => new Promise(ok => setTimeout(ok, ms));
let fails = 0;
const ok = (name, v) => { console.log((v ? 'OK     ' : 'FALLO  ') + name); if (!v) fails++; };
async function until(f, s = 90) { const t = Date.now(); while (Date.now() - t < s * 1000) { try { const v = await f(); if (v) return v; } catch (e) { /* todavía no */ } await sleep(400); } return null; }
const sh = (c, a, o) => spawnSync(c, a, { encoding: 'utf8', ...o });
function shot(n) {
  const f = path.resolve(shots, n + '.png');
  if (MAC) sh('screencapture', ['-x', f]);
  else if (WIN) sh('powershell', ['-NoProfile', '-Command', `Add-Type -AssemblyName System.Windows.Forms,System.Drawing; $b=[System.Windows.Forms.SystemInformation]::VirtualScreen; $i=New-Object System.Drawing.Bitmap $b.Width,$b.Height; [System.Drawing.Graphics]::FromImage($i).CopyFromScreen($b.Location,[System.Drawing.Point]::Empty,$b.Size); $i.Save('${f}')`]);
}
const PORT = 9335;
const pages = async () => (await (await fetch(`http://127.0.0.1:${PORT}/json`)).json()).filter(p => p.type === 'page');
async function js(page, expression) {
  const ws = new WebSocket(page.webSocketDebuggerUrl);
  await new Promise((y, n) => { ws.onopen = y; ws.onerror = n; });
  const v = await new Promise(y => { ws.onmessage = m => { const d = JSON.parse(m.data); if (d.id === 1) y(d.result && d.result.result && d.result.result.value); };
    ws.send(JSON.stringify({ id: 1, method: 'Runtime.evaluate', params: { expression, awaitPromise: true, returnByValue: true, userGesture: true } })); });
  ws.close(); return v;
}
const main = async () => (await pages()).find(p => /^http:\/\/127/.test(p.url) && !/cuali=/.test(p.url));
const up = async () => (await fetch('http://127.0.0.1:47620/comet-www/favicon-32.png')).status === 200;
const down = async () => { try { await up(); return false; } catch (e) { return true; } };
const doubleClick = f => MAC ? sh('open', [f]) : WIN ? sh('cmd', ['/c', 'start', '', f]) : spawn(exe, [...extra, f], { stdio: 'ignore', detached: true }).unref();
const running = () => WIN ? /COMET\.exe/i.test(sh('tasklist', ['/FI', 'IMAGENAME eq COMET.exe']).stdout) : sh('pgrep', ['-x', 'COMET']).stdout.trim() !== '';
// Si no se cierra, una captura de lo que se ve; en Windows, la orden cierra solo una ventana cada vez.
async function closes() {
  for (let k = 0; k < (WIN ? 3 : 1); k++) { const x = quit(); if (await until(() => !running(), WIN ? 12 : 25)) return true; console.log(x.stdout, x.stderr); }
  shot('no-se-cierra-' + Date.now()); return false;
}
const quit = () => MAC ? sh('osascript', ['-e', 'tell application "COMET" to quit']) : WIN ? sh('taskkill', ['/IM', 'COMET.exe']) : sh('pkill', ['-o', '-x', 'COMET']);

// Proyectos de prueba, uno con análisis cualitativo.
const one = path.join(dir, 'Estudio uno.comet'), two = path.join(dir, 'Estudio dos ñ.comet'), pdf = path.join(dir, 'salida.pdf');
const code = path.join(dir, 'proyectos.R');
const q = s => JSON.stringify(s.replace(/\\/g, '/').normalize('NFC')).replace(/[^\x00-\x7f]/g, c => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'));
fs.writeFileSync(code, `.libPaths(.Library); library(comet)
comet:::save_project(${q(one)}, example_dataset())
comet:::save_project(${q(two)}, example_dataset(), quali = quali_example())
r <- run_analysis("descriptives", example_dataset(), list(vars = c("ans1", "ans2")))
export_results_pdf(list(list(title = "Descriptivos", result = r)), ${q(pdf)})
cat("proyectos y PDF creados\\n")`);
const rargs = /Rscript/i.test(r) ? ['--vanilla', code] : ['--vanilla', '--no-echo', '-f', code];
const env = { ...process.env, COMET_APP: exe }; if (MAC) env.LANG = 'es_ES.UTF-8';
const rr = sh(r, rargs, { env }); console.log(rr.stdout, (rr.stderr || '').slice(-1500));
ok('PDF con el propio programa', fs.existsSync(pdf) && fs.readFileSync(pdf).subarray(0, 4).toString() === '%PDF');
ok('crear el PDF no deja nada abierto', await until(() => !running(), 10));

// 1. Abrir con un proyecto.
const t0 = Date.now();
if (MAC) sh('open', ['-a', app, one, '--args', `--remote-debugging-port=${PORT}`]);
else spawn(exe, [...extra, `--remote-debugging-port=${PORT}`, one], { stdio: 'ignore', detached: true }).unref();
await sleep(2500); shot('1-carga');
ok('COMET responde', await until(up)); console.log('       segundos:', ((Date.now() - t0) / 1000).toFixed(1));
ok('abre el proyecto', await until(async () => /Estudio uno/.test((await main()).title)));
await sleep(3000); shot('2-proyecto');
ok('ventana de guardar disponible', await js(await main(), "typeof window.showSaveFilePicker === 'function'"));
await js(await main(), "localStorage.setItem('prueba', 'x')");

// 2. Doble clic en otro proyecto con COMET abierto: lo pregunta y lo abre, con QUALIA.
doubleClick(two);
ok('doble clic con COMET abierto', await until(async () => js(await main(), "!!document.getElementById('confirm_open_project')"), 30));
await js(await main(), "document.getElementById('confirm_open_project').click()");
ok('abre el segundo proyecto', await until(async () => /Estudio dos/.test((await main()).title), 30));
ok('QUALIA en su ventana', await until(async () => (await pages()).some(p => /cuali=/.test(p.url)), 30));
await sleep(3000); shot('3-quali');

// 3. Cerrar: no queda nada en marcha.
ok('se cierra', await closes()); ok('R también se cierra', await until(down, 10));

// 4. Doble clic en un proyecto con COMET cerrado.
doubleClick(one);
ok('doble clic con COMET cerrado', await until(up));
await sleep(6000); shot('4-doble-clic');
ok('se cierra otra vez', await closes());

// 5. Las preferencias se conservan.
if (MAC) sh('open', ['-a', app, '--args', `--remote-debugging-port=${PORT}`]); else spawn(exe, [...extra, `--remote-debugging-port=${PORT}`], { stdio: 'ignore', detached: true }).unref();
ok('las preferencias se conservan', await until(async () => (await js(await main(), "localStorage.getItem('prueba')")) === 'x'));
ok('se cierra al final', await closes());
console.log('Registro:\n' + fs.readFileSync(path.join(data, 'comet.log'), 'utf8').slice(-800));
console.log(fails ? fails + ' fallos' : 'Todo bien'); process.exit(fails ? 1 : 0);
