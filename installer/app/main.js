// COMET como programa de escritorio (Windows y macOS), con Electron.
//
// - La ventana es del propio COMET, con su motor (Chromium) incluido: no usa
//   Safari, Chrome ni Edge, y funciona igual en los dos sistemas.
// - Al abrirse, muestra la pantalla de carga y arranca el R incluido
//   (resources/R) con launch.R; la pantalla pasa a COMET en cuanto R responde.
// - Una sola instancia: si COMET ya está abierto, su ventana pasa al frente.
// - Los proyectos .comet abiertos con doble clic llegan como argumento
//   (Windows) o con el aviso «open-file» (macOS). Con COMET ya abierto se pasan
//   por abrir.txt, que lee R (desktop_inbox_read(), R/desktop.R).
// - Con cambios sin guardar, al cerrar se pregunta: Guardar, No guardar o
//   Cancelar.
// - Imprime los PDF: R llama a este mismo programa con --comet-pdf
//   (export_print_pdf(), R/export.R).
'use strict';
const { app, BrowserWindow, Menu, dialog, shell, session, screen } = require('electron');
const { spawn, spawnSync } = require('child_process');
const fs = require('fs');
const http = require('http');
const net = require('net');
const path = require('path');
const { pathToFileURL } = require('url');

const MAC = process.platform === 'darwin', WIN = process.platform === 'win32';
const APP_ID = 'Comillas.COMET';
const res = f => path.join(process.resourcesPath, f);
const arg = n => { const a = process.argv.find(x => x.startsWith('--' + n + '=')); return a ? a.slice(n.length + 3) : null; };

// Carpeta del usuario: la misma que desktop_dir() en R.
const DATA = process.env.COMET_DATA || path.join(WIN ? process.env.LOCALAPPDATA || app.getPath('appData') : app.getPath('appData'), 'COMET');

if (arg('comet-pdf')) printPdf(); else start();

// PDF ---------------------------------------------------------------------------
function printPdf() {
  // Perfil aparte, dentro de la carpeta temporal del PDF: COMET ya está abierto.
  app.setPath('userData', path.join(path.dirname(arg('comet-pdf')), 'perfil'));
  app.disableHardwareAcceleration();
  if (MAC) app.setActivationPolicy('prohibited');
  app.whenReady().then(async () => {
    const w = new BrowserWindow({ show: false, webPreferences: { sandbox: true, javascript: true } });
    await w.loadFile(arg('comet-html'));
    await w.webContents.executeJavaScript('document.fonts.ready.then(function () { return true; })');
    fs.writeFileSync(arg('comet-pdf'), await w.webContents.printToPDF({ printBackground: true, preferCSSPageSize: true }));
    app.exit(0);
  }).catch(e => { console.error(e); app.exit(1); });
}

// Programa ------------------------------------------------------------------------
function start() {
  let win = null, quali = null, r = null, port = null, project = null;
  let quitting = false, reopen = false, ready = false;

  app.setPath('userData', path.join(DATA, 'programa'));
  app.commandLine.appendSwitch('disable-component-update');
  if (WIN) app.setAppUserModelId(APP_ID);
  const es = () => !/^en/i.test(app.getLocale() || 'es');
  const t = (a, b) => es() ? a : b;

  const projectArg = argv => argv.slice(1).find(a => /\.comet$/i.test(a) && !a.startsWith('-')) || null;

  if (!app.requestSingleInstanceLock()) { app.exit(0); return; }

  function show() {
    if (!win || win.isDestroyed()) return;
    if (win.isMinimized()) win.restore();
    win.show(); win.focus();
  }
  // Proyecto pedido con COMET ya en marcha: R lo recoge de abrir.txt.
  function openProject(p) {
    if (!ready || quitting) { project = p; return; }
    const f = path.join(DATA, 'abrir.txt');
    fs.writeFileSync(f + '.tmp', p, 'utf8');
    fs.renameSync(f + '.tmp', f);
  }
  app.on('second-instance', (_e, argv, cwd) => {
    const p = projectArg(argv);
    if (p) openProject(path.resolve(cwd, p));
    // Se ha vuelto a abrir mientras terminaba de cerrarse: se abre otra vez.
    if (quitting) { reopen = true; return; }
    show();
  });
  app.on('open-file', (e, p) => { e.preventDefault(); if (/\.comet$/i.test(p)) { openProject(p); if (quitting) reopen = true; else show(); } });
  app.on('activate', show);

  app.whenReady().then(async () => {
    if (MAC && offerMove()) return;
    fs.mkdirSync(DATA, { recursive: true });
    fs.rmSync(path.join(DATA, 'abrir.txt'), { force: true });
    // Restos de versiones anteriores a la 0.2.3 (la ventana era de Edge o Chrome).
    for (const f of ['ventana', 'instancia.txt']) fs.rm(path.join(DATA, f), { recursive: true, force: true }, () => {});
    if (!project) { const p = projectArg(process.argv); if (p) project = path.resolve(p); }
    session.defaultSession.setSpellCheckerLanguages([]);
    session.defaultSession.setSpellCheckerEnabled(false);
    // Permisos: solo los de COMET (portapapeles y archivos que elige el usuario).
    const allowed = ['clipboard-sanitized-write', 'clipboard-read', 'fileSystem', 'fullscreen'];
    const own = u => !!port && String(u || '').startsWith('http://127.0.0.1:' + port);
    session.defaultSession.setPermissionRequestHandler((wc, p, cb) => cb(allowed.includes(p) && own(wc.getURL())));
    session.defaultSession.setPermissionCheckHandler((wc, p, origin) => allowed.includes(p) && own(origin));
    menu();
    port = await freePort();
    createWindow();
    startR();
  });

  // macOS: abierto desde la imagen .dmg sin copiarlo antes a Aplicaciones.
  function offerMove() {
    if (!app.isPackaged || app.isInApplicationsFolder() || !/^\/Volumes\/|\/AppTranslocation\//.test(process.execPath)) return false;
    const k = dialog.showMessageBoxSync({
      type: 'question', buttons: [t('Mover a Aplicaciones', 'Move to Applications'), t('Ahora no', 'Not now')], defaultId: 0, cancelId: 1,
      message: t('¿Mover COMET a la carpeta Aplicaciones?', 'Move COMET to the Applications folder?'),
      detail: t('Así queda instalado y los proyectos .comet se abren con doble clic.', 'This installs it, and .comet projects open with a double click.') });
    if (k !== 0) return false;
    try { return app.moveToApplicationsFolder(); } catch (e) { return false; }
  }

  // Siempre el mismo puerto si está libre: las preferencias se guardan por
  // dirección (localStorage), y con otro puerto se perderían.
  function freePort() {
    const free = p => new Promise(ok => {
      const s = net.createServer();
      s.once('error', () => ok(false));
      s.listen(p, '127.0.0.1', () => s.close(() => ok(true)));
    });
    return (async () => { for (let p = 47620; p < 47640; p++) if (await free(p)) return p; return 47650 + Math.floor(Math.random() * 300); })();
  }

  // R ---------------------------------------------------------------------------
  function startR() {
    const home = process.env.COMET_R || res('R');
    const exe = WIN ? path.join(home, 'bin', 'x64', 'Rscript.exe') : path.join(home, 'bin', 'R');
    const args = WIN ? ['--vanilla', res('launch.R')] : ['--vanilla', '--no-echo', '-f', res('launch.R')];
    const env = {};
    // Sin las variables de otro R que tenga el usuario (R_LIBS, R_HOME…).
    for (const k of Object.keys(process.env)) if (!/^(R_|RSTUDIO|ELECTRON_)/i.test(k)) env[k] = process.env[k];
    Object.assign(env, { COMET_PORT: String(port), COMET_PROJECT: project || '', COMET_APP: process.execPath, COMET_DATA: DATA });
    // En macOS, un programa abierto desde el Finder no tiene idioma definido.
    if (!WIN && !env.LANG && !env.LC_ALL) env.LANG = es() ? 'es_ES.UTF-8' : 'en_US.UTF-8';
    project = null;
    r = spawn(exe, args, { env, stdio: 'ignore', windowsHide: true, cwd: DATA });
    r.on('error', e => failed(String(e && e.message || e)));
    r.on('exit', () => { r = null; if (quitting) finish(); else failed(''); });
    // Desde que COMET responde, los proyectos se le pasan por abrir.txt.
    const probe = () => {
      if (quitting || !r) return;
      http.get({ host: '127.0.0.1', port, path: '/comet-www/favicon-32.png', timeout: 1000 }, x => {
        x.resume();
        if (x.statusCode === 200) { ready = true; if (project) { const p = project; project = null; openProject(p); } }
        else setTimeout(probe, 400);
      }).on('error', () => setTimeout(probe, 400));
    };
    probe();
  }
  // R ha terminado sin que se cierre COMET.
  function failed(msg) {
    if (quitting) return;
    quitting = true;
    const k = dialog.showMessageBoxSync({
      type: 'error', buttons: [t('Volver a abrir', 'Reopen'), t('Cerrar', 'Close')], defaultId: 0, cancelId: 1,
      message: t('COMET se ha cerrado de forma inesperada.', 'COMET closed unexpectedly.'),
      detail: t('El registro está en ', 'The log is in ') + path.join(DATA, 'comet.log') + (msg ? '\n\n' + msg : '') });
    if (k === 0) app.relaunch();
    app.exit(1);
  }
  function killR() {
    if (!r) return;
    if (WIN) spawnSync('taskkill', ['/PID', String(r.pid), '/T', '/F'], { windowsHide: true }); else r.kill('SIGTERM');
  }
  // Al cerrar la última ventana, R guarda lo que tenga pendiente y termina solo;
  // si no lo hace en unos segundos, se cierra.
  function finish() {
    if (reopen) app.relaunch({ args: project ? [project] : [] });
    app.exit(0);
  }
  function closeAll() {
    if (quitting) return;
    quitting = true;
    if (!r) return finish();
    setTimeout(() => { killR(); setTimeout(finish, 1000); }, ready ? 8000 : 0);
  }
  app.on('window-all-closed', closeAll);
  // «Salir» (Cmd + Q) no pasa por window-all-closed: se termina igual.
  app.on('will-quit', e => { e.preventDefault(); closeAll(); });

  // Ventanas -----------------------------------------------------------------------
  function createWindow() {
    const a = screen.getPrimaryDisplay().workAreaSize;
    win = new BrowserWindow({
      title: 'COMET', width: Math.min(1440, a.width), height: Math.min(900, a.height), minWidth: 720, minHeight: 480,
      show: false, backgroundColor: '#ffffff', icon: MAC ? undefined : res('comet.ico'),
      webPreferences: { contextIsolation: true, nodeIntegration: false, sandbox: true, spellcheck: false } });
    win.setMenuBarVisibility(false);
    win.once('ready-to-show', () => { win.maximize(); win.show(); });
    prepare(win);
    win.on('closed', () => { win = null; if (quali && !quali.isDestroyed()) setTimeout(() => { if (quali && !quali.isDestroyed()) quali.destroy(); }, 1500); });
    win.loadFile(res('splash.html'), { query: { port: String(port), lang: es() ? 'es' : 'en' } });
  }

  function prepare(w) {
    const wc = w.webContents, local = () => 'http://127.0.0.1:' + port + '/';
    const outside = u => { if (/^(https?|mailto):/i.test(u)) shell.openExternal(u); };
    // Ventanas nuevas: la de QUALIA, dentro; los enlaces, en el navegador.
    wc.setWindowOpenHandler(({ url }) => {
      // Pasar de una ventana a la otra (openQuali() y toComet()).
      if (url === 'comet:principal') { show(); return { action: 'deny' }; }
      if (url === 'comet:quali') { if (quali) { if (quali.isMinimized()) quali.restore(); quali.show(); quali.focus(); } return { action: 'deny' }; }
      if (url === 'about:blank' || url === '') return { action: 'deny' };
      if (!url.startsWith(local())) { outside(url); return { action: 'deny' }; }
      if (!/[?&]cuali=/.test(url)) { wc.downloadURL(url); return { action: 'deny' }; }
      return { action: 'allow', overrideBrowserWindowOptions: {
        title: 'QUALIA', icon: MAC ? undefined : res('quali.ico'), backgroundColor: '#ffffff', minWidth: 720, minHeight: 480,
        webPreferences: { contextIsolation: true, nodeIntegration: false, sandbox: true, spellcheck: false } } };
    });
    wc.on('did-create-window', c => {
      quali = c;
      c.setMenuBarVisibility(false);
      if (WIN) c.setAppDetails({ appId: APP_ID + '.QUALIA', appIconPath: res('quali.ico'), relaunchCommand: '"' + process.execPath + '"', relaunchDisplayName: 'COMET' });
      prepare(c);
      c.on('closed', () => { quali = null; });
    });
    wc.on('will-navigate', (e, url) => { if (!url.startsWith(local())) { e.preventDefault(); outside(url); } });
    // Cambios sin guardar (beforeunload en comet.js).
    wc.on('will-prevent-unload', e => {
      const k = dialog.showMessageBoxSync(w, {
        type: 'warning', buttons: [t('Guardar', 'Save'), t('No guardar', "Don't save"), t('Cancelar', 'Cancel')], defaultId: 0, cancelId: 2, noLink: true,
        message: t('¿Guardar los cambios del proyecto antes de cerrar?', 'Save the changes to the project before closing?'),
        detail: t('Si no los guardas, se perderán.', 'Your changes will be lost if you don\'t save them.') });
      if (k === 1) e.preventDefault();            // cerrar sin guardar
      if (k === 0) wc.executeJavaScript('CometProject.saveAndTell()', true).then(ok => { if (ok && !w.isDestroyed()) w.close(); }).catch(() => {});
    });
    wc.on('context-menu', (_e, p) => {
      const items = [];
      if (p.isEditable) items.push({ role: 'cut', label: t('Cortar', 'Cut'), enabled: p.editFlags.canCut });
      if (p.isEditable || p.selectionText) items.push({ role: 'copy', label: t('Copiar', 'Copy'), enabled: p.editFlags.canCopy });
      if (p.isEditable) items.push({ role: 'paste', label: t('Pegar', 'Paste'), enabled: p.editFlags.canPaste });
      if (items.length) Menu.buildFromTemplate(items).popup({ window: w });
    });
    wc.on('render-process-gone', (_e, d) => { if (!quitting && d.reason !== 'clean-exit') wc.reload(); });
  }

  // Menú: en macOS, el del sistema (hace falta para copiar, pegar y salir con sus
  // atajos). En Windows no se ve, pero da los atajos de zoom y pantalla completa.
  function menu() {
    const view = { label: t('Visualización', 'View'), submenu: [
      { role: 'resetZoom', label: t('Tamaño real', 'Actual size') }, { role: 'zoomIn', label: t('Aumentar', 'Zoom in') },
      { role: 'zoomIn', accelerator: 'CommandOrControl+=', visible: false, acceleratorWorksWhenHidden: true },
      { role: 'zoomOut', label: t('Reducir', 'Zoom out') }, { type: 'separator' }, { role: 'togglefullscreen', label: t('Pantalla completa', 'Full screen') }] };
    const tpl = !MAC ? [view] : [
      { label: 'COMET', submenu: [
        { role: 'about', label: t('Acerca de COMET', 'About COMET') }, { type: 'separator' },
        { role: 'hide', label: t('Ocultar COMET', 'Hide COMET') }, { role: 'hideOthers', label: t('Ocultar otros', 'Hide others') },
        { role: 'unhide', label: t('Mostrar todo', 'Show all') }, { type: 'separator' }, { role: 'quit', label: t('Salir de COMET', 'Quit COMET') }] },
      { label: t('Edición', 'Edit'), submenu: [
        { role: 'undo', label: t('Deshacer', 'Undo') }, { role: 'redo', label: t('Rehacer', 'Redo') }, { type: 'separator' },
        { role: 'cut', label: t('Cortar', 'Cut') }, { role: 'copy', label: t('Copiar', 'Copy') }, { role: 'paste', label: t('Pegar', 'Paste') },
        { role: 'selectAll', label: t('Seleccionar todo', 'Select all') }] },
      view,
      { label: t('Ventana', 'Window'), role: 'windowMenu' }];
    Menu.setApplicationMenu(Menu.buildFromTemplate(tpl));
  }
}
