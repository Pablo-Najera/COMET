// Construye el programa (COMET.exe o COMET.app) a partir de Electron y de esta
// carpeta. El R incluido se copia después en resources/R (Windows) o en
// Contents/Resources/R (macOS).
// Uso: node installer/app/construir.mjs <win32|darwin> <x64|arm64> <carpeta>
import { execSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { createRequire } from 'node:module';
import { pathToFileURL } from 'node:url';

const ELECTRON = '45.8.2', PACKAGER = '20.3.1';
const [platform, arch, out] = process.argv.slice(2);
const root = path.resolve(import.meta.dirname, '..', '..'), inst = path.join(root, 'installer');
const version = /^Version:\s*(.+)$/m.exec(fs.readFileSync(path.join(root, 'DESCRIPTION'), 'utf8'))[1].trim();

const tmp = fs.mkdtempSync(path.join(os.tmpdir(), 'comet-app-'));
fs.writeFileSync(path.join(tmp, 'package.json'), '{"private":true}');
execSync(`npm install --no-audit --no-fund --ignore-scripts @electron/packager@${PACKAGER}`, { cwd: tmp, stdio: 'inherit' });
const { packager } = await import(pathToFileURL(createRequire(path.join(tmp, 'x.js')).resolve('@electron/packager')));

// Solo el código del programa, con la versión de COMET.
const src = path.join(tmp, 'app'); fs.mkdirSync(src);
fs.copyFileSync(path.join(inst, 'app', 'main.js'), path.join(src, 'main.js'));
const pkg = JSON.parse(fs.readFileSync(path.join(inst, 'app', 'package.json'), 'utf8'));
fs.writeFileSync(path.join(src, 'package.json'), JSON.stringify({ ...pkg, version }));

const UTI = 'es.comillas.comet.proyecto', mac = platform === 'darwin';
const files = ['launch.R', 'splash.html', 'splash.gif', 'favicon.png', 'favicon.svg'].concat(mac ? [] : ['comet.ico', 'quali.ico', 'comet-proyecto.ico']);
const [dir] = await packager({
  dir: src, name: 'COMET', platform, arch, electronVersion: ELECTRON, out: path.join(tmp, 'out'), asar: true, quiet: true, prune: false,
  icon: mac ? path.join(root, 'build', 'comet.icns') : path.join(inst, 'comet.ico'),
  appBundleId: 'es.comillas.comet', appVersion: version, buildVersion: version, appCategoryType: 'public.app-category.education',
  appCopyright: '© Pablo Nájera. Software libre (AGPL-3.0)',
  win32metadata: { CompanyName: 'Pablo Nájera', ProductName: 'COMET', FileDescription: 'COMET', InternalName: 'COMET', OriginalFilename: 'COMET.exe' },
  extraResource: files.map(f => path.join(inst, f)).concat(mac ? [path.join(root, 'build', 'comet-proyecto.icns')] : []),
  extendInfo: {
    CFBundleDevelopmentRegion: 'es', CFBundleLocalizations: ['es', 'en'], LSMinimumSystemVersion: '14.0',
    CFBundleDocumentTypes: [{ CFBundleTypeName: 'Proyecto de COMET', CFBundleTypeRole: 'Editor', LSHandlerRank: 'Owner',
      LSItemContentTypes: [UTI], CFBundleTypeIconFile: 'comet-proyecto.icns' }],
    UTExportedTypeDeclarations: [{ UTTypeIdentifier: UTI, UTTypeDescription: 'Proyecto de COMET', UTTypeConformsTo: ['public.data'],
      UTTypeIconFile: 'comet-proyecto.icns', UTTypeTagSpecification: { 'public.filename-extension': ['comet'] } }] } });

// Idiomas del motor: solo español e inglés.
const keep = /^(es|es-419|en-US|en-GB|es_419|en|en_GB|en_US|Base)\.(pak|lproj)$/;
const prune = d => { if (fs.existsSync(d)) for (const f of fs.readdirSync(d)) if (/\.(pak|lproj)$/.test(f) && !keep.test(f) && !/^(resources|chrome_)/.test(f)) fs.rmSync(path.join(d, f), { recursive: true }); };
if (mac) {
  // Licencias de Electron y Chromium, dentro de la aplicación.
  for (const f of ['LICENSE', 'LICENSES.chromium.html']) if (fs.existsSync(path.join(dir, f))) fs.copyFileSync(path.join(dir, f), path.join(dir, 'COMET.app/Contents/Resources', 'Electron-' + f));
  prune(path.join(dir, 'COMET.app/Contents/Resources'));
  prune(path.join(dir, 'COMET.app/Contents/Frameworks/Electron Framework.framework/Versions/A/Resources'));
} else prune(path.join(dir, 'locales'));

fs.rmSync(out, { recursive: true, force: true });
fs.mkdirSync(path.dirname(path.resolve(out)), { recursive: true });
// cp de Node cambiaría los enlaces simbólicos de los marcos de macOS.
if (mac) execSync(`ditto "${dir}" "${path.resolve(out)}"`); else fs.cpSync(dir, out, { recursive: true });
// En Windows, un módulo en uso no se puede borrar todavía: da igual, es temporal.
try { fs.rmSync(tmp, { recursive: true, force: true }); } catch (e) { /* queda en la carpeta temporal */ }
console.log('Electron', ELECTRON, '- COMET', version, '->', out);
