/* Comportamiento general de la interfaz de COMET.
 * Los clics se gestionan por delegación, porque la mayor parte del
 * contenido se genera en el servidor y se sustituye a menudo. */
(function () {
  'use strict';

  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }
  function nonce() { return Math.random(); }

  window.CometUI = {
    // Selectize necesita las clases "option" e "item" para la navegación con
    // el teclado y la selección con Intro.
    renderVariable: function (d, esc, measures, kind) {
      var m = measures[d.value];
      var icon = m ? '<span class="cm-measure cm-measure-' + m + '"></span>' : '';
      return '<div class="' + (kind || 'option') + '">' + icon + esc(d.label) + '</div>';
    }
  };

  // Buscador ------------------------------------------------------------------
  var searchIndex = { analysis: [], visual: [] };
  var searchTexts = {};

  function normalize(s) {
    return String(s).toLowerCase().normalize('NFD').replace(/[̀-ͯ]/g, '');
  }

  function runSearch(input) {
    var area = input.getAttribute('data-area');
    var box = input.parentNode.querySelector('.cm-search-results');
    var q = normalize(input.value.trim());
    if (!q) { box.hidden = true; box.innerHTML = ''; return; }
    var words = q.split(/\s+/);
    var hits = searchIndex[area].map(function (item) {
      var hay = normalize(item.terms);
      var title = normalize(item.title);
      if (!words.every(function (w) { return hay.indexOf(w) >= 0; })) return null;
      var score = (title.indexOf(q) >= 0 ? 0 : 1) + (item.available ? 0 : 0.5);
      // Término de las palabras clave que ha coincidido, para mostrarlo.
      var match = item.terms.split(' | ').filter(function (t) { return normalize(t).indexOf(words[0]) >= 0; })[0];
      return { item: item, score: score, match: match };
    }).filter(Boolean).sort(function (a, b) { return a.score - b.score; }).slice(0, 8);
    if (!hits.length) {
      box.innerHTML = '<div class="cm-search-empty">' + searchTexts.empty.replace('{q}', escapeHtml(input.value)) + '</div>';
    } else {
      box.innerHTML = hits.map(function (h) {
        var it = h.item;
        var path = it.single ? '' : '<span class="cm-search-path">' + escapeHtml(it.group) + ' <i class="bi bi-chevron-right"></i> </span>';
        var match = h.match && normalize(h.match) !== normalize(it.title) ? '<span class="cm-search-match">' + escapeHtml(h.match) + '</span>' : '';
        var soon = it.available ? '' : '<span class="cm-badge">' + searchTexts.soon + '</span>';
        return '<button type="button" class="cm-search-hit' + (it.module ? '' : it.available ? ' cm-new-analysis' : ' is-disabled') +
          '" data-' + (it.module ? 'module' : 'analysis') + '="' + it.id + '">' + path + '<strong>' + escapeHtml(it.title) + '</strong>' + soon + match + '</button>';
      }).join('');
    }
    box.hidden = false;
  }

  // Tras elegir un resultado del buscador, se vacía.
  function closeSearch(el) {
    var box = el.closest('.cm-search');
    if (box) { box.querySelector('input').value = ''; box.querySelector('.cm-search-results').hidden = true; }
  }

  function escapeHtml(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }

  document.addEventListener('input', function (ev) {
    if (ev.target.classList.contains('cm-search-input')) runSearch(ev.target);
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.target.classList.contains('cm-search-input')) {
      if (ev.key === 'Escape') { ev.target.value = ''; runSearch(ev.target); }
      if (ev.key === 'Enter') {
        var first = ev.target.parentNode.querySelector('.cm-search-hit:not(.is-disabled)');
        if (first) first.click();
      }
    }
  });

  // Paneles redimensionables ----------------------------------------------------
  function storeKey(k) { return 'comet-size-' + k; }
  function restoreSizes(root) {
    (root || document).querySelectorAll('.cm-splitter').forEach(function (sp) {
      var target = document.querySelector(sp.getAttribute('data-target'));
      var saved = null;
      try { saved = localStorage.getItem(storeKey(sp.getAttribute('data-key'))); } catch (e) {}
      if (target && saved) target.style.flexBasis = saved + 'px';
    });
  }
  document.addEventListener('mousedown', function (ev) {
    var sp = ev.target.closest('.cm-splitter');
    if (!sp) return;
    ev.preventDefault();
    var target = document.querySelector(sp.getAttribute('data-target'));
    var side = sp.getAttribute('data-side');
    var min = +sp.getAttribute('data-min') || 220, max = +sp.getAttribute('data-max') || 900;
    var rect = target.getBoundingClientRect();
    document.body.classList.add('cm-resizing');
    sp.classList.add('is-dragging');
    function move(e) {
      var w = side === 'before' ? e.clientX - rect.left : rect.right - e.clientX;
      w = Math.max(min, Math.min(max, w));
      target.style.flexBasis = w + 'px';
      sp._width = w;
    }
    function up() {
      document.removeEventListener('mousemove', move);
      document.removeEventListener('mouseup', up);
      document.body.classList.remove('cm-resizing');
      sp.classList.remove('is-dragging');
      try { if (sp._width) localStorage.setItem(storeKey(sp.getAttribute('data-key')), Math.round(sp._width)); } catch (e) {}
      if (window.CometGrid) window.CometGrid.redraw();
    }
    document.addEventListener('mousemove', move);
    document.addEventListener('mouseup', up);
  });
  document.addEventListener('dblclick', function (ev) {
    var sp = ev.target.closest('.cm-splitter');
    if (!sp) return;
    var target = document.querySelector(sp.getAttribute('data-target'));
    target.style.flexBasis = '';
    try { localStorage.removeItem(storeKey(sp.getAttribute('data-key'))); } catch (e) {}
    if (window.CometGrid) window.CometGrid.redraw();
  });

  // Análisis cualitativo (R/app_quali.R): otra ventana de COMET que comparte el
  // proyecto con esta. Si ya está abierta, pasa al frente sin recargarse.
  var qualiToken = null, qualiWin = null;
  // `auto`: al abrir un proyecto que ya tiene análisis cualitativo. Un navegador
  // puede impedirlo por no venir de un clic; entonces se abre solo COMET, con el
  // botón de QUALIA resaltado.
  function openQuali(auto) {
    if (!qualiToken || (auto && qualiWin && !qualiWin.closed)) return;
    // Con nombre, QUALIA puede volver a esta ventana (quali.js, toComet()).
    if (!window.name) window.name = 'comet_' + qualiToken.slice(0, 8);
    if (qualiWin && !qualiWin.closed) {
      // El programa instalado trae la ventana al frente (installer/app/main.js).
      if (/ Electron\//.test(navigator.userAgent)) { window.open('comet:quali'); return; }
      // Según el navegador, hace falta una u otra forma.
      try { qualiWin.focus(); window.open('', qualiWin.name); } catch (e) { /* sin permiso para cambiar de ventana */ }
      return;
    }
    var w = Math.max(900, Math.round(screen.availWidth * .92)), h = Math.max(600, Math.round(screen.availHeight * .92));
    qualiWin = window.open(location.pathname + '?cuali=' + qualiToken, 'comet_cuali_' + qualiToken.slice(0, 8),
      'popup=yes,width=' + w + ',height=' + h + ',left=' + Math.round((screen.availWidth - w) / 2) + ',top=' + Math.round((screen.availHeight - h) / 2));
  }
  window.CometToQuali = function () { openQuali(); };
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cq-token', function (msg) { qualiToken = msg.token; });
    // Con análisis cualitativo en el proyecto, su botón queda resaltado.
    Shiny.addCustomMessageHandler('cq-open', function (msg) { openQuali(true); });
    Shiny.addCustomMessageHandler('cq-window', function (msg) { document.body.classList.toggle('quali-open', !!msg.open); });
    Shiny.addCustomMessageHandler('cq-active', function (msg) { document.body.classList.toggle('has-quali', !!msg.on); });
  });

  // Clics ---------------------------------------------------------------------------
  document.addEventListener('click', function (ev) {
    var t = ev.target, el;

    if (!t.closest('.cm-search')) {
      document.querySelectorAll('.cm-search-results').forEach(function (b) { b.hidden = true; });
    }
    if ((el = t.closest('.cm-remove'))) {
      ev.stopPropagation();
      send('remove_request', { id: el.getAttribute('data-id'), nonce: Math.random() });
      return;
    }
    if ((el = t.closest('.cm-copy'))) {
      ev.stopPropagation();
      var label = el.textContent;
      var done = function () {
        el.textContent = el.getAttribute('data-done');
        setTimeout(function () { el.textContent = label; }, 1500);
      };
      var report = el.closest('.res-report') || el.closest('.cm-about-cite') || el.closest('.res-credits');
      if (report) {
        // El informe APA (y la cita de COMET y las de los paquetes) se copia
        // con formato (cursivas) para pegarlo en Word.
        var html, text;
        if (report.classList.contains('res-credits')) {
          var cites = Array.prototype.map.call(report.querySelectorAll('.res-credit-cite'), function (c) { return c; });
          html = cites.map(function (c) { return '<p>' + c.innerHTML + '</p>'; }).join('');
          text = cites.map(function (c) { return c.innerText; }).join('\n');
        } else {
          var body = report.querySelector('.res-report-body, .cm-about-cite-text');
          html = body.innerHTML; text = body.innerText;
        }
        if (window.ClipboardItem && navigator.clipboard.write) {
          navigator.clipboard.write([new ClipboardItem({
            'text/html': new Blob([html], { type: 'text/html' }),
            'text/plain': new Blob([text], { type: 'text/plain' })
          })]).then(done, function () { navigator.clipboard.writeText(text).then(done); });
        } else {
          navigator.clipboard.writeText(text).then(done);
        }
        return;
      }
      var code = el.closest('.cm-syntax').querySelector('code').innerText;
      navigator.clipboard.writeText(code).then(done);
      return;
    }
    if ((el = t.closest('.cm-new-analysis'))) {
      send('new_analysis', { id: el.getAttribute('data-analysis'), nonce: nonce() });
      closeSearch(el);
      return;
    }
    // Un módulo se abre en su propia ventana.
    if ((el = t.closest('[data-module]'))) {
      if (el.getAttribute('data-module') === 'quali') openQuali();
      closeSearch(el);
      return;
    }
    if ((el = t.closest('.cm-tab'))) {
      send('view_switch', el.getAttribute('data-view'));
      return;
    }
    if ((el = t.closest('.cm-toggle-labels'))) {
      el.classList.toggle('is-on');
      var on = el.classList.contains('is-on');
      el.setAttribute('aria-pressed', on ? 'true' : 'false');
      if (window.CometGrid) window.CometGrid.setShowLabels(on);
      return;
    }
    if ((el = t.closest('.cm-ribbon-action'))) {
      var act = el.getAttribute('data-action');
      if (act === 'save' || act === 'save_as') { if (window.CometProject) CometProject.save(act === 'save_as'); return; }
      if (act === 'open_project' && window.CometProject) { CometProject.open(); return; }
      if (act === 'open' || act === 'open_project') {
        var f = document.getElementById(act === 'open' ? 'file' : 'project_file');
        if (f) { f.value = ''; f.click(); }
        return;
      }
      send('ribbon_action', { action: el.getAttribute('data-action'), nonce: nonce() });
      return;
    }
    // Editor de variables: botones de la tabla de etiquetas.
    if ((el = t.closest('[data-values-action]'))) {
      var table = el.closest('.cm-values');
      var action = el.getAttribute('data-values-action');
      var row = el.closest('tr');
      if (action === 'add') {
        var tpl = table.querySelector('template');
        table.querySelector('tbody').appendChild(tpl.content.cloneNode(true));
        var inputs = table.querySelectorAll('tbody tr:last-child input');
        if (inputs.length) inputs[0].focus();
        return;
      }
      if (action === 'remove') row.remove();
      if (action === 'up' && row.previousElementSibling) row.parentNode.insertBefore(row, row.previousElementSibling);
      if (action === 'down' && row.nextElementSibling) row.parentNode.insertBefore(row.nextElementSibling, row);
      sendValues(table);
      return;
    }
    if ((el = t.closest('[data-var-action]'))) {
      var panel = el.closest('.cm-var-editor');
      send('var_edit', { var: panel.getAttribute('data-var'), field: el.getAttribute('data-var-action'), value: '', nonce: nonce() });
      return;
    }
    if ((el = t.closest('.cm-result'))) {
      if (window.getSelection && String(window.getSelection()).length) return;
      send('select_instance', el.getAttribute('data-id'));
    }
  });

  function sendValues(table) {
    var panel = table.closest('.cm-var-editor');
    var rows = [].map.call(table.querySelectorAll('tbody tr'), function (tr) {
      var i = tr.querySelectorAll('input');
      return { value: i[0].value, label: i[1].value };
    }).filter(function (r) { return r.value.trim() !== ''; });
    send('var_edit', { var: panel.getAttribute('data-var'), field: 'values', value: rows, nonce: nonce() });
  }

  // Editor de variables: cambios en los campos.
  document.addEventListener('change', function (ev) {
    var t = ev.target;
    var panel = t.closest('.cm-var-editor');
    if (panel) {
      if (t.closest('.cm-values')) { sendValues(t.closest('.cm-values')); return; }
      var field = t.getAttribute('data-field');
      if (field) send('var_edit', { var: panel.getAttribute('data-var'), field: field, value: t.value, nonce: nonce() });
    }
  });
  // Intro en un campo de texto del editor confirma el cambio.
  document.addEventListener('keydown', function (ev) {
    if (ev.key === 'Enter' && ev.target.closest('.cm-var-editor') && ev.target.tagName === 'INPUT') {
      ev.target.blur();
    }
  });

  // Mensajes del servidor -----------------------------------------------------------
  var activeIds = {};
  function markActive() {
    document.querySelectorAll('.cm-result').forEach(function (r) {
      var area = r.getAttribute('data-area');
      r.classList.toggle('is-active', r.getAttribute('data-id') === activeIds[area]);
    });
  }

  document.addEventListener('DOMContentLoaded', function () {
    restoreSizes();
    Shiny.addCustomMessageHandler('comet-active', function (msg) {
      activeIds = msg;
      markActive();
      Object.keys(msg).forEach(function (area) {
        var r = msg[area] && document.querySelector('.cm-result[data-id="' + msg[area] + '"]');
        if (window.CometStability && CometStability.gotoPending()) return;
        if (r && !r.dataset.seen) { r.dataset.seen = '1'; r.scrollIntoView({ block: 'nearest', behavior: 'smooth' }); }
      });
    });
    Shiny.addCustomMessageHandler('search-index', function (msg) {
      searchIndex[msg.area] = msg.items;
      searchTexts = msg.texts;
    });
    Shiny.addCustomMessageHandler('focus-var-name', function (msg) {
      var input = document.querySelector('.cm-var-editor input[data-field="name"]');
      if (input) { input.focus(); input.select(); }
    });
    $(document).on('shiny:value', function (ev) {
      if (/^results_/.test(ev.name)) setTimeout(markActive, 0);
    });
    $(document).on('shown.bs.tab', function () { if (window.CometGrid) window.CometGrid.redraw(); });
  });
})();

/* Copiar tablas y figuras, y menú contextual de los análisis ---------------- */
(function () {
  'use strict';

  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }

  // HTML con estilos en línea (formato APA) que Word y otros editores
  // respetan al pegar.
  var FONT = "font-family:'Times New Roman',Times,serif;font-size:12pt;color:#000;";
  function tableHtml(fig) {
    var caption = fig.querySelector('figcaption');
    var table = fig.querySelector('table');
    var note = fig.querySelector('.res-table-note');
    var rows = table.querySelectorAll('tr');
    var nHead = table.querySelectorAll('thead tr').length;
    var html = '';
    if (caption) html += '<p style="' + FONT + 'font-style:italic;margin:0 0 6pt 0;">' + caption.innerHTML + '</p>';
    html += '<table style="border-collapse:collapse;' + FONT + '">';
    rows.forEach(function (tr, i) {
      var last = i === rows.length - 1;
      html += '<tr>';
      tr.querySelectorAll('th,td').forEach(function (c) {
        var right = c.classList.contains('num');
        var st = FONT + 'padding:2pt 8pt;text-align:' + (right ? 'right' : 'left') + ';';
        if (i === 0) st += 'border-top:1.5pt solid #000;';
        if (i === nHead - 1) st += 'border-bottom:1pt solid #000;';
        if (last) st += 'border-bottom:1.5pt solid #000;';
        var tag = i < nHead ? 'th' : 'td';
        if (tag === 'th') st += 'font-weight:normal;';
        html += '<' + tag + ' style="' + st + '">' + c.innerHTML + '</' + tag + '>';
      });
      html += '</tr>';
    });
    html += '</table>';
    if (note) html += '<p style="' + FONT + 'font-size:10pt;margin:6pt 0 0 0;">' + note.innerHTML + '</p>';
    return html;
  }
  function tableText(fig) {
    var out = [];
    var caption = fig.querySelector('figcaption');
    if (caption) out.push(caption.innerText);
    fig.querySelectorAll('table tr').forEach(function (tr) {
      out.push([].map.call(tr.querySelectorAll('th,td'), function (c) { return c.innerText.trim(); }).join('\t'));
    });
    var note = fig.querySelector('.res-table-note');
    if (note) out.push(note.innerText);
    return out.join('\n');
  }

  function writeHtml(html, text) {
    if (window.ClipboardItem && navigator.clipboard.write) {
      return navigator.clipboard.write([new ClipboardItem({
        'text/html': new Blob([html], { type: 'text/html' }),
        'text/plain': new Blob([text], { type: 'text/plain' })
      })]);
    }
    return navigator.clipboard.writeText(text);
  }

  function copyFigure(fig) {
    var img = fig.querySelector('img');
    return fetch(img.src).then(function (r) { return r.blob(); }).then(function (blob) {
      return navigator.clipboard.write([new ClipboardItem({ 'image/png': blob })]);
    });
  }

  function flash(btn) {
    var span = btn.querySelector('span');
    var label = span.textContent;
    span.textContent = btn.getAttribute('data-done');
    btn.classList.add('is-done');
    setTimeout(function () { span.textContent = label; btn.classList.remove('is-done'); }, 1500);
  }

  document.addEventListener('click', function (ev) {
    var btn = ev.target.closest('.cm-copy-obj');
    if (!btn) return;
    ev.stopPropagation();
    var fig = btn.closest('.res-copyable');
    var job = fig.classList.contains('res-figure') ? copyFigure(fig) : writeHtml(tableHtml(fig), tableText(fig));
    job.then(function () { flash(btn); });
  }, true);

  // Menú contextual de cada análisis: duplicar, copiar todo, eliminar.
  var menu = null;
  function closeMenu() { if (menu) { menu.remove(); menu = null; } }
  document.addEventListener('contextmenu', function (ev) {
    var result = ev.target.closest('.cm-result');
    if (!result) return;
    ev.preventDefault();
    closeMenu();
    var doc = result.closest('.cm-document');
    var id = result.getAttribute('data-id');
    menu = document.createElement('div');
    menu.className = 'cm-context-menu';
    menu.innerHTML =
      '<button type="button" data-act="duplicate"><i class="bi bi-copy"></i>' + doc.getAttribute('data-t-duplicate') + '</button>' +
      '<button type="button" data-act="copyall"><i class="bi bi-clipboard"></i>' + doc.getAttribute('data-t-copyall') + '</button>' +
      '<hr><button type="button" data-act="remove"><i class="bi bi-trash"></i>' + doc.getAttribute('data-t-remove') + '</button>';
    menu.style.left = Math.min(ev.clientX, window.innerWidth - 260) + 'px';
    menu.style.top = Math.min(ev.clientY, window.innerHeight - 140) + 'px';
    document.body.appendChild(menu);
    menu.addEventListener('click', function (e) {
      var b = e.target.closest('button');
      if (!b) return;
      var act = b.getAttribute('data-act');
      if (act === 'duplicate') send('duplicate_instance', { id: id, nonce: Math.random() });
      if (act === 'remove') send('remove_request', { id: id, nonce: Math.random() });
      if (act === 'copyall') {
        var parts = [], texts = [];
        result.querySelectorAll('.res-copyable').forEach(function (f) {
          if (f.classList.contains('res-table')) { parts.push(tableHtml(f)); texts.push(tableText(f)); }
          else if (!f.querySelector('img')) { parts.push(f.innerHTML); texts.push(f.innerText); }
          else {
            var img = f.querySelector('img'), cap = f.querySelector('figcaption');
            parts.push((cap ? '<p style="' + FONT + 'font-style:italic;">' + cap.innerHTML + '</p>' : '') +
                       '<img src="' + img.src + '" style="max-width:16cm;">');
          }
        });
        writeHtml(parts.join('<p></p>'), texts.join('\n\n'));
      }
      closeMenu();
    });
  });
  document.addEventListener('click', function (ev) { if (menu && !ev.target.closest('.cm-context-menu')) closeMenu(); });
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape') closeMenu(); });
  document.addEventListener('scroll', closeMenu, true);
})();

/* Índice de análisis apilados en el panel de opciones (como JASP) ---------- */
(function () {
  'use strict';
  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }
  function activate(head) {
    var id = head.getAttribute('data-id');
    send('toggle_instance', { id: id, nonce: Math.random() });
    // Al abrir un análisis en el índice, el visor lleva su título arriba (con el
    // mismo mecanismo que un análisis nuevo, para que el redibujado no lo deshaga).
    if (!head.closest('.cm-stack-item').classList.contains('is-open') && window.CometStability) {
      window.CometStability.goto(id);
    }
  }
  // Panel replegado (como en jamovi): queda una franja con el icono de cada análisis.
  var FOLD_KEY = 'comet-options-folded';
  function pane() { return document.getElementById('pane-options-analysis'); }
  function isFolded() { var p = pane(); return !!(p && p.classList.contains('is-folded')); }
  function syncFold() {
    var p = pane();
    if (!p) return;
    var folded = p.classList.contains('is-folded');
    var b = p.querySelector('.cm-fold');
    if (b) {
      var t = b.getAttribute(folded ? 'data-t-unfold' : 'data-t-fold') || '';
      b.title = t; b.setAttribute('aria-label', t);
      b.innerHTML = '<i class="bi bi-chevron-double-' + (folded ? 'right' : 'left') + '"></i>';
      b.setAttribute('aria-expanded', folded ? 'false' : 'true');
    }
  }
  function setFolded(folded) {
    var p = pane();
    if (!p) return;
    p.classList.toggle('is-folded', folded);
    try { if (folded) localStorage.setItem(FOLD_KEY, '1'); else localStorage.removeItem(FOLD_KEY); } catch (e) {}
    syncFold();
    // Los gráficos y la hoja de datos se ajustan al nuevo ancho.
    setTimeout(function () {
      window.dispatchEvent(new Event('resize'));
      if (window.CometGrid) window.CometGrid.redraw();
    }, 30);
  }
  function restoreFold() {
    var saved = null;
    try { saved = localStorage.getItem(FOLD_KEY); } catch (e) {}
    var p = pane();
    if (p) p.classList.toggle('is-folded', saved === '1');
    syncFold();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', restoreFold); else restoreFold();
  if (window.jQuery) window.jQuery(document).on('shiny:value', function (ev) { if (ev.name === 'options_analysis') setTimeout(syncFold, 0); });
  // En la franja, el nombre del análisis aparece al pasar el ratón.
  document.addEventListener('mouseover', function (ev) {
    var head = ev.target.closest && ev.target.closest('.cm-stack-head');
    if (!head) return;
    if (!head.dataset.dragTitle) head.dataset.dragTitle = head.getAttribute('title') || '';
    head.title = isFolded() ? (head.getAttribute('data-name') || '') : head.dataset.dragTitle;
  });

  document.addEventListener('click', function (ev) {
    if (ev.target.closest('.cm-fold')) { setFolded(!isFolded()); return; }
    var dup = ev.target.closest('.cm-stack-dup');
    if (dup) { ev.stopPropagation(); send('duplicate_instance', { id: dup.getAttribute('data-id'), nonce: Math.random() }); return; }
    if (ev.target.closest('.cm-stack-actions')) return;
    var head = ev.target.closest('.cm-stack-head');
    if (!head) return;
    if (isFolded() && head.closest('.cm-options')) {
      // En la franja, un icono despliega el panel y abre ese análisis.
      setFolded(false);
      if (head.closest('.cm-stack-item').classList.contains('is-open')) return;
    }
    activate(head);
  });
  document.addEventListener('keydown', function (ev) {
    var head = ev.target.closest && ev.target.closest('.cm-stack-head');
    if (head && (ev.key === 'Enter' || ev.key === ' ')) {
      ev.preventDefault();
      if (isFolded() && head.closest('.cm-options')) {
        setFolded(false);
        if (head.closest('.cm-stack-item').classList.contains('is-open')) return;
      }
      activate(head);
    }
  });
})();

/* Cuadros de texto que se aplican al pulsar Intro o al salir ----------------- */
(function () {
  'use strict';
  function commit(el) {
    if (el.dataset.sent === el.value) return;
    el.dataset.sent = el.value;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(el.getAttribute('data-input'), el.value, { priority: 'event' });
  }
  document.addEventListener('change', function (ev) {
    if (ev.target.classList && ev.target.classList.contains('cm-deferred-text')) commit(ev.target);
  });
  document.addEventListener('keydown', function (ev) {
    if (ev.key === 'Enter' && ev.target.classList && ev.target.classList.contains('cm-deferred-text')) {
      if (ev.target.tagName === 'TEXTAREA' && !(ev.ctrlKey || ev.metaKey)) return;
      ev.preventDefault(); commit(ev.target);
    }
  });
  // Valor inicial ya aplicado (no se reenvía).
  var mark = function () {
    document.querySelectorAll('.cm-deferred-text:not([data-sent])').forEach(function (el) { el.dataset.sent = el.value; });
  };
  new MutationObserver(mark).observe(document.documentElement, { childList: true, subtree: true });
})();

/* Nombres de los análisis editables en el visor de resultados ---------------- */
(function () {
  'use strict';
  document.addEventListener('focusin', function (ev) {
    var h = ev.target.closest && ev.target.closest('.cm-result-title');
    if (h) h.dataset.before = h.textContent;
  });
  document.addEventListener('keydown', function (ev) {
    var h = ev.target.closest && ev.target.closest('.cm-result-title');
    if (!h) return;
    if (ev.key === 'Enter') { ev.preventDefault(); h.blur(); }
    if (ev.key === 'Escape') { h.textContent = h.dataset.before; h.blur(); }
  });
  document.addEventListener('focusout', function (ev) {
    var h = ev.target.closest && ev.target.closest('.cm-result-title');
    if (!h || h.textContent === h.dataset.before) return;
    var t = h.textContent.trim();
    if (!t) h.textContent = h.getAttribute('data-original');
    Shiny.setInputValue('rename_instance', { id: h.getAttribute('data-id'), title: t, nonce: Math.random() }, { priority: 'event' });
  });
  // Pegar solo texto.
  document.addEventListener('paste', function (ev) {
    var h = ev.target.closest && ev.target.closest('.cm-result-title');
    if (!h) return;
    ev.preventDefault();
    document.execCommand('insertText', false, (ev.clipboardData || window.clipboardData).getData('text').replace(/\s+/g, ' '));
  });
})();

/* Reordenar los análisis arrastrando sus cabeceras en el índice ------------- */
(function () {
  'use strict';
  var dragged = null;
  function clear() {
    document.querySelectorAll('.cm-stack-item.drop-before, .cm-stack-item.drop-after').forEach(function (el) {
      el.classList.remove('drop-before', 'drop-after');
    });
  }
  document.addEventListener('dragstart', function (ev) {
    var head = ev.target.closest && ev.target.closest('.cm-stack-head');
    if (!head) return;
    dragged = head.closest('.cm-stack-item');
    dragged.classList.add('is-dragging');
    ev.dataTransfer.effectAllowed = 'move';
    ev.dataTransfer.setData('text/plain', head.getAttribute('data-id'));
  });
  document.addEventListener('dragover', function (ev) {
    if (!dragged) return;
    var item = ev.target.closest && ev.target.closest('.cm-stack-item');
    if (!item || item === dragged || item.parentNode !== dragged.parentNode) return;
    ev.preventDefault();
    clear();
    var r = item.getBoundingClientRect();
    var head = item.querySelector('.cm-stack-head').getBoundingClientRect();
    // Antes o después según la mitad de la cabecera.
    item.classList.add(ev.clientY < head.top + head.height / 2 ? 'drop-before' : 'drop-after');
  });
  document.addEventListener('drop', function (ev) {
    if (!dragged) return;
    var item = ev.target.closest && ev.target.closest('.cm-stack-item');
    if (!item || item === dragged) return;
    ev.preventDefault();
    if (item.classList.contains('drop-before')) item.parentNode.insertBefore(dragged, item);
    else item.parentNode.insertBefore(dragged, item.nextSibling);
    var ids = [].map.call(dragged.parentNode.querySelectorAll(':scope > .cm-stack-item'), function (el) { return el.getAttribute('data-id'); });
    Shiny.setInputValue('reorder_instances', { ids: ids, nonce: Math.random() }, { priority: 'event' });
  });
  document.addEventListener('dragend', function () {
    clear();
    if (dragged) dragged.classList.remove('is-dragging');
    dragged = null;
  });
})();

/* Ayudas "?" de las opciones -------------------------------------------------- */
(function () {
  'use strict';
  var tip = null;
  function show(el) {
    hide();
    tip = document.createElement('div');
    tip.className = 'cm-tooltip';
    tip.textContent = el.getAttribute('data-tip');
    // Ejemplo opcional, en una línea aparte con letra de código.
    var ex = el.getAttribute('data-tip-example');
    if (ex) {
      var code = document.createElement('div');
      code.className = 'cm-tooltip-example';
      code.textContent = ex;
      tip.appendChild(code);
    }
    document.body.appendChild(tip);
    var r = el.getBoundingClientRect();
    var w = tip.offsetWidth, h = tip.offsetHeight;
    var left = Math.min(Math.max(8, r.left + r.width / 2 - w / 2), window.innerWidth - w - 8);
    var top = r.bottom + 8;
    if (top + h > window.innerHeight - 8) top = r.top - h - 8;
    tip.style.left = left + 'px'; tip.style.top = top + 'px';
  }
  function hide() { if (tip) { tip.remove(); tip = null; } }
  document.addEventListener('mouseover', function (ev) {
    var el = ev.target.closest && ev.target.closest('.cm-help-tip, [data-tip]');
    if (el) show(el);
  });
  document.addEventListener('mouseout', function (ev) {
    var el = ev.target.closest && ev.target.closest('.cm-help-tip, [data-tip]');
    if (el && !el.contains(ev.relatedTarget)) hide();
  });
  document.addEventListener('focusin', function (ev) {
    var el = ev.target.closest && ev.target.closest('.cm-help-tip');
    if (el) show(el);
  });
  document.addEventListener('focusout', hide);
  document.addEventListener('scroll', hide, true);
  // Pulsar el icono no marca la casilla ni abre el desplegable.
  document.addEventListener('click', function (ev) {
    if (ev.target.closest && ev.target.closest('.cm-help-tip')) { ev.preventDefault(); ev.stopPropagation(); }
  }, true);
})();

/* Plegar y desplegar análisis en el visor de resultados ---------------------- */
(function () {
  'use strict';
  // La cabecera entera pliega y despliega, como en el panel de opciones, salvo el
  // nombre (que se edita) y los botones.
  function headOf(ev) {
    var head = ev.target.closest && ev.target.closest('.cm-result > .cm-result-head');
    return head && !ev.target.closest('.cm-result-title, button') ? head : null;
  }
  // Pulsar junto al nombre no pone el cursor en él; si se estaba editando, ese
  // clic solo lo aplica (no pliega).
  var applied = false;
  document.addEventListener('mousedown', function (ev) {
    applied = false;
    if (ev.button !== 0 || !headOf(ev)) return;
    ev.preventDefault();
    var a = document.activeElement;
    if (a && a.classList.contains('cm-result-title')) { applied = true; a.blur(); }
  });
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.cm-collapse'), head = b ? null : headOf(ev);
    if (b) ev.stopPropagation();
    else if (head && applied) { applied = false; return; }
    else if (head) b = head.querySelector('.cm-collapse');
    if (!b) return;
    var r = b.closest('.cm-result');
    var collapsed = !r.classList.contains('is-collapsed');
    r.classList.toggle('is-collapsed', collapsed);
    b.setAttribute('aria-expanded', collapsed ? 'false' : 'true');
    Shiny.setInputValue('collapse_instance', { id: r.getAttribute('data-id'), collapsed: collapsed, nonce: Math.random() }, { priority: 'event' });
  }, true);
  // Al desplegar un análisis en el panel de opciones, su resultado se despliega
  // y queda a la vista.
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-expand-result', function (msg) {
      var r = document.querySelector('.cm-result[data-id="' + msg.id + '"]');
      if (!r) return;
      r.classList.remove('is-collapsed');
      var b = r.querySelector('.cm-collapse');
      if (b) b.setAttribute('aria-expanded', 'true');
      setTimeout(function () { r.scrollIntoView({ block: 'nearest', behavior: 'smooth' }); }, 60);
    });
  });
})();

/* Zoom de la interfaz y ajustes recordados -------------------------------------- */
(function () {
  'use strict';
  var KEY_ZOOM = 'comet.zoom', KEY_SETTINGS = 'comet.settings';
  function get(k) { try { return localStorage.getItem(k); } catch (e) { return null; } }
  function put(k, v) { try { localStorage.setItem(k, v); } catch (e) {} }
  var zoom = parseInt(get(KEY_ZOOM), 10);
  if (!(zoom >= 50 && zoom <= 200)) zoom = 100;
  function show() {
    document.querySelectorAll('.cm-zoom-value').forEach(function (el) { el.textContent = zoom + '\u00a0%'; });
    document.querySelectorAll('.cm-zoom-step').forEach(function (b) {
      var st = parseInt(b.getAttribute('data-step'), 10);
      b.disabled = (st < 0 && zoom <= 50) || (st > 0 && zoom >= 200);
    });
  }
  // Con zoom, 100vh no cambia: el alto de la ventana se da en las unidades
  // del zoom con la variable --cm-vh.
  function setVh() {
    document.documentElement.style.setProperty('--cm-vh', (window.innerHeight * 100 / zoom) + 'px');
  }
  window.addEventListener('resize', setVh);
  function apply() {
    document.documentElement.style.zoom = zoom === 100 ? '' : (zoom / 100);
    setVh();
    show();
    if (window.CometGrid && CometGrid.redraw) setTimeout(CometGrid.redraw, 50);
  }
  apply();
  // Letras del programa y de los resultados (R/fonts.R, ajustes ui_font y
  // plot_style$font). Se aplican ya con los ajustes guardados, sin esperar al
  // servidor, para que no cambien al arrancar.
  var UI_FONTS = {
    plex: '"IBM Plex Sans", system-ui, -apple-system, "Segoe UI", Roboto, sans-serif',
    atkinson: '"Atkinson Hyperlegible", system-ui, -apple-system, "Segoe UI", Roboto, sans-serif',
    source: '"Source Sans 3", system-ui, -apple-system, "Segoe UI", Roboto, sans-serif',
    system: 'system-ui, -apple-system, "Segoe UI", Roboto, sans-serif'
  };
  var RES_FONTS = {
    plex: '"IBM Plex Sans", Arial, Helvetica, sans-serif',
    sourceserif: '"Source Serif 4", "Times New Roman", Times, serif',
    sans: 'Arial, Helvetica, sans-serif',
    serif: '"Times New Roman", Times, serif',
    mono: 'ui-monospace, Consolas, "Courier New", monospace',
    Calibri: 'Calibri, Carlito, Arial, sans-serif',
    Georgia: 'Georgia, "Times New Roman", serif',
    Verdana: 'Verdana, Arial, sans-serif'
  };
  function applyFonts(ui, res) {
    var st = document.documentElement.style;
    if (UI_FONTS[ui]) st.setProperty('--cm-font-ui', UI_FONTS[ui]);
    if (RES_FONTS[res]) st.setProperty('--cm-font-res', RES_FONTS[res]);
  }
  // Tema claro u oscuro (ajuste ui_theme): Bootstrap y las variables de comet.css.
  function applyTheme(t) {
    document.documentElement.setAttribute('data-bs-theme', t === 'dark' ? 'dark' : 'light');
  }
  window.CometTheme = applyTheme;
  try {
    var savedFonts = JSON.parse(get(KEY_SETTINGS) || 'null');
    if (savedFonts) {
      applyFonts(savedFonts.ui_font, savedFonts.plot_style && savedFonts.plot_style.font);
      applyTheme(savedFonts.ui_theme);
    }
  } catch (e) { /* sin ajustes guardados */ }
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.cm-zoom-step');
    if (!b) return;
    zoom = Math.min(200, Math.max(50, zoom + parseInt(b.getAttribute('data-step'), 10)));
    put(KEY_ZOOM, String(zoom));
    apply();
    // Al llegar al límite, el botón se desactiva y pierde el foco: se lleva
    // al panel para que Escape lo siga cerrando.
    if (b.disabled) { var d = b.closest('.offcanvas'); if (d) d.focus(); }
  });
  new MutationObserver(function () {
    var el = document.querySelector('.cm-zoom-value');
    if (el && el.textContent !== zoom + '\u00a0%') show();
  }).observe(document.documentElement, { childList: true, subtree: true });
  // Zoom cambiado en la otra ventana (COMET o QUALIA).
  window.addEventListener('storage', function (ev) {
    var z = ev.key === KEY_ZOOM ? parseInt(ev.newValue, 10) : 0;
    if (z >= 50 && z <= 200 && z !== zoom) { zoom = z; apply(); }
  });
  document.addEventListener('DOMContentLoaded', function () {
    apply();
    Shiny.addCustomMessageHandler('store-settings', function (msg) { put(KEY_SETTINGS, JSON.stringify(msg)); });
    Shiny.addCustomMessageHandler('cm-fonts', function (msg) { applyFonts(msg.ui, msg.res); applyTheme(msg.theme); });
    $(document).on('shiny:connected', function () {
      var saved = null;
      try { saved = JSON.parse(get(KEY_SETTINGS) || 'null'); } catch (e) { saved = null; }
      Shiny.setInputValue('stored_settings', saved || {}, { priority: 'event' });
    });
  });
})();

/* Subescalas (nombre + ítems) ------------------------------------------------- */
(function () {
  'use strict';
  function parse(s) { try { return JSON.parse(s || '[]') || []; } catch (e) { return []; } }
  function letter(i) { return String.fromCharCode(97 + i); }

  function collect(box) {
    var out = [];
    box.querySelectorAll('.cm-subscale-row').forEach(function (row) {
      var sel = row.querySelector('select');
      var items = sel && sel.selectize ? sel.selectize.getValue() : [];
      out.push({ name: row.querySelector('.cm-subscale-name').value.trim(), items: items || [] });
    });
    return out;
  }
  function send(box) {
    var v = JSON.stringify(collect(box).filter(function (s) { return s.name || s.items.length; }));
    if (box.dataset.sent === v) return;
    box.dataset.sent = v;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(box.getAttribute('data-input'), v, { priority: 'event' });
  }
  // Un ítem puede estar en varias subescalas (o factores): todos se ofrecen en
  // todas, con las letras de las otras en las que ya está, y los que están en
  // varias se marcan.
  function refreshOptions(box) {
    var choices = box._choices || [];
    var rows = Array.prototype.slice.call(box.querySelectorAll('.cm-subscale-row select'));
    var usage = {};
    rows.forEach(function (o, i) {
      if (o.selectize) (o.selectize.getValue() || []).forEach(function (v) { (usage[v] = usage[v] || []).push(letter(i)); });
    });
    rows.forEach(function (sel, i) {
      var z = sel.selectize;
      if (!z) return;
      var mine = z.getValue() || [];
      mine.filter(function (v) { return choices.indexOf(v) < 0; }).forEach(function (v) { z.removeItem(v, true); });
      Object.keys(z.options).forEach(function (k) { if (choices.indexOf(k) < 0) z.removeOption(k, true); });
      choices.forEach(function (c) {
        var others = (usage[c] || []).filter(function (l) { return l !== letter(i); });
        var text = others.length ? c + ' (' + others.join(', ') + ')' : c;
        if (z.options[c]) { if (z.options[c].text !== text) z.updateOption(c, { value: c, text: text }); }
        else z.addOption({ value: c, text: text });
      });
      z.refreshOptions(false);
      z.$control.find('.item').each(function () {
        this.classList.toggle('cm-shared', (usage[this.getAttribute('data-value')] || []).length > 1);
      });
    });
    box.querySelectorAll('.cm-subscale-letter').forEach(function (el, i) { el.textContent = letter(i); });
    renderPool(box, usage);
    // En la lista general de variables, la letra de los grupos de cada ítem.
    // Solo el control principal (subescalas, factores o variables latentes),
    // no los de factores generales, de segundo orden u ocasiones.
    var panel = /_(factors|subscales)$/.test(box.getAttribute('data-input') || '') ? box.closest('.cm-stack-item') : null;
    if (panel) panel.querySelectorAll('.cm-varlist-item').forEach(function (li) {
      var u = usage[li.getAttribute('data-var')];
      if (u && u.length) li.setAttribute('data-groups', u.join(' ')); else li.removeAttribute('data-groups');
    });
  }
  // Ítems sin asignar: fichas que se marcan (clic, Ctrl, Mayús) y se arrastran
  // a un grupo (o a la zona de crear uno nuevo).
  function renderPool(box, usage) {
    var pool = box.querySelector('.cm-subscale-pool-items');
    if (!pool) return;
    var free = (box._choices || []).filter(function (c) { return !(usage[c] && usage[c].length); });
    box._sel = (box._sel || []).filter(function (v) { return free.indexOf(v) >= 0; });
    pool.innerHTML = '';
    free.forEach(function (v) {
      var c = document.createElement('span');
      c.className = 'cm-sub-chip' + (box._sel.indexOf(v) >= 0 ? ' is-selected' : '');
      c.setAttribute('data-v', v); c.textContent = v;
      pool.appendChild(c);
    });
    var t = box._texts || {};
    box.querySelector('.cm-subscale-pool-none').hidden = free.length > 0;
    box.querySelector('.cm-subscale-pool-none').textContent = t.none || '';
    box.querySelector('.cm-subscale-pool').hidden = !(box._choices || []).length;
  }
  function rowItems(row) { var z = row.querySelector('select').selectize; return z ? (z.getValue() || []).slice() : []; }
  function addTo(box, row, vars) {
    var z = row.querySelector('select').selectize;
    if (!z) return;
    vars.forEach(function (v) {
      if ((box._choices || []).indexOf(v) < 0) return;
      if (!z.options[v]) z.addOption({ value: v, text: v });
      z.addItem(v, true);
    });
    z.close(); z.blur();
    refreshOptions(box); send(box);
  }
  function removeFrom(box, row, vars) {
    var z = row.querySelector('select').selectize;
    if (!z) return;
    vars.forEach(function (v) { z.removeItem(v, true); });
    refreshOptions(box); send(box);
  }
  function newRow(box, vars, name) {
    var row = addRow(box, { name: name || '', items: [] });
    addTo(box, row, vars);
    return row;
  }
  // Agrupar por nombre: un grupo por cada prefijo común de los ítems sin
  // asignar (apo1, apo2… → «apo»), con dos ítems o más.
  function groupByName(box) {
    var free = Array.prototype.map.call(box.querySelectorAll('.cm-sub-chip'), function (c) { return c.getAttribute('data-v'); });
    var groups = {}, order = [];
    free.forEach(function (v) {
      var m = v.match(/^(.*?[A-Za-z\u00c0-\u017f])[_\-.]?\d+[A-Za-z]?$/);
      if (!m) return;
      if (!groups[m[1]]) { groups[m[1]] = []; order.push(m[1]); }
      groups[m[1]].push(v);
    });
    order = order.filter(function (k) { return groups[k].length > 1; });
    if (!order.length) { flash(box, (box._texts || {}).group_none); return; }
    order.forEach(function (k) { newRow(box, groups[k], k); });
  }
  function flash(box, text) {
    var el = box.querySelector('.cm-subscale-msg');
    el.textContent = text || ''; el.hidden = !text;
    clearTimeout(el._t); el._t = setTimeout(function () { el.hidden = true; }, 5000);
  }
  function addRow(box, s) {
    var row = document.createElement('div');
    row.className = 'cm-subscale-row';
    var tag = document.createElement('span');
    tag.className = 'cm-subscale-letter';
    var name = document.createElement('input');
    name.type = 'text'; name.className = 'form-control cm-subscale-name';
    name.placeholder = box.getAttribute('data-name-ph') || '';
    name.value = (s && s.name) || '';
    name.setAttribute('autocomplete', 'off');
    var sel = document.createElement('select');
    sel.multiple = true;
    var rm = document.createElement('button');
    rm.type = 'button'; rm.className = 'cm-subscale-remove';
    rm.title = box.getAttribute('data-remove') || '';
    rm.innerHTML = '<i class="bi bi-x-lg"></i>';
    var snd = document.createElement('button');
    snd.type = 'button'; snd.className = 'cm-subscale-send';
    snd.title = (box._texts || {}).send || '';
    snd.innerHTML = '<i class="bi bi-arrow-down-short"></i>';
    snd.addEventListener('click', function () {
      if (box._sel && box._sel.length) { var v = box._sel.slice(); box._sel = []; addTo(box, row, v); }
    });
    row.appendChild(tag); row.appendChild(snd); row.appendChild(name); row.appendChild(sel); row.appendChild(rm);
    box.querySelector('.cm-subscale-rows').appendChild(row);
    var items = (s && s.items) || [];
    $(sel).selectize({
      plugins: ['remove_button'], placeholder: box.getAttribute('data-items-ph') || '', hideSelected: false,
      options: items.map(function (v) { return { value: v, text: v }; }), items: items,
      onChange: function () { refreshOptions(box); send(box); },
      onDropdownOpen: function () { refreshOptions(box); }
    });
    name.addEventListener('change', function () { send(box); });
    name.addEventListener('keydown', function (ev) { if (ev.key === 'Enter') { ev.preventDefault(); send(box); } });
    rm.addEventListener('click', function () {
      if (sel.selectize) sel.selectize.destroy();
      row.remove(); refreshOptions(box); send(box);
    });
    return row;
  }
  function init(box) {
    box.dataset.ready = '1';
    try { box._texts = JSON.parse(box.getAttribute('data-texts') || '{}') || {}; } catch (e) { box._texts = {}; }
    var t = box._texts;
    var pool = document.createElement('div');
    pool.className = 'cm-subscale-pool';
    pool.innerHTML = '<div class="cm-subscale-pool-head"><span class="cm-subscale-pool-title"></span>' +
      '<button type="button" class="cm-subscale-group"><i class="bi bi-magic"></i> <span></span></button></div>' +
      '<div class="cm-subscale-pool-items"></div><div class="cm-subscale-pool-none"></div><div class="cm-subscale-msg" hidden></div>';
    pool.querySelector('.cm-subscale-pool-title').textContent = t.pool || '';
    pool.querySelector('.cm-subscale-group span').textContent = t.group || '';
    pool.querySelector('.cm-subscale-group').addEventListener('click', function () { groupByName(box); });
    box.insertBefore(pool, box.firstChild);
    var zone = document.createElement('div');
    zone.className = 'cm-subscale-new'; zone.textContent = t.drop || '';
    box.querySelector('.cm-subscale-rows').after(zone);
    box._choices = parse(box.getAttribute('data-choices'));
    var value = parse(box.getAttribute('data-value'));
    box.dataset.sent = JSON.stringify(value);
    value.forEach(function (s) { addRow(box, s); });
    refreshOptions(box);
    box.querySelector('.cm-subscale-add').addEventListener('click', function () {
      var row = addRow(box, null);
      refreshOptions(box);
      row.querySelector('.cm-subscale-name').focus();
    });
  }
  // Selección en las fichas sin asignar.
  document.addEventListener('click', function (ev) {
    var c = ev.target.closest && ev.target.closest('.cm-sub-chip');
    if (!c || c._dragged) { if (c) c._dragged = false; return; }
    var box = c.closest('.cm-subscales'), v = c.getAttribute('data-v');
    var all = Array.prototype.map.call(box.querySelectorAll('.cm-sub-chip'), function (x) { return x.getAttribute('data-v'); });
    if (ev.shiftKey && box._anchor && all.indexOf(box._anchor) >= 0) {
      var a = all.indexOf(box._anchor), b = all.indexOf(v);
      box._sel = all.slice(Math.min(a, b), Math.max(a, b) + 1);
    } else if (ev.ctrlKey || ev.metaKey) {
      var i = box._sel.indexOf(v);
      if (i >= 0) box._sel.splice(i, 1); else box._sel.push(v);
      box._anchor = v;
    } else { box._sel = box._sel.length === 1 && box._sel[0] === v ? [] : [v]; box._anchor = v; }
    box.querySelectorAll('.cm-sub-chip').forEach(function (x) { x.classList.toggle('is-selected', box._sel.indexOf(x.getAttribute('data-v')) >= 0); });
  });
  // Arrastre: desde las fichas sin asignar o desde los ítems de un grupo
  // (los marcados en él con Ctrl o Mayús, o el pulsado). Al soltar en otro
  // grupo, se mueven (con Ctrl, se copian); en la zona nueva, crean un grupo;
  // en «Sin asignar», se quitan del grupo de origen.
  var sdrag = null;
  function subTarget(x, y, box) {
    var el = document.elementFromPoint(x, y);
    if (!el || el.closest('.cm-subscales') !== box) return null;
    var row = el.closest('.cm-subscale-row');
    if (row) return { row: row };
    if (el.closest('.cm-subscale-new')) return { fresh: true };
    if (el.closest('.cm-subscale-pool')) return { pool: true };
    return null;
  }
  function clearSub(box) {
    box.querySelectorAll('.is-drop').forEach(function (e) { e.classList.remove('is-drop'); });
  }
  document.addEventListener('pointerdown', function (ev) {
    if (ev.button !== 0) return;
    var chip = ev.target.closest && ev.target.closest('.cm-sub-chip');
    var item = !chip && ev.target.closest && ev.target.closest('.cm-subscale-row .selectize-input .item');
    if (!chip && !item) return;
    if (item && ev.target.closest('.remove')) return;
    var box = (chip || item).closest('.cm-subscales');
    var vars, row = null;
    if (chip) {
      var v = chip.getAttribute('data-v');
      vars = box._sel.indexOf(v) >= 0 ? box._sel.slice() : [v];
    } else {
      // Ítems de un grupo: Ctrl + clic marca o desmarca; Mayús + clic marca un
      // rango; se arrastran los marcados (o el pulsado). Supr quita los marcados.
      row = item.closest('.cm-subscale-row');
      var v2 = item.getAttribute('data-value');
      var its = Array.prototype.slice.call(row.querySelectorAll('.selectize-input .item'));
      if (ev.ctrlKey || ev.metaKey || ev.shiftKey) {
        ev.preventDefault(); ev.stopPropagation();
        if (ev.shiftKey && row._anchor) {
          var a = its.indexOf(row._anchor), b = its.indexOf(item);
          if (a >= 0) its.slice(Math.min(a, b), Math.max(a, b) + 1).forEach(function (x) { x.classList.add('cm-picked'); });
        } else { item.classList.toggle('cm-picked'); row._anchor = item; }
        box.querySelectorAll('.cm-subscale-row').forEach(function (r) {
          if (r !== row) r.querySelectorAll('.cm-picked').forEach(function (x) { x.classList.remove('cm-picked'); });
        });
        return;
      }
      if (!item.classList.contains('cm-picked')) {
        box.querySelectorAll('.cm-picked').forEach(function (x) { x.classList.remove('cm-picked'); });
        item.classList.add('cm-picked'); row._anchor = item;
      }
      vars = its.filter(function (x) { return x.classList.contains('cm-picked'); }).map(function (x) { return x.getAttribute('data-value'); });
    }
    sdrag = { box: box, row: row, vars: vars, x: ev.clientX, y: ev.clientY, el: chip || item };
  }, true);
  document.addEventListener('pointermove', function (ev) {
    if (!sdrag) return;
    if (!sdrag.on) {
      if (Math.abs(ev.clientX - sdrag.x) + Math.abs(ev.clientY - sdrag.y) < 6) return;
      sdrag.on = true;
      var g = document.createElement('div');
      g.className = 'cm-varlist-ghost';
      g.textContent = sdrag.vars.length > 3 ? sdrag.vars.slice(0, 3).join(', ') + ' \u2026 (' + sdrag.vars.length + ')' : sdrag.vars.join(', ');
      document.body.appendChild(g); sdrag.ghost = g;
      document.body.classList.add('cm-var-dragging');
    }
    sdrag.ghost.style.left = (ev.clientX + 12) + 'px'; sdrag.ghost.style.top = (ev.clientY + 8) + 'px';
    clearSub(sdrag.box);
    var tg = subTarget(ev.clientX, ev.clientY, sdrag.box);
    if (tg && tg.row && tg.row !== sdrag.row) tg.row.classList.add('is-drop');
    else if (tg && tg.fresh) sdrag.box.querySelector('.cm-subscale-new').classList.add('is-drop');
    else if (tg && tg.pool && sdrag.row) sdrag.box.querySelector('.cm-subscale-pool').classList.add('is-drop');
  });
  document.addEventListener('pointerup', function (ev) {
    if (!sdrag) return;
    var d = sdrag; sdrag = null;
    if (!d.on) return;
    d.el._dragged = true;
    if (d.ghost) d.ghost.remove();
    document.body.classList.remove('cm-var-dragging');
    clearSub(d.box);
    var tg = subTarget(ev.clientX, ev.clientY, d.box), copy = ev.ctrlKey || ev.metaKey;
    if (!tg) return;
    if (tg.row && tg.row !== d.row) {
      addTo(d.box, tg.row, d.vars);
      if (d.row && !copy) removeFrom(d.box, d.row, d.vars);
    } else if (tg.fresh) {
      if (d.row && !copy) removeFrom(d.box, d.row, d.vars);
      var nr = newRow(d.box, d.vars, '');
      nr.querySelector('.cm-subscale-name').focus();
    } else if (tg.pool && d.row) {
      removeFrom(d.box, d.row, d.vars);
    }
    d.box._sel = [];
    refreshOptions(d.box);
  }, true);
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Delete' && ev.key !== 'Backspace') return;
    var row = ev.target.closest && ev.target.closest('.cm-subscale-row');
    if (!row) return;
    var picked = Array.prototype.map.call(row.querySelectorAll('.selectize-input .item.cm-picked'), function (x) { return x.getAttribute('data-value'); });
    if (!picked.length) return;
    ev.preventDefault(); ev.stopPropagation();
    removeFrom(row.closest('.cm-subscales'), row, picked);
  }, true);
  // Desde la lista general de variables (varlist.js): soltar en un grupo o en
  // la zona de crear uno nuevo.
  window.CometSubscales = {
    target: function (x, y) {
      var el = document.elementFromPoint(x, y);
      var box = el && el.closest && el.closest('.cm-subscales');
      if (!box) return null;
      var tg = subTarget(x, y, box);
      if (!tg || tg.pool) return null;
      return { box: box, row: tg.row || null, el: tg.row || box.querySelector('.cm-subscale-new') };
    },
    drop: function (t, vars) {
      var ok = vars.filter(function (v) { return (t.box._choices || []).indexOf(v) >= 0; });
      if (!ok.length) return [];
      if (t.row) addTo(t.box, t.row, ok); else newRow(t.box, ok, '');
      return ok;
    },
    accepts: function (t, vars) { return vars.some(function (v) { return (t.box._choices || []).indexOf(v) >= 0; }); }
  };
  function scan() {
    if (!window.jQuery || !$.fn.selectize) return;
    document.querySelectorAll('.cm-subscales:not([data-ready])').forEach(init);
  }
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', function () {
    scan();
    Shiny.addCustomMessageHandler('subscales-choices', function (msg) {
      var box = document.querySelector('.cm-subscales[data-input="' + msg.id + '"]');
      if (!box) return;
      box._choices = msg.choices || [];
      refreshOptions(box);
      send(box);
    });
  });
})();

/* Indicador de "Calculando…" en la cabecera de cada análisis ------------------ */
// Con el cálculo en segundo plano llega también el texto del botón Cancelar.
(function () {
  'use strict';
  var timers = {}, texts = {}, cancels = {}, on = {};
  function el(id) { return document.querySelector('.cm-busy[data-id="' + id + '"]'); }
  function show(id) {
    var e = el(id);
    if (!e) return;
    e.classList.add('is-busy');
    if (texts[id]) e.querySelector('.cm-busy-text').textContent = texts[id];
    var b = e.querySelector('.cm-cancel');
    if (b) {
      if (cancels[id]) { b.textContent = cancels[id]; b.hidden = false; b.disabled = false; }
      else b.hidden = true;
    }
  }
  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('cm-busy', function (msg) {
      var id = msg.id;
      if (msg.on) {
        texts[id] = msg.text;
        cancels[id] = msg.cancel || null;
        if (on[id]) { show(id); return; }
        on[id] = true;
        // Solo si tarda: así no parpadea en los cálculos rápidos.
        timers[id] = setTimeout(function () { show(id); }, 400);
      } else {
        on[id] = false;
        clearTimeout(timers[id]);
        var e = el(id);
        if (e) e.classList.remove('is-busy');
      }
    });
  });
  document.addEventListener('click', function (ev) {
    var c = ev.target.closest('.cm-cancel');
    if (c) {
      c.disabled = true;
      Shiny.setInputValue('cm_cancel', { id: c.getAttribute('data-id'), t: Date.now() }, { priority: 'event' });
      return;
    }
    var r = ev.target.closest('.cm-rerun');
    if (r) {
      r.disabled = true;
      Shiny.setInputValue('cm_rerun', { id: r.getAttribute('data-id'), t: Date.now() }, { priority: 'event' });
    }
    var u = ev.target.closest('.cm-update');
    if (u) Shiny.setInputValue('cm_update', { id: u.getAttribute('data-id'), t: Date.now() }, { priority: 'event' });
  });
  // Resultados pendientes de actualizar (actualización automática desactivada).
  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('cm-stale', function (msg) {
      document.querySelectorAll('.cm-result[data-id="' + msg.id + '"]').forEach(function (el) {
        el.classList.toggle('is-stale', !!msg.on);
        var b = el.querySelector('.cm-update');
        if (b) b.hidden = !msg.on;
      });
    });
  });
})();

/* Opciones que se muestran u ocultan según lo elegido -------------------------- */
// El servidor calcula qué opciones, subgrupos y secciones no aplican (show_if)
// y envía sus claves; aquí solo se aplican, sin redibujar el panel, de modo
// que lo elegido en las opciones ocultas se conserva.
(function () {
  'use strict';
  document.addEventListener('DOMContentLoaded', function () {
    // Número automático de una caja numérica (se muestra mientras está vacía).
    Shiny.addCustomMessageHandler('cm-placeholder', function (msg) {
      var el = document.getElementById(msg.input);
      if (el) el.setAttribute('placeholder', msg.text || '');
    });
    Shiny.addCustomMessageHandler('cm-visibility', function (msg) {
      var body = document.querySelector('.cm-stack-item[data-id="' + msg.id + '"] .cm-options-body');
      if (!body) return;
      var hidden = {};
      (msg.hidden || []).forEach(function (k) { hidden[k] = true; });
      body.querySelectorAll('[data-cm-key]').forEach(function (el) {
        el.classList.toggle('cm-cond-hidden', !!hidden[el.getAttribute('data-cm-key')]);
      });
      if (window.CometLayout) window.CometLayout.body(body);
    });
  });
})();

/* Disposición de las opciones en dos columnas ------------------------------------ */
// Coloca las opciones visibles de cada sección y subgrupo: las casillas, por
// parejas; los campos (números, listas, elecciones, textos cortos), por parejas
// si los dos caben sin partirse; lo que queda solo en su fila ocupa todo el
// ancho, y las elecciones solas ponen sus alternativas en una línea si caben.
// Se rehace al dibujar el panel, al cambiar qué opciones se ven y al cambiar el
// ancho. Sin esto (o antes), vale la rejilla de comet.css.
(function () {
  'use strict';
  var GAP = 16, cv = document.createElement('canvas').getContext('2d');
  var CLASSES = ['cm-l-after', 'cm-l-left', 'cm-l-right', 'cm-l-full', 'cm-l-gap', 'cm-l-inline'];
  function rem() { return parseFloat(getComputedStyle(document.documentElement).fontSize) || 16; }
  function width(text, size, weight) {
    cv.font = (weight || 400) + ' ' + (size * rem()) + 'px "IBM Plex Sans", system-ui, sans-serif';
    return cv.measureText((text || '').replace(/\s+/g, ' ').trim()).width;
  }
  function has(el, c) { return el.classList.contains(c); }
  function kind(el) {
    if (has(el, 'cm-opt-check')) return 'check';
    if (has(el, 'cm-opt-number') || has(el, 'cm-opt-choice') || has(el, 'cm-opt-slider') || has(el, 'cm-opt-one')) return 'field';
    if (has(el, 'cm-opt-text') && !el.querySelector('textarea')) return 'field';
    return has(el, 'cm-opt-group') ? 'group' : 'wide';
  }
  function heading(el) {
    var l = el.querySelector('.control-label, .form-label');
    return l ? width(l.textContent, .8, 600) + (l.querySelector('.cm-help-tip') ? 19 : 0) : 0;
  }
  // Anchos de las alternativas de una elección con botones redondos.
  function radios(el) {
    return Array.prototype.map.call(el.querySelectorAll('.shiny-options-group label'), function (l) { return width(l.textContent, .84) + 25; });
  }
  // Ancho que pide un campo para no partirse.
  function need(el) {
    var w = heading(el), r = radios(el), s = el.querySelector('select');
    if (r.length) w = Math.max(w, Math.max.apply(null, r));
    if (s && has(el, 'cm-opt-choice')) {
      var texts = s.selectize ? Object.keys(s.selectize.options).map(function (k) { return s.selectize.options[k].label || s.selectize.options[k].text; })
        : Array.prototype.map.call(s.options, function (o) { return o.text; });
      // Las alternativas largas de una lista se leen al desplegarla (y se parten).
      texts.forEach(function (t) { w = Math.max(w, (width(t, .84) + 44) / 1.7); });
    }
    return w;
  }
  function put(el, where, gap) {
    CLASSES.forEach(function (c) { el.classList.remove(c); });
    el.classList.add('cm-l-' + where);
    if (gap) el.classList.add(gap === 'group' ? 'cm-l-after' : 'cm-l-gap');
  }
  function grid(box, W) {
    var col = (W - GAP) / 2, prev = null, i = 0;
    var els = Array.prototype.filter.call(box.children, function (el) {
      return (has(el, 'cm-opt') || has(el, 'cm-opt-group')) && !has(el, 'cm-cond-hidden');
    });
    // Una casilla cabe en media fila si su texto ocupa como mucho dos líneas.
    function half(el) {
      var max = col - 27, lines = 1, x = 0, sp = width('a a', .84) - 2 * width('a', .84);
      el.textContent.trim().split(/\s+/).map(function (w) { return width(w, .84); }).concat(el.querySelector('.cm-help-tip') ? [15] : []).forEach(function (w) {
        if (x && x + sp + w > max) { lines++; x = w; } else x += (x ? sp : 0) + w;
      });
      return lines <= 2;
    }
    while (i < els.length) {
      var a = els[i], b = els[i + 1], k = kind(a), gap = prev === 'group' ? 'group' : prev !== null && !(prev === 'check' && k === 'check');
      if (k === 'group') { put(a, 'full', false); prev = 'group'; i++; continue; }
      var pair = b && kind(b) === k && col > 120 &&
        (k === 'check' ? half(a) && half(b) : k === 'field' && need(a) <= col && need(b) <= col);
      if (pair) { put(a, 'left', gap); put(b, 'right', gap); i += 2; }
      else {
        // Un número solo no se estira: basta media fila.
        put(a, 'full', gap);
        var r = radios(a);
        if (r.length && r.reduce(function (s, x) { return s + x; }, 0) + 18 * (r.length - 1) <= W) a.classList.add('cm-l-inline');
        i++;
      }
      prev = k;
    }
  }
  function body(el) {
    // El ancho se calcula desde el panel, para que valga con la sección plegada.
    var st = getComputedStyle(el), W = el.clientWidth - parseFloat(st.paddingLeft) - parseFloat(st.paddingRight) - 22;
    if (!(W > 60)) return;
    el.querySelectorAll('.cm-opt-section-body, .cm-opt-section-body > .cm-opt-group > .cm-opt-group-body').forEach(function (box) { grid(box, W); });
  }
  function all() { document.querySelectorAll('.cm-options-body').forEach(body); }
  window.CometLayout = { body: body, all: all };
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(all);
  if (window.jQuery) jQuery(document).on('shiny:value', function (ev) { if (/^options_/.test(ev.name)) setTimeout(watch, 0); });
  var seen = window.ResizeObserver ? new ResizeObserver(function (es) {
    es.forEach(function (e) {
      var w = Math.round(e.contentRect.width);
      if (w && e.target._cmW !== w) { e.target._cmW = w; body(e.target); }
    });
  }) : null;
  function watch() {
    all();
    if (seen) { seen.disconnect(); document.querySelectorAll('.cm-options-body').forEach(function (el) { el._cmW = 0; seen.observe(el); }); }
  }
})();

/* Panel lateral de opciones y manual ------------------------------------------ */
(function () {
  'use strict';
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-cm-drawer-tab]');
    if (!b || !window.bootstrap) return;
    var tab = document.getElementById('cm-drawer-tab-' + b.getAttribute('data-cm-drawer-tab'));
    if (tab) bootstrap.Tab.getOrCreateInstance(tab).show();
    bootstrap.Offcanvas.getOrCreateInstance(document.getElementById('cm-drawer')).show();
  });
})();

/* Calcular, transformar y filtrar -------------------------------------------------- */
// Los botones con data-insert escriben su texto en el cuadro data-target, en
// la posición del cursor; el botón de quitar una regla avisa al servidor.
(function () {
  'use strict';
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest('.cm-insert');
    if (b) {
      var box = document.getElementById(b.getAttribute('data-target'));
      if (!box) return;
      var text = b.getAttribute('data-insert');
      var start = box.selectionStart !== undefined ? box.selectionStart : box.value.length;
      var end = box.selectionEnd !== undefined ? box.selectionEnd : box.value.length;
      // Con un paréntesis abierto, se cierra y el cursor queda dentro.
      var close = /\($/.test(text) && !/^ /.test(text) ? ')' : '';
      box.value = box.value.slice(0, start) + text + close + box.value.slice(end);
      var pos = start + text.length;
      box.focus();
      box.setSelectionRange(pos, pos);
      box.dispatchEvent(new Event('input', { bubbles: true }));
      box.dispatchEvent(new Event('change', { bubbles: true }));
      return;
    }
    var r = ev.target.closest('.cm-tf-remove-rule');
    if (r) Shiny.setInputValue('tf_remove_rule', { id: r.getAttribute('data-rule'), t: Date.now() }, { priority: 'event' });
    var g = ev.target.closest('.cm-rs-remove');
    if (g) Shiny.setInputValue('rs_remove', { id: g.getAttribute('data-set'), t: Date.now() }, { priority: 'event' });
    var f = ev.target.closest('.cm-frow-remove');
    if (f) Shiny.setInputValue('tf_remove_frow', { id: f.getAttribute('data-row'), t: Date.now() }, { priority: 'event' });
  });

  // Filas del filtro: etiquetas de valores de la variable elegida y, con
  // "es un valor perdido", sin caja de valor.
  function refreshRow(row) {
    if (!row) return;
    var box = row.closest('.cm-tf');
    var hints = {};
    try { hints = JSON.parse(box.getAttribute('data-hints') || '{}'); } catch (e) { hints = {}; }
    var v = row.querySelector('.cm-frow-var'), op = row.querySelector('.cm-frow-op');
    var val = row.querySelector('.cm-frow-value'), hint = row.querySelector('.cm-frow-hint');
    var noValue = op && (op.value === 'na' || op.value === 'not_na');
    if (val) { val.disabled = noValue; val.classList.toggle('is-disabled', noValue); }
    if (hint) hint.textContent = (!noValue && v && hints[v.value]) ? hints[v.value] : '';
  }
  document.addEventListener('change', function (ev) {
    if (ev.target.closest && (ev.target.closest('.cm-frow-var') || ev.target.closest('.cm-frow-op')))
      refreshRow(ev.target.closest('.cm-frow'));
  });
  $(document).on('shiny:value', function (ev) {
    if (ev.name !== 'tf_frows') return;
    setTimeout(function () { document.querySelectorAll('.cm-frow').forEach(refreshRow); }, 0);
  });
})();

/* Análisis y Visualización: espacio de trabajo común, cinta según la pestaña -- */
(function () {
  'use strict';
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-work-mode', function (msg) {
      var v = document.getElementById('cm-work-view');
      if (!v) return;
      v.classList.toggle('cm-mode-visual', msg.mode === 'visual');
      v.classList.toggle('cm-mode-analysis', msg.mode !== 'visual');
    });
  });
})();

/* Gráficos: cambiar el tamaño arrastrando la esquina -------------------------- */
(function () {
  'use strict';
  var drag = null;
  document.addEventListener('pointerdown', function (ev) {
    var h = ev.target.closest && ev.target.closest('.res-resize-handle');
    if (!h) return;
    var box = h.closest('.res-plot-box'), img = box && box.querySelector('img');
    var res = h.closest('[data-id]');
    if (!img || !res) return;
    ev.preventDefault();
    var r = img.getBoundingClientRect();
    var z = parseFloat(document.documentElement.style.zoom || '1') || 1;
    var fig = h.closest('figure');
    drag = { img: img, id: res.getAttribute('data-id'), x: ev.clientX, y: ev.clientY,
             w: r.width / z, h: r.height / z, z: z,
             index: fig && fig.getAttribute('data-plot-index'), title: fig && fig.getAttribute('data-plot-title') };
    img.style.maxWidth = 'none';
    img.style.width = drag.w + 'px'; img.style.height = drag.h + 'px';
    document.body.classList.add('cm-resizing');
    h.setPointerCapture && h.setPointerCapture(ev.pointerId);
  });
  document.addEventListener('pointermove', function (ev) {
    if (!drag) return;
    var w = Math.max(190, drag.w + (ev.clientX - drag.x) / drag.z);
    var h = Math.max(150, drag.h + (ev.clientY - drag.y) / drag.z);
    drag.img.style.width = w + 'px'; drag.img.style.height = h + 'px';
    drag.nw = w; drag.nh = h;
  });
  document.addEventListener('pointerup', function () {
    if (!drag) return;
    var d = drag; drag = null;
    document.body.classList.remove('cm-resizing');
    if (d.nw && window.Shiny) Shiny.setInputValue('plot_resize', { id: d.id, width: d.nw, height: d.nh, index: d.index,
                                                                   title: d.title || '', nonce: Date.now() },
                                                 { priority: 'event' });
  });
})();

/* Manual (R/manual.R) ----------------------------------------------------------------- */
(function () {
  'use strict';
  // Botones con data-cm-manual: el libro de la barra, el del panel de opciones
  // y el de cada análisis (con su id, para abrir su capítulo).
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-cm-manual]');
    if (b) {
      ev.preventDefault(); ev.stopPropagation();
      var dr = document.querySelector('.offcanvas.show');
      if (dr && window.bootstrap) bootstrap.Offcanvas.getOrCreateInstance(dr).hide();
      Shiny.setInputValue('open_manual', { analysis: b.getAttribute('data-cm-manual') || '', nonce: Math.random() }, { priority: 'event' });
      return;
    }
    // Enlaces entre capítulos del manual (#cap-<id>[#ancla]).
    var x = ev.target.closest && ev.target.closest('.cm-man a[href^="#cap-"]');
    if (x) {
      ev.preventDefault();
      Shiny.setInputValue('manual_chapter', { id: x.getAttribute('href').slice(5).split('#')[0], nonce: Math.random() }, { priority: 'event' });
      return;
    }
    var l = ev.target.closest && ev.target.closest('.cm-manual-link');
    if (l) Shiny.setInputValue('manual_chapter', { id: l.getAttribute('data-chapter'), nonce: Math.random() }, { priority: 'event' });
  }, true);
  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('cm-manual-top', function (msg) {
      var p = document.querySelector('.cm-manual-page');
      if (!p) return;
      var t = msg && msg.anchor ? document.getElementById(msg.anchor) : null;
      p.scrollTop = t ? t.getBoundingClientRect().top - p.getBoundingClientRect().top + p.scrollTop - 12 : 0;
    });
  });
})();

/* Estabilidad de la interfaz ------------------------------------------------------
 * La interfaz no se mueve sola: tras cualquier cambio, la posición de
 * desplazamiento y lo que está abierto quedan donde los dejó el usuario. */
(function () {
  'use strict';
  if (!window.jQuery) return;
  var $ = window.jQuery;

  // 1. Paneles que el servidor vuelve a dibujar: se conserva su desplazamiento.
  var PANES = {
    drawer_panel: function () { return document.querySelector('#drawer_panel .offcanvas-body'); },
    options_analysis: function () { return document.getElementById('pane-options-analysis'); },
    variable_panel: function () { return document.getElementById('pane-variable'); },
    results_analysis: function () { return document.querySelector('.cm-results'); }
  };
  var saved = {}, lastOpen = null;
  $(document).on('shiny:value', function (ev) {
    var get = PANES[ev.name];
    if (!get) return;
    var el = get();
    if (!el) return;
    saved[ev.name] = el.scrollTop;
    var restore = function () {
      var now = get();
      if (!now || saved[ev.name] === undefined) return;
      if (ev.name === 'results_analysis' && goto.id) return;
      now.scrollTop = saved[ev.name];
      // Si se ha abierto otro análisis en el índice, que se vea su cabecera.
      if (ev.name === 'options_analysis') {
        var open = now.querySelector('.cm-stack-item.is-open');
        var oid = open ? open.getAttribute('data-id') : null;
        if (open && oid !== lastOpen) open.querySelector('.cm-stack-head').scrollIntoView({ block: 'nearest' });
        lastOpen = oid;
      }
    };
    setTimeout(restore, 0);
    // El visor recibe el contenido de cada análisis poco después.
    if (ev.name === 'results_analysis') { keepUntil = Date.now() + 1500; keepTop = saved[ev.name]; }
  });
  var keepUntil = 0, keepTop = 0;

  // 2. Nuevo análisis: el visor va directamente a él (y se mantiene ahí
  // mientras llegan los resultados, salvo que el usuario se desplace).
  var goto = { id: null, until: 0 };
  function results() { return document.querySelector('.cm-results'); }
  function applyGoto() {
    if (!goto.id) return;
    if (Date.now() > goto.until) { goto.id = null; return; }
    var pane = results();
    var art = pane && pane.querySelector('.cm-result[data-id="' + goto.id + '"]');
    if (!art) return;
    art.dataset.seen = '1';
    // Si lo que hay desde el nuevo análisis hasta el final no llena el visor,
    // se añade justo el hueco necesario para que quede arriba; el hueco se va
    // quitando solo (spacerShrink) a medida que deja de hacer falta.
    var doc = pane.querySelector('.cm-document');
    if (doc) {
      var pad = parseFloat(doc.style.paddingBottom) || 0;
      var below = doc.getBoundingClientRect().bottom - pad - art.getBoundingClientRect().top;
      doc.style.paddingBottom = Math.max(0, pane.clientHeight - below - 16) + 'px';
    }
    var top = art.getBoundingClientRect().top - pane.getBoundingClientRect().top + pane.scrollTop - 8;
    pane.scrollTop = Math.max(0, top);
  }
  function cancelGoto() { goto.id = null; keepUntil = 0; }
  // El hueco del final solo se mantiene mientras se está viendo: nunca deja
  // espacio en blanco que no haga falta y nunca mueve lo que se ve.
  function spacerShrink() {
    var pane = results(), doc = pane && pane.querySelector('.cm-document');
    if (!doc) return;
    var pad = parseFloat(doc.style.paddingBottom) || 0;
    if (!pad) return;
    // Alto del contenido sin el hueco y parte de él que hace falta para que la
    // vista actual siga siendo posible.
    var content = doc.getBoundingClientRect().bottom - pad - pane.getBoundingClientRect().top + pane.scrollTop;
    var need = Math.max(0, pane.scrollTop + pane.clientHeight - Math.max(content, pane.clientHeight));
    if (need < pad) doc.style.paddingBottom = need ? need + 'px' : '';
  }
  document.addEventListener('scroll', function (ev) {
    if (ev.target && ev.target.classList && ev.target.classList.contains('cm-results') && !goto.id) spacerShrink();
  }, true);
  document.addEventListener('wheel', cancelGoto, { passive: true, capture: true });
  document.addEventListener('touchstart', cancelGoto, { passive: true, capture: true });
  document.addEventListener('keydown', function (ev) {
    if (/^(PageUp|PageDown|ArrowUp|ArrowDown|Home|End| )$/.test(ev.key)) cancelGoto();
  }, true);
  document.addEventListener('mousedown', function (ev) { if (ev.target === results()) cancelGoto(); }, true);
  // Al llegar el contenido de un análisis, lo que se está viendo no se mueve:
  // se toma como referencia el primer análisis visible y se mantiene su sitio.
  function anchorOf(pane) {
    var arts = pane.querySelectorAll('.cm-result'), top = pane.getBoundingClientRect().top;
    for (var i = 0; i < arts.length; i++) {
      var r = arts[i].getBoundingClientRect();
      if (r.bottom > top + 40) return { el: arts[i], off: r.top - top };
    }
    return null;
  }
  $(document).on('shiny:value', function (ev) {
    if (!/^res_/.test(ev.name) || goto.id) return;
    var pane = results();
    if (!pane) return;
    var a = anchorOf(pane);
    if (!a) return;
    var fix = function () {
      if (goto.id || !a.el.isConnected) return;
      var d = (a.el.getBoundingClientRect().top - pane.getBoundingClientRect().top) - a.off;
      if (Math.abs(d) >= 1) pane.scrollTop += d;
    };
    setTimeout(fix, 0);
    setTimeout(fix, 120);
  });
  $(document).on('shiny:value', function (ev) {
    if (!/^res_|^results_analysis$/.test(ev.name)) return;
    setTimeout(function () {
      if (goto.id) { applyGoto(); return; }
      spacerShrink();
      if (Date.now() < keepUntil) { var p = results(); if (p) p.scrollTop = keepTop; }
    }, 0);
  });
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-goto-result', function (msg) {
      goto.id = msg.id; goto.until = Date.now() + 4000; keepUntil = 0;
      setTimeout(applyGoto, 0);
    });
  });
  window.CometStability = {
    gotoPending: function () { return !!goto.id; },
    goto: function (id) { goto.id = id; goto.until = Date.now() + 2500; keepUntil = 0; setTimeout(applyGoto, 0); }
  };

  // 3. Desplegables de selección (selectize): mientras la lista está abierta,
  // no se mueve. Queda fija donde se abrió aunque la caja crezca al añadir
  // variables, sin relleno ni desplazamientos; la opción pulsada sigue bajo el
  // ratón. Las elegidas siguen en la lista, marcadas; pulsarlas otra vez las
  // quita.
  function patchSelectize() {
    var S = window.Selectize;
    if (!S || S.prototype.cmPatched) return;
    S.prototype.cmPatched = true;
    var origPos = S.prototype.positionDropdown;
    S.prototype.positionDropdown = function () {
      var self = this;
      if (self.isOpen && self.cmTop !== undefined && self.$dropdown) {
        var top = self.cmTop;
        origPos.apply(this, arguments);
        self.$dropdown.css({ top: top });
        return;
      }
      origPos.apply(this, arguments);
      if (self.isOpen && self.$dropdown) {
        self.cmTop = self.$dropdown.css('top');
        if (!self.cmPosReset) {
          self.cmPosReset = true;
          self.on('dropdown_close', function () { self.cmTop = undefined; });
        }
      }
    };
    var orig = S.prototype.onOptionSelect;
    S.prototype.onOptionSelect = function (e) {
      var self = this, dc = self.$dropdown_content;
      var target = e && e.currentTarget ? $(e.currentTarget) : null;
      var value = target ? target.attr('data-value') : undefined;
      var scroll = dc ? dc.scrollTop() : 0;
      // Selectize llama a esta función con mouseup y otra vez con click: el
      // segundo aviso de la misma pulsación no hace nada.
      var nowT = Date.now();
      if (e && e.type === 'click' && self.cmLast && self.cmLast.v === value && nowT - self.cmLast.t < 600) {
        if (e.preventDefault) { e.preventDefault(); e.stopPropagation(); }
        return;
      }
      if (e && e.type) self.cmLast = { v: value, t: nowT };
      var toggle = self.settings.mode === 'multi' && self.settings.hideSelected === false &&
        value !== undefined && self.items.indexOf(String(value)) !== -1;
      if (toggle) {
        if (e.preventDefault) { e.preventDefault(); e.stopPropagation(); }
        self.removeItem(value);
        self.refreshOptions(false);
      } else {
        orig.apply(this, arguments);
      }
      if (!dc || !self.isOpen) return;
      dc.stop(true, true);
      dc.scrollTop(scroll);
      var now = value !== undefined ? self.getOption(value) : null;
      if (now && now.length && !now.hasClass('active')) {
        if (self.$activeOption) self.$activeOption.removeClass('active');
        self.$activeOption = now.addClass('active');
      }
    };
  }
  // Selectize se carga con el primer control que lo usa: se parchea en cuanto
  // está disponible (y siempre antes de una pulsación).
  patchSelectize();
  document.addEventListener('DOMContentLoaded', patchSelectize);
  $(document).on('shiny:value shiny:bound', function () { setTimeout(patchSelectize, 0); });
  document.addEventListener('pointerdown', patchSelectize, true);

  // 4. Lista de variables: su altura se cambia arrastrando el borde inferior
  // (doble clic: altura inicial). Es la misma en todos los análisis y se
  // recuerda entre sesiones.
  var KEY_H = 'comet.varlist.height';
  function setHeight(px) {
    if (px) document.documentElement.style.setProperty('--cm-varlist-h', px + 'px');
    else document.documentElement.style.removeProperty('--cm-varlist-h');
    try { if (px) localStorage.setItem(KEY_H, String(px)); else localStorage.removeItem(KEY_H); } catch (e) { /* sin almacenamiento */ }
  }
  try { var h0 = parseInt(localStorage.getItem(KEY_H), 10); if (h0 > 0) document.documentElement.style.setProperty('--cm-varlist-h', h0 + 'px'); } catch (e) { /* nada */ }
  var drag = null;
  document.addEventListener('pointerdown', function (ev) {
    var g = ev.target.closest && ev.target.closest('.cm-varlist-grip');
    if (!g) return;
    var items = g.parentNode.querySelector('.cm-varlist-items');
    if (!items) return;
    ev.preventDefault();
    var z = parseFloat(document.documentElement.style.zoom || '1') || 1;
    drag = { y: ev.clientY, h: items.getBoundingClientRect().height / z, z: z, items: items };
    items.style.maxHeight = 'none';
    items.style.height = drag.h + 'px';
    document.body.classList.add('cm-resizing-v');
    if (g.setPointerCapture) g.setPointerCapture(ev.pointerId);
  });
  document.addEventListener('pointermove', function (ev) {
    if (!drag) return;
    var h = Math.max(60, Math.min(window.innerHeight * 0.75 / drag.z, drag.h + (ev.clientY - drag.y) / drag.z));
    drag.items.style.height = h + 'px';
    drag.nh = Math.round(h);
  });
  document.addEventListener('pointerup', function () {
    if (!drag) return;
    var d = drag; drag = null;
    document.body.classList.remove('cm-resizing-v');
    d.items.style.maxHeight = ''; d.items.style.height = '';
    if (d.nh) setHeight(d.nh);
  });
  document.addEventListener('dblclick', function (ev) {
    if (ev.target.closest && ev.target.closest('.cm-varlist-grip')) setHeight(null);
  });
})();

/* Ventana del manual: flotante y no modal ------------------------------------------
 * Siempre dentro de la ventana del programa; se mueve arrastrando la barra
 * superior, cambia de tamaño por los bordes y las esquinas, se maximiza con
 * doble clic en la barra y recuerda su posición y tamaño. */
(function () {
  'use strict';
  var KEY = 'comet.manual.geom', MARGIN = 8, MIN_W = 420, MIN_H = 280;
  function win() { return document.getElementById('cm-manual-win'); }
  function zoom() { return parseFloat(document.documentElement.style.zoom || '1') || 1; }
  function vw() { return window.innerWidth / zoom(); }
  function vh() { return window.innerHeight / zoom(); }
  function load() { try { return JSON.parse(localStorage.getItem(KEY) || 'null'); } catch (e) { return null; } }
  function store(g) { try { localStorage.setItem(KEY, JSON.stringify(g)); } catch (e) { /* sin almacenamiento */ } }
  function defaults() {
    // A la derecha, para leer mientras se marcan las opciones a la izquierda.
    var w = Math.min(900, Math.round(vw() * 0.58)), h = vh() - 2 * MARGIN - 48;
    return { x: vw() - w - 16, y: 48, w: w, h: h, max: false };
  }
  var geom = null;
  function clamp(g) {
    var W = vw(), H = vh();
    g.w = Math.max(Math.min(MIN_W, W - 2 * MARGIN), Math.min(g.w, W - 2 * MARGIN));
    g.h = Math.max(Math.min(MIN_H, H - 2 * MARGIN), Math.min(g.h, H - 2 * MARGIN));
    g.x = Math.min(Math.max(MARGIN, g.x), W - g.w - MARGIN);
    g.y = Math.min(Math.max(MARGIN, g.y), H - g.h - MARGIN);
    return g;
  }
  function apply() {
    var w = win();
    if (!w || !geom) return;
    if (geom.max) {
      w.classList.add('is-max');
      w.style.left = '0px'; w.style.top = '0px'; w.style.width = vw() + 'px'; w.style.height = vh() + 'px';
    } else {
      w.classList.remove('is-max');
      clamp(geom);
      w.style.left = geom.x + 'px'; w.style.top = geom.y + 'px';
      w.style.width = geom.w + 'px'; w.style.height = geom.h + 'px';
    }
  }
  function show() {
    var w = win();
    if (!w) return;
    if (!geom) geom = load() || defaults();
    w.hidden = false;
    apply();
  }
  function hide() { var w = win(); if (w) w.hidden = true; }
  window.CometManualWin = { show: show, hide: hide };

  var drag = null;
  document.addEventListener('pointerdown', function (ev) {
    var w = win();
    if (!w || w.hidden || !w.contains(ev.target) || ev.button !== 0) return;
    var edge = ev.target.closest('.cm-win-edge');
    var bar = ev.target.closest('.cm-manual-bar');
    if (!edge && (!bar || ev.target.closest('button'))) return;
    if (geom.max && !edge) return;
    ev.preventDefault();
    drag = { edge: edge ? edge.getAttribute('data-edge') : null, x: ev.clientX, y: ev.clientY,
             g: { x: geom.x, y: geom.y, w: geom.w, h: geom.h }, z: zoom() };
    document.body.classList.add('cm-win-dragging');
    (edge || bar).setPointerCapture && (edge || bar).setPointerCapture(ev.pointerId);
  });
  document.addEventListener('pointermove', function (ev) {
    if (!drag) return;
    var dx = (ev.clientX - drag.x) / drag.z, dy = (ev.clientY - drag.y) / drag.z, g0 = drag.g, e = drag.edge;
    var g = { x: g0.x, y: g0.y, w: g0.w, h: g0.h, max: false };
    if (!e) { g.x = g0.x + dx; g.y = g0.y + dy; }
    else {
      if (e.indexOf('e') >= 0) g.w = Math.max(MIN_W, Math.min(g0.w + dx, vw() - MARGIN - g0.x));
      if (e.indexOf('s') >= 0) g.h = Math.max(MIN_H, Math.min(g0.h + dy, vh() - MARGIN - g0.y));
      if (e.indexOf('w') >= 0) { var nx = Math.max(MARGIN, Math.min(g0.x + dx, g0.x + g0.w - MIN_W)); g.w = g0.w + (g0.x - nx); g.x = nx; }
      if (e.indexOf('n') >= 0) { var ny = Math.max(MARGIN, Math.min(g0.y + dy, g0.y + g0.h - MIN_H)); g.h = g0.h + (g0.y - ny); g.y = ny; }
    }
    geom = g; apply();
  });
  document.addEventListener('pointerup', function () {
    if (!drag) return;
    drag = null;
    document.body.classList.remove('cm-win-dragging');
    store(geom);
  });
  function toggleMax() { geom.max = !geom.max; apply(); store(geom); }
  document.addEventListener('dblclick', function (ev) {
    var w = win();
    if (w && !w.hidden && ev.target.closest && ev.target.closest('.cm-manual-bar') && !ev.target.closest('button')) toggleMax();
  });
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.cm-win-btn');
    if (!b || !win() || !win().contains(b)) return;
    if (b.getAttribute('data-win') === 'close') hide(); else toggleMax();
  });
  document.addEventListener('keydown', function (ev) {
    var w = win();
    if (ev.key === 'Escape' && w && !w.hidden && w.contains(document.activeElement)) hide();
  });
  window.addEventListener('resize', function () { if (win() && !win().hidden) apply(); });
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-manual-show', function (msg) { show(); });
  });
})();

/* Exportar resultados: «Todos» y «Ninguno» en la lista de análisis. */
document.addEventListener('click', function (ev) {
  var b = ev.target.closest && ev.target.closest('[data-export-all]');
  if (!b) return;
  var on = b.getAttribute('data-export-all') === '1';
  document.querySelectorAll('#export_ids input[type=checkbox]').forEach(function (c) { c.checked = on; });
  if (window.jQuery) jQuery('#export_ids input[type=checkbox]').first().trigger('change');
});


/* Proyectos: Guardar y Guardar como ---------------------------------------------------
 * Con Edge o Chrome, COMET escribe en el archivo que elige el usuario (ventana
 * de Windows para guardar y abrir): «Guardar como…» pregunta dónde; «Guardar»
 * (y Ctrl + S) sobrescribe el archivo del proyecto sin preguntar. Un proyecto
 * abierto con doble clic lo guarda el propio R en su archivo. Sin esa función
 * del navegador, el proyecto se descarga como antes. */
(function () {
  'use strict';
  var handle = null, pending = null, serverPath = false, name = null;
  var picker = typeof window.showSaveFilePicker === 'function';
  var TYPES = [{ description: 'Proyecto de COMET', accept: { 'application/octet-stream': ['.comet'] } }];
  function send(id, v) { if (window.Shiny) Shiny.setInputValue(id, v, { priority: 'event' }); }
  function href(id) { var a = document.getElementById(id); return a ? a.getAttribute('href') : ''; }
  function title() { document.title = name ? name + ' — COMET' : 'COMET'; }
  function fetchBlob(url) {
    return fetch(url, { credentials: 'same-origin' }).then(function (r) {
      if (!r.ok) throw new Error('HTTP ' + r.status);
      return r.blob();
    });
  }
  function writeTo(h, blob) {
    return h.createWritable().then(function (w) { return w.write(blob).then(function () { return w.close(); }); });
  }
  function saveAs() {
    var suggested = (name || document.body.getAttribute('data-project-name') || 'COMET') + '.comet';
    return window.showSaveFilePicker({ suggestedName: suggested, types: TYPES }).then(function (h) {
      return fetchBlob(href('save_project')).then(function (b) { return writeTo(h, b); }).then(function () {
        handle = h; serverPath = false;
        send('project_saved', { name: h.name, nonce: Date.now() });
      });
    });
  }
  function save(asNew) {
    if (!picker) { var a = document.getElementById('save_project'); if (a) a.click(); return Promise.resolve(true); }
    var p;
    if (!asNew && handle) {
      p = fetchBlob(href('save_project')).then(function (b) { return writeTo(handle, b); })
        .then(function () { send('project_saved', { name: handle.name, nonce: Date.now() }); });
    } else if (!asNew && serverPath) {
      send('save_in_place', Date.now()); return Promise.resolve(true);
    } else p = saveAs();
    return p.then(function () { return true; }, function (e) {
      if (e && e.name === 'AbortError') return false;    // se canceló la ventana
      send('project_save_failed', { message: String(e && e.message || e), nonce: Date.now() });
      return false;
    });
  }
  // Guarda y dice si se ha guardado: el servidor confirma que ya no hay cambios
  // pendientes. Lo usa el programa instalado al cerrar (installer/app/main.js).
  function saveAndTell() {
    var el = document.activeElement;
    if (el && /^(INPUT|TEXTAREA)$/.test(el.tagName)) el.blur();
    function wait(ms) { return new Promise(function (ok) { setTimeout(ok, ms); }); }
    return wait(400).then(function () { return save(false); }).then(function (ok) {
      if (!ok) return false;
      var t0 = Date.now();
      return (function again() {
        if (!window.CometDirty()) return true;
        return Date.now() - t0 > 60000 ? false : wait(200).then(again);
      })();
    });
  }
  // Guardar desde la ventana de QUALIA (`win`). La primera vez, el lugar se elige
  // allí y el acceso al archivo se envía aquí, donde queda ligado al proyecto.
  // `before()` espera a que llegue al servidor lo último que se ha escrito.
  var adopt = null;
  window.addEventListener('message', function (ev) {
    if (ev.origin !== location.origin || !adopt || ev.source !== adopt.win || !ev.data || !ev.data.cometHandle) return;
    var f = adopt.done; adopt = null; f(ev.data.cometHandle);
  });
  function saveFrom(win, before) {
    function tell(e) {
      if (e && e.name === 'AbortError') return;
      if (win && !win.closed && win.CometQuali) win.CometQuali.failed(String(e && e.message || e));
      send('project_save_failed', { message: String(e && e.message || e), nonce: Date.now() });
    }
    if (canSave() || !picker) {
      before().then(function () {
        save(false);
        // Sin acceso a archivos (Firefox), el proyecto se descarga: se dice dónde.
        if (!picker && win.CometQuali) win.CometQuali.downloaded((name || document.body.getAttribute('data-project-name') || 'COMET') + '.comet');
      }).catch(tell);
      return;
    }
    var suggested = (name || document.body.getAttribute('data-project-name') || 'COMET') + '.comet';
    win.showSaveFilePicker({ suggestedName: suggested, types: TYPES }).then(function (h) {
      return before().then(function () {
        return new Promise(function (ok) { adopt = { win: win, done: ok }; win.CometQuali.handOver(window, h); });
      });
    }).then(function (h) {
      return fetchBlob(href('save_project')).then(function (b) { return writeTo(h, b); }).then(function () {
        handle = h; serverPath = false;
        send('project_saved', { name: h.name, nonce: Date.now() });
      });
    }).catch(tell);
  }
  function open() {
    var input = document.getElementById('project_file');
    if (typeof window.showOpenFilePicker !== 'function' || !input || !window.DataTransfer) {
      if (input) { input.value = ''; input.click(); }
      return;
    }
    window.showOpenFilePicker({ types: TYPES, multiple: false }).then(function (hs) {
      var h = hs[0];
      return h.getFile().then(function (file) {
        // El archivo se sube como con el botón de siempre; se guarda el
        // acceso para que «Guardar» escriba en él.
        var dt = new DataTransfer();
        dt.items.add(file);
        input.files = dt.files;
        pending = h; handle = null; serverPath = false;
        input.dispatchEvent(new Event('change', { bubbles: true }));
      });
    }).catch(function () { /* cancelado */ });
  }
  document.addEventListener('keydown', function (ev) {
    if ((ev.ctrlKey || ev.metaKey) && !ev.altKey && (ev.key === 's' || ev.key === 'S')) {
      ev.preventDefault();
      if (window.CometQuali) { CometQuali.save(); return; }
      save(ev.shiftKey);
    }
  }, true);
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    // El servidor avisa del proyecto en uso: nombre, si R conoce su archivo
    // (abierto con doble clic) y si es otro proyecto (se olvida el acceso).
    Shiny.addCustomMessageHandler('cm-project', function (msg) {
      name = msg.name || null;
      if (msg.reset) { handle = msg.fromUpload && pending ? pending : null; pending = null; }
      serverPath = !!msg.hasPath;
      if (msg.suggested) document.body.setAttribute('data-project-name', msg.suggested);
      title();
    });
  });
  // ¿Se puede guardar sin preguntar dónde?
  function canSave() { return !!(handle || serverPath || (!picker && name)); }
  window.CometProject = { save: save, saveAndTell: saveAndTell, saveFrom: saveFrom, open: open, canSave: canSave };
})();

/* Exportar resultados: con Edge o Chrome, se pregunta dónde guardar el
   documento (si no, se descarga). */
document.addEventListener('click', function (ev) {
  var a = ev.target.closest && ev.target.closest('#export_file');
  if (!a || typeof window.showSaveFilePicker !== 'function') return;
  ev.preventDefault(); ev.stopPropagation();
  var fmt = (document.querySelector('input[name=export_format]:checked') || {}).value || 'docx';
  var types = {
    docx: [{ description: 'Word', accept: { 'application/vnd.openxmlformats-officedocument.wordprocessingml.document': ['.docx'] } }],
    pdf: [{ description: 'PDF', accept: { 'application/pdf': ['.pdf'] } }],
    html: [{ description: 'HTML', accept: { 'text/html': ['.html'] } }] };
  var base = document.body.getAttribute('data-project-name') || 'COMET';
  window.showSaveFilePicker({ suggestedName: base + '.' + fmt, types: types[fmt] }).then(function (h) {
    a.classList.add('disabled');
    return fetch(a.getAttribute('href'), { credentials: 'same-origin' }).then(function (r) {
      if (!r.ok) throw new Error('HTTP ' + r.status);
      return r.blob();
    }).then(function (b) {
      return h.createWritable().then(function (w) { return w.write(b).then(function () { return w.close(); }); });
    });
  }).catch(function (e) {
    if (e && e.name === 'AbortError') return;
    if (window.Shiny) Shiny.setInputValue('project_save_failed', { message: String(e && e.message || e), nonce: Date.now() }, { priority: 'event' });
  }).then(function () { a.classList.remove('disabled'); });
}, true);

/* Cambios sin guardar: al cerrar la ventana (o recargarla) con cambios desde el
 * último guardado, se pregunta antes de salir: el programa instalado, con su propio
 * mensaje (Guardar, No guardar, Cancelar); los navegadores, con el suyo. El servidor avisa de
 * si hay cambios (mensaje cm-dirty). */
(function () {
  'use strict';
  var dirty = false;
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-dirty', function (msg) { dirty = !!(msg && msg.dirty); });
  });
  window.addEventListener('beforeunload', function (e) {
    if (!dirty) return undefined;
    e.preventDefault();
    e.returnValue = '';
    return '';
  });
  window.CometDirty = function () { return dirty; };
})();

/* SEM: efectos y covarianzas, botón «Estimar» y diagrama interactivo ---------
 * - .cm-paths: tipo (efecto o covarianza), orígenes y destinos (varios) y
 *   «Añadir»; lista con buscador, quitar e igualar (misma letra = efectos que
 *   se estiman iguales). Envía su valor como JSON; el servidor lo normaliza
 *   y avisa con «paths-update» cuando cambian los papeles.
 * - .cm-estimate (o Ctrl + Intro en las opciones del análisis): sem_estimate.
 * - figure.res-sem: zonas sobre cada variable del diagrama; arrastrar de una
 *   a otra envía sem_edit (el servidor añade el efecto y recalcula). */
(function () {
  'use strict';
  function parse(x, d) { try { return JSON.parse(x); } catch (e) { return d; } }
  function arr(x) { return Array.isArray(x) ? x : (x == null ? [] : [x]); }
  function roleLists(r) {
    r = r || {};
    return { exo: arr(r.exo), med: arr(r.med), endo: arr(r.endo) };
  }
  function allVars(r) { return r.exo.concat(r.med, r.endo); }
  function allowed(r, from, to, type) {
    if (from === to) return false;
    if (type === 'cov') {
      // Entre dos exógenas o entre los residuos de dos mediadoras o endógenas.
      var dst = r.med.concat(r.endo);
      return (r.exo.indexOf(from) >= 0 && r.exo.indexOf(to) >= 0) || (dst.indexOf(from) >= 0 && dst.indexOf(to) >= 0);
    }
    // Efectos: entre dos variables cualesquiera del modelo; el papel se ajusta
    // solo (una exógena que recibe un efecto pasa a ser endógena).
    var all = allVars(r);
    return all.indexOf(from) >= 0 && all.indexOf(to) >= 0;
  }
  function isPair(t) { return t === 'cov' || t === 'nocov'; }
  function same(a, b) {
    if (isPair(a.type) && isPair(b.type)) {
      var x = arr(a.from)[0], y = arr(b.from)[0];
      return (x === y && a.to === b.to) || (x === b.to && a.to === y);
    }
    if (a.type !== b.type) return false;
    var fa = arr(a.from).join('\t'), fb = arr(b.from).join('\t');
    if (a.type === 'cov') return (fa === fb && a.to === b.to) || (fa === b.to && a.to === fb);
    if (arr(a.from).length === 2 && arr(b.from).length === 2) return arr(a.from).slice().sort().join('\t') === arr(b.from).slice().sort().join('\t') && a.to === b.to;
    return fa === fb && a.to === b.to;
  }
  function label(p) { return arr(p.from).join(' × ') + (p.type === 'cov' ? ' ↔ ' : ' → ') + p.to; }
  function send(box) {
    var v = JSON.stringify(box._value);
    if (box.dataset.sent === v) return;
    box.dataset.sent = v;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(box.getAttribute('data-input'), v, { priority: 'event' });
  }
  function setChoices(sel, values) {
    var z = sel.selectize;
    if (!z) return;
    // getValue() es una cadena en los desplegables simples (la moderadora).
    var cur = z.getValue() || [];
    if (!Array.isArray(cur)) cur = [cur];
    var keep = cur.filter(function (v) { return values.indexOf(v) >= 0; });
    z.clearOptions(true);
    values.forEach(function (v) { z.addOption({ value: v, text: v }); });
    z.refreshOptions(false);
    z.setValue(keep, true);
  }
  function refreshPick(box) {
    var r = box._roles, type = box._type;
    var from = allVars(r), to = allVars(r);
    setChoices(box._from, from);
    setChoices(box._to, to);
    setChoices(box._mod, allVars(r));
    box.querySelector('.cm-paths-pick').classList.toggle('is-int', type === 'int');
    box.querySelector('.cm-paths-pick').classList.toggle('is-disabled', !from.length || !to.length);
    box.querySelector('.cm-paths-needroles').hidden = !!(from.length && to.length) || box._value.length > 0;
  }
  // Covarianzas entre las exógenas: están por defecto (salvo las quitadas,
  // «nocov»); se ven en la lista y se quitan con ×.
  function exoPairs(box) {
    var ex = box._roles.exo, out = [];
    for (var i = 0; i < ex.length; i++) for (var j = i + 1; j < ex.length; j++) {
      var p = { from: [ex[i]], to: ex[j], type: 'cov', eq: '', auto: true };
      if (!box._value.some(function (q) { return same(p, q); })) out.push(p);
    }
    return out;
  }
  // Todas a la vez: quitarlas o volver a ponerlas (con dos o más parejas).
  function exoAll(box, on) {
    var t = box._texts, el = box.querySelector('.cm-paths-exo'), ex = box._roles.exo, total = ex.length * (ex.length - 1) / 2;
    el.hidden = total < 2;
    el.innerHTML = '';
    if (total < 2) return;
    var s = document.createElement('span');
    s.textContent = t.exoAll + ' ' + on + ' ' + t.of + ' ' + total;
    el.appendChild(s);
    function add(text, tip, fn) {
      var b = document.createElement('button');
      b.type = 'button'; b.textContent = text; if (tip) b.title = tip;
      b.addEventListener('click', function (ev) { ev.preventDefault(); fn(); box._selected = {}; renderList(box); send(box); });
      el.appendChild(b);
    }
    if (on) add(t.exoOff, t.exoOffTip, function () {
      exoPairs(box).forEach(function (p) { box._value.push({ from: p.from, to: p.to, type: 'nocov', eq: '' }); });
    });
    if (on < total) add(t.exoOn, '', function () {
      box._value = box._value.filter(function (p) { return p.type !== 'nocov'; });
    });
  }
  function renderList(box) {
    var t = box._texts, list = box.querySelector('.cm-paths-list');
    var q = (box.querySelector('.cm-paths-search').value || '').toLowerCase();
    list.innerHTML = '';
    var shown = 0, on = exoPairs(box);
    exoAll(box, on.length);
    on.forEach(function (p) {
      var text = label(p);
      if (q && text.toLowerCase().indexOf(q) < 0) return;
      shown++;
      var row = document.createElement('div');
      row.className = 'cm-paths-row is-cov is-default';
      var span = document.createElement('span');
      span.className = 'cm-paths-label';
      span.textContent = text;
      var tag = document.createElement('span');
      tag.className = 'cm-paths-default'; tag.textContent = t.byDefault || '';
      var rm = document.createElement('button');
      rm.type = 'button'; rm.className = 'cm-paths-remove'; rm.title = t.remove;
      rm.innerHTML = '<i class="bi bi-x-lg"></i>';
      rm.addEventListener('click', function (ev) {
        ev.preventDefault();
        box._value.push({ from: p.from, to: p.to, type: 'nocov', eq: '' });
        renderList(box); send(box);
      });
      row.appendChild(span); row.appendChild(tag); row.appendChild(rm);
      list.appendChild(row);
    });
    box._value.forEach(function (p, i) {
      if (p.type === 'nocov') return;
      var text = label(p);
      if (q && text.toLowerCase().indexOf(q) < 0) return;
      shown++;
      var row = document.createElement('label');
      row.className = 'cm-paths-row' + (p.type === 'cov' ? ' is-cov' : '');
      var cb = document.createElement('input');
      cb.type = 'checkbox'; cb.dataset.index = i;
      cb.checked = !!box._selected[i];
      cb.addEventListener('change', function () { box._selected[i] = cb.checked; updateActions(box); });
      var span = document.createElement('span');
      span.className = 'cm-paths-label';
      span.textContent = text;
      row.appendChild(cb); row.appendChild(span);
      if (p.geq && box._mg) {
        var ge = document.createElement('span');
        ge.className = 'cm-paths-geq-badge'; ge.textContent = '='; ge.title = t.geqbadge;
        row.appendChild(ge);
      }
      var rm = document.createElement('button');
      rm.type = 'button'; rm.className = 'cm-paths-remove'; rm.title = t.remove;
      rm.innerHTML = '<i class="bi bi-x-lg"></i>';
      rm.addEventListener('click', function (ev) {
        ev.preventDefault();
        box._value.splice(i, 1); box._selected = {};
        renderList(box); send(box);
      });
      row.appendChild(rm);
      list.appendChild(row);
    });
    var empty = box.querySelector('.cm-paths-empty');
    empty.textContent = (box._value.length || exoPairs(box).length) ? t.none : t.empty;
    empty.hidden = shown > 0;
    box.querySelector('.cm-paths-search').hidden = box._value.length < 6;
    updateActions(box);
  }
  function selectedReg(box) {
    return Object.keys(box._selected).filter(function (k) { return box._selected[k] && box._value[k] && box._value[k].type === 'reg'; })
      .map(Number);
  }
  function updateActions(box) {
    var sel = selectedReg(box);
    var gb = box.querySelector('.cm-paths-geq');
    gb.hidden = !box._mg; gb.disabled = !sel.length;
    box.querySelector('.cm-paths-group').hidden = !box._mg || !box._value.some(function (p) { return p.type === 'reg'; });
  }
  function init(box) {
    box.dataset.ready = '1';
    var t = box._texts = parse(box.getAttribute('data-texts'), {});
    box._value = parse(box.getAttribute('data-value'), []);
    box._roles = roleLists(parse(box.getAttribute('data-roles'), {}));
    box._type = 'reg'; box._selected = {};
    box.dataset.sent = JSON.stringify(box._value);
    box.innerHTML =
      '<div class="cm-paths-type" role="group">' +
        '<button type="button" class="is-on" data-type="reg"></button><button type="button" data-type="cov"></button>' +
        '<button type="button" data-type="int"></button></div>' +
      '<div class="cm-paths-pick"><select class="cm-paths-from" multiple></select><select class="cm-paths-mod"></select>' +
        '<select class="cm-paths-to" multiple></select>' +
        '<button type="button" class="btn btn-outline-secondary btn-sm cm-paths-add"></button></div>' +
      '<div class="cm-paths-needroles"></div>' +
      '<input type="search" class="form-control cm-paths-search" autocomplete="off" spellcheck="false">' +
      '<div class="cm-paths-actions cm-paths-exo" hidden></div>' +
      '<div class="cm-paths-list"></div><div class="cm-paths-empty"></div>' +
      '<div class="cm-paths-actions cm-paths-group"><button type="button" class="cm-paths-geq"></button></div>';
    var btns = box.querySelectorAll('.cm-paths-type button');
    btns[0].textContent = t.reg; btns[1].textContent = t.cov; btns[2].textContent = t['int'];
    box.querySelector('.cm-paths-add').innerHTML = '<i class="bi bi-plus-lg"></i> ' + t.add;
    box.querySelector('.cm-paths-needroles').textContent = t.needroles;
    box.querySelector('.cm-paths-search').placeholder = t.search;
    box.querySelector('.cm-paths-geq').textContent = t.geq;
    box._mg = box.getAttribute('data-multigroup') === 'true';
    box.querySelector('.cm-paths-geq').addEventListener('click', function () {
      var sel = selectedReg(box);
      var all = sel.every(function (i) { return box._value[i].geq; });
      sel.forEach(function (i) { box._value[i].geq = !all; });
      box._selected = {}; renderList(box); send(box);
    });
    box._from = box.querySelector('.cm-paths-from');
    box._to = box.querySelector('.cm-paths-to');
    $(box._from).selectize({ plugins: ['remove_button'], hideSelected: false, placeholder: t.from });
    $(box._to).selectize({ plugins: ['remove_button'], hideSelected: false, placeholder: t.to });
    box._mod = box.querySelector('.cm-paths-mod');
    $(box._mod).selectize({ placeholder: t.mod, allowEmptyOption: true });
    btns.forEach(function (b) {
      b.addEventListener('click', function () {
        box._type = b.getAttribute('data-type');
        btns.forEach(function (x) { x.classList.toggle('is-on', x === b); });
        box._to.selectize.settings.placeholder = box._type === 'cov' ? t['with'] : t.to;
        box._to.selectize.updatePlaceholder();
        refreshPick(box);
      });
    });
    box.querySelector('.cm-paths-add').addEventListener('click', function () {
      var from = box._from.selectize.getValue() || [], to = box._to.selectize.getValue() || [];
      var added = 0;
      function push(p) {
        if (box._value.some(function (q) { return same(p, q); })) return;
        box._value.push(p); added++;
      }
      var mod = box._type === 'int' ? box._mod.selectize.getValue() : '';
      if (box._type === 'int' && !mod) return;
      from.forEach(function (f) {
        to.forEach(function (d) {
          if (box._type === 'int') {
            // Interacción: con sus efectos principales (si faltan, se añaden).
            if (f === mod || d === mod || !allowed(box._roles, f, d, 'reg') || !allowed(box._roles, mod, d, 'reg')) return;
            push({ from: [f], to: d, type: 'reg', eq: '' });
            push({ from: [mod], to: d, type: 'reg', eq: '' });
            push({ from: [f, mod], to: d, type: 'reg', eq: '' });
            return;
          }
          if (!allowed(box._roles, f, d, box._type)) return;
          if (box._type === 'cov' && box._roles.exo.indexOf(f) >= 0 && box._roles.exo.indexOf(d) >= 0) {
            // Entre exógenas: volver a poner una covarianza quitada.
            var n0 = box._value.length;
            box._value = box._value.filter(function (q) { return !(q.type === 'nocov' && same({ from: [f], to: d, type: 'nocov' }, q)); });
            if (box._value.length < n0) added++;
            return;
          }
          push({ from: [f], to: d, type: box._type, eq: '' });
        });
      });
      box._to.selectize.clear(true);
      box._mod.selectize.clear(true);
      if (added) { renderList(box); send(box); }
    });
    box.querySelector('.cm-paths-search').addEventListener('input', function () { renderList(box); });
    refreshPick(box);
    renderList(box);
  }
  // Igualdades (.cm-eqs): lista de los parámetros del modelo con filtros por
  // tipo y buscador; los marcados se igualan con una letra o se liberan.
  function eqsSend(box) {
    var v = JSON.stringify(Object.keys(box._eq).map(function (k) { return { key: k, eq: box._eq[k] }; }));
    if (box.dataset.sent === v) return;
    box.dataset.sent = v;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(box.getAttribute('data-input'), v, { priority: 'event' });
  }
  function eqsSet(box, value, params) {
    box._eq = {};
    arr(value).forEach(function (x) { if (x && x.key && x.eq) box._eq[x.key] = x.eq; });
    if (params) box._params = arr(params);
    // Solo las igualdades de parámetros que siguen en el modelo.
    var keys = box._params.map(function (p) { return p.key; });
    Object.keys(box._eq).forEach(function (k) { if (keys.indexOf(k) < 0) delete box._eq[k]; });
    box._sel = {};
  }
  function eqsRender(box) {
    var t = box._texts, chips = box.querySelector('.cm-eqs-types'), list = box.querySelector('.cm-eqs-list');
    var types = []; box._params.forEach(function (p) { if (types.indexOf(p.type) < 0) types.push(p.type); });
    if (box._type !== 'all' && types.indexOf(box._type) < 0) box._type = 'all';
    chips.innerHTML = '';
    ['all'].concat(types).forEach(function (ty) {
      var b = document.createElement('button');
      b.type = 'button'; b.className = 'cm-eqs-chip' + (box._type === ty ? ' is-on' : '');
      b.textContent = ty === 'all' ? t.all : (t.types[ty] || ty);
      b.addEventListener('click', function () { box._type = ty; eqsRender(box); });
      chips.appendChild(b);
    });
    chips.hidden = !types.length;
    var q = (box.querySelector('.cm-eqs-search').value || '').toLowerCase();
    list.innerHTML = '';
    var shown = 0;
    box._params.forEach(function (p) {
      if (box._type !== 'all' && p.type !== box._type) return;
      if (q && p.label.toLowerCase().indexOf(q) < 0) return;
      shown++;
      var row = document.createElement('label');
      row.className = 'cm-paths-row';
      var cb = document.createElement('input');
      cb.type = 'checkbox'; cb.checked = !!box._sel[p.key];
      cb.addEventListener('change', function () { box._sel[p.key] = cb.checked; eqsActions(box); });
      var span = document.createElement('span');
      span.className = 'cm-paths-label'; span.textContent = p.label;
      row.appendChild(cb); row.appendChild(span);
      if (box._type === 'all') {
        var ty = document.createElement('span');
        ty.className = 'cm-eqs-type'; ty.textContent = t.types[p.type] || p.type;
        row.appendChild(ty);
      }
      if (box._eq[p.key]) {
        var eq = document.createElement('span');
        eq.className = 'cm-paths-eq'; eq.textContent = box._eq[p.key];
        row.appendChild(eq);
      }
      list.appendChild(row);
    });
    var empty = box.querySelector('.cm-eqs-empty');
    empty.textContent = box._params.length ? t.none : t.empty;
    empty.hidden = shown > 0;
    box.querySelector('.cm-eqs-search').hidden = box._params.length < 8;
    eqsActions(box);
  }
  function eqsSelected(box) { return Object.keys(box._sel).filter(function (k) { return box._sel[k]; }); }
  function eqsType(box, k) { var p = box._params.filter(function (x) { return x.key === k; })[0]; return p ? p.type : null; }
  function eqsActions(box) {
    var sel = eqsSelected(box);
    var types = sel.map(function (k) { return eqsType(box, k); }).filter(function (x, i, a) { return a.indexOf(x) === i; });
    var eqb = box.querySelector('.cm-eqs-equal');
    eqb.disabled = sel.length < 2 || types.length > 1;
    eqb.title = types.length > 1 ? box._texts.mixed : '';
    box.querySelector('.cm-eqs-free').disabled = !sel.some(function (k) { return box._eq[k]; });
    box.querySelector('.cm-eqs-actions').hidden = !box._params.length;
  }
  function eqsInit(box) {
    box.dataset.ready = '1';
    var t = box._texts = parse(box.getAttribute('data-texts'), { types: {} });
    box._type = 'all';
    eqsSet(box, parse(box.getAttribute('data-value'), []), parse(box.getAttribute('data-params'), []));
    box.dataset.sent = JSON.stringify(Object.keys(box._eq).map(function (k) { return { key: k, eq: box._eq[k] }; }));
    box.innerHTML = '<div class="cm-eqs-types" role="group"></div>' +
      '<input type="search" class="form-control cm-eqs-search cm-paths-search" autocomplete="off" spellcheck="false">' +
      '<div class="cm-eqs-list cm-paths-list"></div><div class="cm-eqs-empty cm-paths-empty"></div>' +
      '<div class="cm-eqs-actions cm-paths-actions"><button type="button" class="cm-eqs-equal"></button><button type="button" class="cm-eqs-free"></button></div>';
    box.querySelector('.cm-eqs-search').placeholder = t.search;
    box.querySelector('.cm-eqs-equal').textContent = t.equal;
    box.querySelector('.cm-eqs-free').textContent = t.unequal;
    box.querySelector('.cm-eqs-search').addEventListener('input', function () { eqsRender(box); });
    box.querySelector('.cm-eqs-equal').addEventListener('click', function () {
      var used = Object.keys(box._eq).map(function (k) { return box._eq[k]; }), l = 'z';
      for (var c = 97; c < 123; c++) { var x = String.fromCharCode(c); if (used.indexOf(x) < 0) { l = x; break; } }
      eqsSelected(box).forEach(function (k) { box._eq[k] = l; });
      box._sel = {}; eqsRender(box); eqsSend(box);
    });
    box.querySelector('.cm-eqs-free').addEventListener('click', function () {
      eqsSelected(box).forEach(function (k) { delete box._eq[k]; });
      box._sel = {}; eqsRender(box); eqsSend(box);
    });
    eqsRender(box);
  }
  function scan() {
    if (!window.jQuery || !$.fn.selectize) return;
    document.querySelectorAll('.cm-eqs:not([data-ready])').forEach(eqsInit);
    document.querySelectorAll('.cm-paths:not([data-ready])').forEach(init);
    document.querySelectorAll('figure.res-sem:not([data-ready])').forEach(initDiagram);
  }

  // Diagrama: zonas sobre las variables; arrastrar de una a otra crea un efecto.
  function initDiagram(fig) {
    fig.dataset.ready = '1';
    var info = parse(fig.getAttribute('data-sem'), null);
    var boxEl = fig.querySelector('.res-plot-box');
    if (!info || !boxEl) return;
    var es = (document.documentElement.lang || 'es').slice(0, 2) !== 'en';
    var layer = document.createElement('div');
    layer.className = 'cm-sem-layer';
    var svgNS = 'http://www.w3.org/2000/svg';
    var svg = document.createElementNS(svgNS, 'svg');
    svg.setAttribute('class', 'cm-sem-drag');
    var line = document.createElementNS(svgNS, 'line');
    svg.appendChild(line);
    layer.appendChild(svg);
    function hotZone(n, item) {
      var d = document.createElement('div');
      d.className = 'cm-sem-node' + (item ? ' is-item' : '');
      d.dataset.name = n.name;
      d.style.left = (100 * n.x) + '%'; d.style.top = (100 * n.y) + '%';
      d.style.width = (100 * n.w) + '%'; d.style.height = (100 * n.h) + '%';
      layer.appendChild(d);
    }
    arr(info.nodes).forEach(function (n) { hotZone(n, false); });
    // Indicadores: se pueden seleccionar y mover (no son origen ni destino de efectos).
    arr(info.items).forEach(function (n) { hotZone(n, true); });
    // Efecto resaltado al pasar con una moderadora; rectángulo de selección.
    var hiEdge = document.createElementNS(svgNS, 'line');
    hiEdge.setAttribute('class', 'cm-sem-edge-hi');
    hiEdge.style.display = 'none';
    svg.appendChild(hiEdge);
    var marquee = document.createElement('div');
    marquee.className = 'cm-sem-marquee';
    layer.appendChild(marquee);
    boxEl.appendChild(layer);
    // Modo: conectar (arrastrar crea un efecto) o mover (arrastrar coloca la variable).
    var bar = document.createElement('div');
    bar.className = 'cm-sem-tools';
    bar.innerHTML = '<button type="button" data-mode="link" class="is-on" title="' + (es ? 'Arrastrar de una variable a otra crea un efecto; dibujarlo otra vez lo quita' : 'Dragging from one variable to another creates an effect; drawing it again removes it') + '"><i class="bi bi-arrow-right"></i> ' + (es ? 'Conectar' : 'Connect') + '</button>' +
      '<button type="button" data-mode="cov" title="' + (es ? 'Arrastrar entre dos variables (o dos indicadores) pone o quita su correlaci\u00f3n' : 'Dragging between two variables (or two indicators) adds or removes their correlation') + '"><i class="bi bi-arrow-left-right"></i> ' + (es ? 'Correlacionar' : 'Correlate') + '</button>' +
      '<button type="button" data-mode="move" title="' + (es ? 'Arrastrar una variable la coloca; arrastrar el punto de un arco (covarianza o correlaci\u00f3n) lo acerca o lo aleja' : 'Dragging a variable places it; dragging the dot of an arc (covariance or correlation) brings it closer or moves it away') + '"><i class="bi bi-arrows-move"></i> ' + (es ? 'Mover' : 'Move') + '</button>' +
      (info.moved ? '<button type="button" data-mode="reset"><i class="bi bi-arrow-counterclockwise"></i> ' + (es ? 'Recolocar' : 'Reset layout') + '</button>' : '') +
      (typeof info.exo === 'string' ? '<span class="cm-sem-sep"></span><button type="button" data-mode="exo" class="' + (info.exo === 'faint' ? 'is-on' : '') + '" aria-pressed="' + (info.exo === 'faint') + '" title="' + (es ? 'Dibujar en gris las covarianzas entre las ex\u00f3genas (solo cambia el dibujo)' : 'Draw the covariances among the exogenous variables in grey (it only changes the drawing)') + '"><i class="bi bi-circle-half"></i> ' + (es ? 'Covarianzas tenues' : 'Faint covariances') + '</button>' : '') +
      '<span class="cm-sem-sep"></span>' +
      '<button type="button" data-mode="undo" title="' + (es ? 'Deshacer (Ctrl + Z)' : 'Undo (Ctrl + Z)') + '"><i class="bi bi-arrow-90deg-left"></i> ' + (es ? 'Deshacer' : 'Undo') + '</button>' +
      '<button type="button" data-mode="redo" title="' + (es ? 'Rehacer (Ctrl + Y)' : 'Redo (Ctrl + Y)') + '"><i class="bi bi-arrow-90deg-right"></i> ' + (es ? 'Rehacer' : 'Redo') + '</button>';
    boxEl.appendChild(bar);
    var res = fig.closest('.cm-result');
    // Estimar el modelo desde el propio diagrama (como el botón de las opciones).
    if (res) {
      var est = document.createElement('button');
      est.type = 'button';
      est.className = 'cm-estimate cm-sem-estimate';
      est.setAttribute('data-instance', res.getAttribute('data-id'));
      est.title = es ? 'Estimar el modelo (Ctrl + Intro)' : 'Estimate the model (Ctrl + Enter)';
      est.innerHTML = '<i class="bi bi-play-fill"></i> ' + (es ? 'Estimar' : 'Estimate');
      bar.appendChild(est);
    }
    var key = 'comet.semmode.' + (res ? res.getAttribute('data-id') : '');
    var mode = (window.sessionStorage && sessionStorage.getItem(key)) || 'link';
    function setMode(m) {
      mode = m;
      bar.querySelectorAll('[data-mode=link],[data-mode=cov],[data-mode=move]').forEach(function (b) { b.classList.toggle('is-on', b.getAttribute('data-mode') === m); });
      layer.classList.toggle('is-move', m === 'move');
      layer.classList.toggle('is-cov', m === 'cov');
      try { sessionStorage.setItem(key, m); } catch (e) { /* sin almacenamiento */ }
    }
    setMode(mode);
    bar.addEventListener('click', function (ev) {
      var b = ev.target.closest('button');
      if (!b) return;
      var m = b.getAttribute('data-mode');
      if (!m) return;
      if (m === 'reset') {
        if (res && window.Shiny) Shiny.setInputValue('sem_move', { id: res.getAttribute('data-id'), reset: true, nonce: Math.random() }, { priority: 'event' });
        return;
      }
      if (m === 'undo' || m === 'redo') { if (window.CometActions) CometActions.history(m); return; }
      if (m === 'exo') { if (rid && window.Shiny) Shiny.setInputValue('sem_exo', { id: rid, nonce: Math.random() }, { priority: 'event' }); return; }
      setMode(m);
    });
    var drag = null;
    var sel = {};               // nombres seleccionados (variables e indicadores)
    var psel = {};              // efectos, covarianzas y correlaciones seleccionados (por clave)
    var rid = res ? res.getAttribute('data-id') : null;
    // Lo seleccionable (picks): un tramo por efecto, covarianza o correlación.
    function pickAt(px, py) {
      var L = layer.getBoundingClientRect(), best = null, bd = 8;
      arr(info.picks).forEach(function (e) {
        var x1 = e.x1 * L.width, y1 = e.y1 * L.height, x2 = e.x2 * L.width, y2 = e.y2 * L.height;
        var dx = x2 - x1, dy = y2 - y1, len2 = dx * dx + dy * dy;
        var t = len2 < 1 ? 0 : Math.max(e.curve ? 0 : .12, Math.min(e.curve ? 1 : .88, ((px - x1) * dx + (py - y1) * dy) / len2));
        var d = Math.sqrt(Math.pow(px - (x1 + t * dx), 2) + Math.pow(py - (y1 + t * dy), 2));
        if (e.curve) d = Math.min(d, Math.sqrt(Math.pow(px - x2, 2) + Math.pow(py - y2, 2)) - 2);
        if (d < bd) { bd = d; best = e; }
      });
      return best;
    }
    var pickLayer = document.createElementNS(svgNS, 'g');
    svg.appendChild(pickLayer);
    // Modo Mover: un punto en el centro de cada arco (covarianza o correlación
    // entre errores); arrastrarlo acerca o aleja el arco (0.1.12).
    var bendLayer = document.createElementNS(svgNS, 'g');
    bendLayer.setAttribute('class', 'cm-sem-bends');
    svg.appendChild(bendLayer);
    function paintBends() {
      while (bendLayer.firstChild) bendLayer.removeChild(bendLayer.firstChild);
      var L = layer.getBoundingClientRect();
      arr(info.picks).forEach(function (e) {
        if (!e.curve) return;
        var c = document.createElementNS(svgNS, 'circle');
        c.setAttribute('cx', e.x2 * L.width); c.setAttribute('cy', e.y2 * L.height); c.setAttribute('r', 9);
        c.setAttribute('class', 'cm-sem-bend');
        c.dataset.key = e.key;
        bendLayer.appendChild(c);
      });
    }
    paintBends();
    if (window.ResizeObserver) new ResizeObserver(paintBends).observe(layer);
    function paintPicks() {
      while (pickLayer.firstChild) pickLayer.removeChild(pickLayer.firstChild);
      var L = layer.getBoundingClientRect();
      arr(info.picks).forEach(function (e) {
        if (!psel[e.key]) return;
        var el;
        if (e.curve) {
          el = document.createElementNS(svgNS, 'circle');
          el.setAttribute('cx', e.x2 * L.width); el.setAttribute('cy', e.y2 * L.height); el.setAttribute('r', 7);
        } else {
          el = document.createElementNS(svgNS, 'line');
          el.setAttribute('x1', e.x1 * L.width); el.setAttribute('y1', e.y1 * L.height);
          el.setAttribute('x2', e.x2 * L.width); el.setAttribute('y2', e.y2 * L.height);
        }
        el.setAttribute('class', 'cm-sem-pick');
        pickLayer.appendChild(el);
      });
    }
    function clearPicks() { psel = {}; paintPicks(); }
    function nodes() { return Array.prototype.slice.call(layer.querySelectorAll('.cm-sem-node')); }
    function nodeOf(name) { return nodes().filter(function (n) { return n.dataset.name === name; })[0]; }
    function paintSel() { nodes().forEach(function (n) { n.classList.toggle('is-selected', !!sel[n.dataset.name]); }); }
    function clearSel() { sel = {}; paintSel(); }
    function center(el) {
      var r = el.getBoundingClientRect(), L = layer.getBoundingClientRect();
      return [r.left - L.left + r.width / 2, r.top - L.top + r.height / 2];
    }
    // Efecto (flecha X -> Y) bajo el puntero, en su tramo central.
    function edgeAt(px, py) {
      var L = layer.getBoundingClientRect(), best = null, bd = 9;
      arr(info.edges).forEach(function (e) {
        var x1 = e.x1 * L.width, y1 = e.y1 * L.height, x2 = e.x2 * L.width, y2 = e.y2 * L.height;
        var dx = x2 - x1, dy = y2 - y1, len2 = dx * dx + dy * dy;
        if (len2 < 1) return;
        var t = ((px - x1) * dx + (py - y1) * dy) / len2;
        if (t < .15 || t > .85) return;
        var d = Math.sqrt(Math.pow(px - (x1 + t * dx), 2) + Math.pow(py - (y1 + t * dy), 2));
        if (d < bd) { bd = d; best = { e: e, x1: x1, y1: y1, x2: x2, y2: y2 }; }
      });
      return best;
    }
    function showEdge(h) {
      if (!h) { hiEdge.style.display = 'none'; return; }
      hiEdge.setAttribute('x1', h.x1); hiEdge.setAttribute('y1', h.y1);
      hiEdge.setAttribute('x2', h.x2); hiEdge.setAttribute('y2', h.y2);
      hiEdge.style.display = 'block';
    }
    function overlaps(n, r) {
      var b = n.getBoundingClientRect();
      return b.left < r.right && b.right > r.left && b.top < r.bottom && b.bottom > r.top;
    }
    layer.addEventListener('pointerdown', function (ev) {
      if (ev.button !== 0) return;
      var node = ev.target.closest('.cm-sem-node');
      var add = ev.ctrlKey || ev.metaKey || ev.shiftKey;
      ev.preventDefault();
      if (layer.focus) layer.focus({ preventScroll: true });
      if (!node && mode === 'move') {
        // Arco bajo el puntero: se arrastra su punto central.
        var Lb = layer.getBoundingClientRect(), pb = pickAt(ev.clientX - Lb.left, ev.clientY - Lb.top);
        if (pb && pb.curve) {
          var bx1 = pb.x1 * Lb.width, by1 = pb.y1 * Lb.height, bx2 = pb.x2 * Lb.width, by2 = pb.y2 * Lb.height;
          var blen = Math.sqrt(Math.pow(bx2 - bx1, 2) + Math.pow(by2 - by1, 2));
          if (blen > .5) {
            var dot = Array.prototype.slice.call(bendLayer.childNodes).filter(function (c) { return c.dataset.key === pb.key; })[0];
            drag = { kind: 'bend', key: pb.key, m: pb.m, x1: bx1, y1: by1, ux: (bx2 - bx1) / blen, uy: (by2 - by1) / blen, len: blen, ratio: 1, dot: dot };
            if (dot) dot.classList.add('is-active');
            layer.setPointerCapture(ev.pointerId);
            return;
          }
        }
      }
      if (!node && mode !== 'move') {
        // Clic en un efecto, covarianza o correlación: se selecciona (Supr lo quita).
        var Lp = layer.getBoundingClientRect(), pk = pickAt(ev.clientX - Lp.left, ev.clientY - Lp.top);
        if (pk) {
          if (!add) { psel = {}; clearSel(); }
          if (psel[pk.key]) delete psel[pk.key]; else psel[pk.key] = true;
          paintPicks();
          return;
        }
      }
      if (!add) clearPicks();
      if (!node) {
        // Zona vacía: rectángulo de selección (con Ctrl, se añade a la selección).
        var L = layer.getBoundingClientRect();
        drag = { kind: 'marquee', sx: ev.clientX, sy: ev.clientY, add: add, base: add ? Object.assign({}, sel) : {} , L: L };
        if (!add) clearSel();
        layer.setPointerCapture(ev.pointerId);
        return;
      }
      var name = node.dataset.name, isItem = node.classList.contains('is-item');
      if (add) {
        // Ctrl + clic: añade o quita de la selección.
        if (sel[name]) delete sel[name]; else sel[name] = true;
        paintSel();
        return;
      }
      if (!sel[name]) { sel = {}; sel[name] = true; paintSel(); }
      if (mode === 'move') {
        var group = nodes().filter(function (n) { return sel[n.dataset.name]; });
        // Al mover una latente, sus indicadores la acompañan (ya lo hace el dibujo).
        drag = { kind: 'move', group: group, sx: ev.clientX, sy: ev.clientY };
        group.forEach(function (n) { n.classList.add('is-source'); });
        layer.setPointerCapture(ev.pointerId);
        return;
      }
      if (isItem && mode !== 'cov') return;   // los indicadores no crean efectos (sí se correlacionan sus errores)
      var c = center(node);
      var sources = mode === 'cov' ? [name] : nodes().filter(function (n) { return sel[n.dataset.name] && !n.classList.contains('is-item'); })
        .map(function (n) { return n.dataset.name; });
      drag = { kind: 'link', from: node, sources: sources, x: c[0], y: c[1] };
      line.setAttribute('x1', c[0]); line.setAttribute('y1', c[1]);
      line.setAttribute('x2', c[0]); line.setAttribute('y2', c[1]);
      layer.classList.add('is-dragging');
      nodes().forEach(function (n) { if (sources.indexOf(n.dataset.name) >= 0) n.classList.add('is-source'); });
      layer.setPointerCapture(ev.pointerId);
    });
    layer.addEventListener('pointermove', function (ev) {
      if (!drag) return;
      if (drag.kind === 'marquee') {
        var L = drag.L;
        var x0 = Math.min(drag.sx, ev.clientX), x1 = Math.max(drag.sx, ev.clientX);
        var y0 = Math.min(drag.sy, ev.clientY), y1 = Math.max(drag.sy, ev.clientY);
        marquee.style.display = 'block';
        marquee.style.left = (x0 - L.left) + 'px'; marquee.style.top = (y0 - L.top) + 'px';
        marquee.style.width = (x1 - x0) + 'px'; marquee.style.height = (y1 - y0) + 'px';
        var r = { left: x0, right: x1, top: y0, bottom: y1 };
        nodes().forEach(function (n) { n.classList.toggle('is-marked', overlaps(n, r) || !!drag.base[n.dataset.name]); });
        return;
      }
      if (drag.kind === 'bend') {
        var Lm = layer.getBoundingClientRect(), qx = ev.clientX - Lm.left - drag.x1, qy = ev.clientY - Lm.top - drag.y1;
        // Distancia del puntero al centro de la cuerda, hacia fuera del arco (sin cambiar de lado).
        var dd = Math.max(drag.len * .1, qx * drag.ux + qy * drag.uy);
        drag.ratio = dd / drag.len;
        if (drag.dot) { drag.dot.setAttribute('cx', drag.x1 + drag.ux * dd); drag.dot.setAttribute('cy', drag.y1 + drag.uy * dd); }
        return;
      }
      if (drag.kind === 'move') {
        var t = 'translate(' + (ev.clientX - drag.sx) + 'px,' + (ev.clientY - drag.sy) + 'px)';
        drag.group.forEach(function (n) { n.style.transform = t; });
        return;
      }
      var Lr = layer.getBoundingClientRect(), px = ev.clientX - Lr.left, py = ev.clientY - Lr.top;
      line.setAttribute('x2', px); line.setAttribute('y2', py);
      nodes().forEach(function (n) { n.classList.remove('is-target'); });
      var under = document.elementsFromPoint(ev.clientX, ev.clientY).filter(function (e) {
        return e.classList && e.classList.contains('cm-sem-node') && (mode === 'cov' || !e.classList.contains('is-item')) &&
          drag.sources.indexOf(e.dataset.name) < 0 && layer.contains(e);
      })[0];
      drag.edge = null;
      if (under) { under.classList.add('is-target'); showEdge(null); return; }
      if (mode === 'cov') { showEdge(null); return; }
      // Sobre un efecto: las variables arrastradas lo moderan.
      var h = edgeAt(px, py);
      if (h && drag.sources.indexOf(h.e.from) < 0 && drag.sources.indexOf(h.e.to) < 0) { drag.edge = h.e; showEdge(h); }
      else showEdge(null);
    });
    function end(ev) {
      if (!drag) return;
      var d = drag; drag = null;
      layer.classList.remove('is-dragging');
      showEdge(null);
      if (d.kind === 'marquee') {
        marquee.style.display = 'none';
        var moved = Math.abs(ev.clientX - d.sx) > 3 || Math.abs(ev.clientY - d.sy) > 3;
        if (moved) {
          sel = Object.assign({}, d.base);
          nodes().forEach(function (n) { if (n.classList.contains('is-marked')) sel[n.dataset.name] = true; n.classList.remove('is-marked'); });
        } else if (!d.add) sel = {};
        paintSel();
        return;
      }
      if (d.kind === 'bend') {
        if (d.dot) d.dot.classList.remove('is-active');
        if (Math.abs(d.ratio - 1) > .03 && rid && window.Shiny)
          Shiny.setInputValue('sem_bend', { id: rid, key: d.key, ratio: d.ratio, base: d.m, nonce: Math.random() }, { priority: 'event' });
        else paintBends();
        return;
      }
      if (d.kind === 'move') {
        var L = layer.getBoundingClientRect();
        var fx = (ev.clientX - d.sx) / L.width, fy = (ev.clientY - d.sy) / L.height;
        d.group.forEach(function (n) { n.classList.remove('is-source'); });
        if ((Math.abs(fx) > .003 || Math.abs(fy) > .003) && rid && window.Shiny) {
          // Una latente y sus indicadores: basta mover la latente.
          var names = d.group.map(function (n) { return n.dataset.name; });
          var moves = names.filter(function (nm) {
            var k = nm.indexOf('::');
            return k < 0 || names.indexOf(nm.slice(0, k)) < 0;
          }).map(function (nm) { return { name: nm, dx: fx * (info.wcm || 0), dy: -fy * (info.hcm || 0) }; });
          Shiny.setInputValue('sem_move', { id: rid, moves: moves, nonce: Math.random() }, { priority: 'event' });
        } else d.group.forEach(function (n) { n.style.transform = ''; });
        return;
      }
      var target = layer.querySelector('.cm-sem-node.is-target');
      nodes().forEach(function (n) { n.classList.remove('is-target', 'is-source'); });
      if (!rid || !window.Shiny) return;
      if (target && mode === 'cov') {
        Shiny.setInputValue('sem_cov', { id: rid, a: d.sources[0], b: target.dataset.name, nonce: Math.random() }, { priority: 'event' });
      } else if (target) {
        Shiny.setInputValue('sem_edit', { id: rid, from: d.sources, to: target.dataset.name, nonce: Math.random() }, { priority: 'event' });
      } else if (d.edge) {
        Shiny.setInputValue('sem_edit', { id: rid, from: d.sources, x: d.edge.from, to: d.edge.to, nonce: Math.random() }, { priority: 'event' });
      }
    }
    layer.addEventListener('pointerup', end);
    layer.addEventListener('pointercancel', end);
    // Esc: quita la selección. Supr: quita lo seleccionado.
    layer.tabIndex = -1;
    layer.addEventListener('keydown', function (ev) {
      var k = ev.key;
      if (k === 'Escape') { clearSel(); clearPicks(); return; }
      if ((k === 'Delete' || k === 'Backspace') && Object.keys(psel).length && rid && window.Shiny) {
        ev.preventDefault();
        Shiny.setInputValue('sem_delete', { id: rid, keys: Object.keys(psel), nonce: Math.random() }, { priority: 'event' });
        clearPicks();
        return;
      }
    });
  }

  function estimate(id) {
    if (window.Shiny && id) Shiny.setInputValue('sem_estimate', { id: id, nonce: Math.random() }, { priority: 'event' });
  }
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest('.cm-estimate');
    if (b) estimate(b.getAttribute('data-instance'));
    var ac = ev.target.closest('.cm-option-action');
    if (ac && window.Shiny) Shiny.setInputValue('option_action', { id: ac.getAttribute('data-instance'), action: ac.getAttribute('data-action'),
                                                                 nonce: Math.random() }, { priority: 'event' });
    var im = ev.target.closest('.cm-sem-import');
    if (im && window.Shiny) Shiny.setInputValue('sem_import', { id: im.getAttribute('data-instance'), nonce: Math.random() }, { priority: 'event' });
  });
  // Ctrl + Intro estima un análisis con «Estimar» (SEM): el de las opciones o
  // los resultados donde está el foco o, si no, el análisis abierto en las
  // opciones. Los cuadros de texto de varias líneas se aplican antes (su
  // propio Ctrl + Intro).
  document.addEventListener('keydown', function (ev) {
    if (ev.key !== 'Enter' || !(ev.ctrlKey || ev.metaKey)) return;
    var a = document.activeElement, id = null;
    var item = a && a.closest && a.closest('.cm-stack-item');
    var resEl = a && a.closest && a.closest('.cm-result');
    if (item) id = item.getAttribute('data-id');
    else if (resEl) id = resEl.getAttribute('data-id');
    else {
      var open = document.querySelector('#pane-options-analysis .cm-stack-item.is-open');
      if (open) id = open.getAttribute('data-id');
    }
    if (!id || !document.querySelector('.cm-estimate[data-instance="' + id + '"]')) return;
    ev.preventDefault();
    setTimeout(function () { estimate(id); }, 60);
  });

  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', function () {
    scan();
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('eqs-update', function (msg) {
      var box = document.querySelector('.cm-eqs[data-input="' + msg.id + '"]');
      if (!box || !box._params) return;
      eqsSet(box, msg.value, msg.params);
      box.dataset.sent = JSON.stringify(Object.keys(box._eq).map(function (k) { return { key: k, eq: box._eq[k] }; }));
      eqsRender(box);
    });
    Shiny.addCustomMessageHandler('paths-update', function (msg) {
      var box = document.querySelector('.cm-paths[data-input="' + msg.id + '"]');
      if (!box || !box._value) return;
      box._roles = roleLists(msg.roles);
      box._mg = !!msg.multigroup;
      box._value = arr(msg.value).map(function (p) { return { from: arr(p.from), to: p.to, type: p.type, eq: p.eq || '', geq: !!p.geq }; });
      box._selected = {};
      box.dataset.sent = JSON.stringify(box._value);
      refreshPick(box);
      renderList(box);
    });
  });
})();

/* Barra superior: ir a la otra ventana, Deshacer, Rehacer y Guardar -----------
 * Los mismos botones en COMET y en QUALIA (header_actions_ui()). El servidor de
 * COMET avisa de si hay algo que deshacer (cm-history); en QUALIA lo hace
 * quali.js. Con el foco en un cuadro de texto escrito, Ctrl + Z es el del cuadro. */
(function () {
  'use strict';
  var can = { undo: false, redo: false };
  function paint() {
    ['undo', 'redo'].forEach(function (k) {
      document.querySelectorAll('[data-cm-do="' + k + '"]').forEach(function (b) { if (b.disabled === can[k]) b.disabled = !can[k]; });
    });
  }
  function history(dir) {
    if (window.CometQuali) { CometQuali.history(dir); return; }
    if (window.Shiny) Shiny.setInputValue('cm_history', { dir: dir, nonce: Math.random() }, { priority: 'event' });
  }
  window.CometActions = { set: function (undo, redo) { can.undo = !!undo; can.redo = !!redo; paint(); }, history: history };
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('[data-cm-do]');
    if (!b) return;
    var a = b.getAttribute('data-cm-do'), q = window.CometQuali;
    if (a === 'undo' || a === 'redo') history(a);
    else if (a === 'save') { if (q) q.save(); else CometProject.save(false); }
    else if (a === 'window') { if (q) q.toComet(); else window.CometToQuali(); }
  });
  document.addEventListener('keydown', function (ev) {
    if (window.CometQuali || !(ev.ctrlKey || ev.metaKey) || ev.altKey) return;
    var k = String(ev.key).toLowerCase();
    if (k !== 'z' && k !== 'y') return;
    var a = document.activeElement;
    if (a && (a.isContentEditable || a.closest('#cm-grid input, #cm-grid textarea') ||
              (/^(INPUT|TEXTAREA)$/.test(a.tagName) && !/^(checkbox|radio|button|range)$/.test(a.type) && a.value))) return;
    if (document.querySelector('.modal.show')) return;
    ev.preventDefault();
    history(k === 'y' || ev.shiftKey ? 'redo' : 'undo');
  });
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler('cm-history', function (msg) { CometActions.set(msg.undo, msg.redo); });
    // Los botones se dibujan de nuevo al cambiar de idioma.
    $(document).on('shiny:value', function (e) { if (e.name === 'header_actions') setTimeout(paint, 0); });
  });
})();

/* Atajos de teclado en un Mac: en los textos de ayuda y los botones, los suyos
 * (⌘Z, ⇧⌘Z, ⌘S) en lugar de los de Windows. */
(function () {
  'use strict';
  if (!/^(Mac|iPhone|iPad)/.test(navigator.platform || '')) return;
  var ATTRS = ['title', 'aria-label', 'data-tip'], TEXTS = '.dropdown-item, .cm-estimate-hint, .cm-subscales, .cm-varlist, .cq-help, .cq-hint';
  function mac(s) {
    return s.replace(/Ctrl \+ Y/g, '⇧⌘Z').replace(/Ctrl \+ ([A-Z])(?![a-z])/g, '⌘$1').replace(/Ctrl(?= \+)/g, '⌘').replace(/Ctrl(?! \(Cmd)/g, 'Cmd');
  }
  function attrs(el) {
    ATTRS.forEach(function (a) { var v = el.getAttribute(a); if (v && v.indexOf('Ctrl') >= 0) { var m = mac(v); if (m !== v) el.setAttribute(a, m); } });
  }
  function texts(el) {
    var w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT), n;
    while ((n = w.nextNode())) if (n.nodeValue.indexOf('Ctrl') >= 0) { var m = mac(n.nodeValue); if (m !== n.nodeValue) n.nodeValue = m; }
  }
  function fix(root) {
    if (root.nodeType !== 1) return;
    attrs(root);
    root.querySelectorAll('[title*="Ctrl"], [aria-label*="Ctrl"], [data-tip*="Ctrl"]').forEach(attrs);
    if (root.closest(TEXTS)) texts(root);
    root.querySelectorAll(TEXTS).forEach(texts);
  }
  document.addEventListener('DOMContentLoaded', function () {
    fix(document.body);
    new MutationObserver(function (ms) {
      ms.forEach(function (m) { if (m.type === 'attributes') attrs(m.target); else m.addedNodes.forEach(fix); });
    }).observe(document.body, { childList: true, subtree: true, attributes: true, attributeFilter: ATTRS });
  });
})();

// Capturas del manual (COMET y QUALIA): al pulsarlas, o con Intro, se ven a
// pantalla completa; se cierran con otro clic o con Esc.
(function () {
  'use strict';
  var box = null, last = null;
  function pic(el) { return el && el.closest ? el.closest('.cm-manual-page p > img') : null; }
  function close() { if (box) { box.remove(); box = null; if (last) last.focus(); } }
  function open(img) {
    last = img; box = document.createElement('div');
    box.className = 'cm-man-zoom'; box.setAttribute('role', 'dialog'); box.setAttribute('aria-modal', 'true'); box.setAttribute('aria-label', img.alt); box.tabIndex = -1;
    var big = document.createElement('img'); big.src = img.src; big.alt = img.alt; box.appendChild(big);
    document.body.appendChild(box); box.focus();
  }
  // Con el teclado se llega a ellas.
  new MutationObserver(function () {
    document.querySelectorAll('.cm-manual-page p > img:not([tabindex])').forEach(function (i) { i.tabIndex = 0; });
  }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('click', function (ev) {
    if (box) { ev.preventDefault(); ev.stopPropagation(); close(); return; }
    var p = pic(ev.target); if (p) open(p);
  }, true);
  document.addEventListener('keydown', function (ev) {
    if (box) { if (ev.key === 'Escape' || ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); ev.stopImmediatePropagation(); close(); } return; }
    if (ev.key === 'Enter') { var p = pic(ev.target); if (p) { ev.preventDefault(); ev.stopImmediatePropagation(); open(p); } }
  }, true);
})();

/* Modelos mixtos: tarjetas de los niveles (R/mixed_cards.R) --------------------- */
// Cada control cambia un registro {k, a, b, v} de la lista; se envía la lista
// completa y el servidor devuelve las tarjetas ya actualizadas.
(function () {
  'use strict';
  function records(box) { try { var v = JSON.parse(box.getAttribute('data-value') || '[]'); return Array.isArray(v) ? v : []; } catch (e) { return []; } }
  function put(list, r) {
    var pair = r.k === 'slope' || r.k === 'mod';
    list = list.filter(function (x) {
      if (x.k !== r.k) return true;
      if (r.k === 'mod') return !((x.a === r.a && x.b === r.b) || (x.a === r.b && x.b === r.a));
      return !(x.a === r.a && (!pair || x.b === r.b));
    });
    list.push(r); return list;
  }
  function commit(box, recs) {
    var list = records(box); recs.forEach(function (r) { list = put(list, r); });
    var json = JSON.stringify(list); box.setAttribute('data-value', json);
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(box.getAttribute('data-input'), json, { priority: 'event' });
  }
  document.addEventListener('change', function (ev) {
    var el = ev.target, box = el.closest && el.closest('.cm-mixed');
    if (!box || !el.hasAttribute('data-k')) return;
    ev.stopPropagation();
    var r = { k: el.getAttribute('data-k'), a: el.getAttribute('data-a'), b: el.getAttribute('data-b') || '', v: el.type === 'checkbox' ? el.checked : el.value };
    if (r.k === 'center' && r.v.indexOf('group:') === 0) { r.b = r.v.slice(6); r.v = 'group'; }
    commit(box, [r]);
  }, true);
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('.cm-mixed .cm-mx-act');
    if (!b) return;
    if (b.hasAttribute('data-open')) { if (window.Shiny) Shiny.setInputValue('ribbon_action', { action: b.getAttribute('data-open'), nonce: Date.now() }, { priority: 'event' }); return; }
    commit(b.closest('.cm-mixed'), JSON.parse(b.getAttribute('data-set')));
  });
  function key(el) { return ['data-k', 'data-a', 'data-b'].map(function (a) { return el.getAttribute(a) || ''; }).join('\r'); }
  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('mixed-update', function (msg) {
      var box = document.querySelector('.cm-mixed[data-input="' + msg.id + '"]');
      if (!box) return;
      box.setAttribute('data-value', msg.value);
      var act = document.activeElement, k = act && box.contains(act) && act.hasAttribute('data-k') ? key(act) : null;
      box.innerHTML = msg.html;
      if (k) Array.prototype.some.call(box.querySelectorAll('[data-k]'), function (e) { if (key(e) === k) { e.focus({ preventScroll: true }); return true; } return false; });
    });
  });
})();
