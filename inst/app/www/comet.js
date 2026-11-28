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
        return '<button type="button" class="cm-search-hit' + (it.available ? ' cm-new-analysis' : ' is-disabled') +
          '" data-analysis="' + it.id + '">' + path + '<strong>' + escapeHtml(it.title) + '</strong>' + soon + match + '</button>';
      }).join('');
    }
    box.hidden = false;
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
        var first = ev.target.parentNode.querySelector('.cm-search-hit.cm-new-analysis');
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

  // Clics ---------------------------------------------------------------------------
  document.addEventListener('click', function (ev) {
    var t = ev.target, el;

    if (!t.closest('.cm-search')) {
      document.querySelectorAll('.cm-search-results').forEach(function (b) { b.hidden = true; });
    }
    if ((el = t.closest('.cm-remove'))) {
      ev.stopPropagation();
      send('remove_instance', el.getAttribute('data-id'));
      return;
    }
    if ((el = t.closest('.cm-copy'))) {
      ev.stopPropagation();
      var label = el.textContent;
      var done = function () {
        el.textContent = el.getAttribute('data-done');
        setTimeout(function () { el.textContent = label; }, 1500);
      };
      var report = el.closest('.res-report');
      if (report) {
        // El informe APA se copia con formato (cursivas) para pegarlo en Word.
        var body = report.querySelector('.res-report-body');
        var html = body.innerHTML, text = body.innerText;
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
      var search = el.closest('.cm-search');
      if (search) { search.querySelector('input').value = ''; search.querySelector('.cm-search-results').hidden = true; }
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
      if (el.getAttribute('data-action') === 'open') {
        var f = document.getElementById('file');
        if (f) f.click();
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
