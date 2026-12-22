/* Ventana del análisis cualitativo (R/app_quali.R).
 * El servidor guarda el proyecto; aquí se dibuja y se envía cada cambio como
 * una operación (cq_op), que el servidor aplica y devuelve en cq-state.
 * Las posiciones de los segmentos se cuentan en caracteres (como en R), no en
 * unidades UTF-16: solo difieren si el texto tiene emojis o similares. */
(function () {
  'use strict';

  var T = {}, S = null, palette = [], statuses = [];
  var texts = {};                       // textos de los documentos ya recibidos
  var ui = {
    tab: 'docs', doc: null, code: null, view: 'codes', mode: 'code', labels: true, links: true, search: '', codeSearch: '',
    pending: null,                      // selección sin codificar {doc, start, end}
    seg: null,                          // segmento elegido
    linkFrom: null,                     // primer segmento de una relación
    editing: false, details: false, collapsed: {}, type: null
  };
  var AN = null, dsVars = [], calls = {}, callId = 0, goAfter = null;

  // Utilidades ------------------------------------------------------------------
  function $(id) { return document.getElementById(id); }
  function send(name, value) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' }); }
  function t(key, vars) {
    var s = T[key] === undefined ? key : T[key];
    if (vars) Object.keys(vars).forEach(function (k) { s = s.split('{' + k + '}').join(vars[k]); });
    return s;
  }
  function fold(s) { return String(s).toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, ''); }
  function zoom() { return parseFloat(document.documentElement.style.zoom) || 1; }
  function h(tag, attrs) {
    var el = document.createElement(tag), i;
    if (attrs) Object.keys(attrs).forEach(function (k) {
      var v = attrs[k];
      if (v === null || v === undefined || v === false) return;
      if (k === 'class') el.className = v;
      else if (k === 'style') el.style.cssText = v;
      else if (k.slice(0, 2) === 'on') el.addEventListener(k.slice(2), v);
      else if (k === 'value') el.value = v;
      else el.setAttribute(k, v === true ? '' : v);
    });
    for (i = 2; i < arguments.length; i++) append(el, arguments[i]);
    return el;
  }
  function append(el, c) {
    if (c === null || c === undefined || c === false) return;
    if (Array.isArray(c)) c.forEach(function (x) { append(el, x); });
    else el.appendChild(c.nodeType ? c : document.createTextNode(String(c)));
  }
  function icon(n) { return h('i', { class: 'bi bi-' + n, 'aria-hidden': 'true' }); }
  function btn(label, ic, fn, cls, tip) {
    return h('button', { type: 'button', class: 'btn btn-sm ' + (cls || 'btn-outline-secondary'), title: tip, onclick: fn }, ic ? icon(ic) : null, ic && label ? ' ' : null, label);
  }
  function mini(ic, tip, fn) { return h('button', { type: 'button', class: 'cm-mini', title: tip, 'aria-label': tip, onclick: function (e) { e.stopPropagation(); fn(e); } }, icon(ic)); }
  // Vuelve a dibujar un panel sin mover su desplazamiento.
  function redraw(el, build) {
    var top = el.scrollTop;
    keep(el, function () { el.textContent = ''; append(el, build()); });
    el.scrollTop = top;
  }
  // Ni quitar el foco del cuadro en el que se está escribiendo (con su texto).
  function keep(el, fn) {
    var a = document.activeElement, id = a && a.id && el.contains(a) ? a.id : null, v, p;
    if (id) { v = a.value; try { p = a.selectionStart; } catch (e) { p = null; } }
    fn();
    var b = id ? $(id) : null;
    if (!b) return;
    if (/^(INPUT|TEXTAREA)$/.test(b.tagName) && !/^(checkbox|radio|color)$/.test(b.type)) b.value = v;
    b.focus({ preventScroll: true });
    if (p !== null && p !== undefined) try { b.setSelectionRange(p, p); } catch (e) { /* tipo sin selección */ }
  }
  function alpha(hex, a) {
    var n = parseInt(hex.slice(1), 16);
    return 'rgba(' + (n >> 16) + ',' + ((n >> 8) & 255) + ',' + (n & 255) + ',' + a + ')';
  }

  // Operaciones -------------------------------------------------------------------
  function op(ops, done) {
    var c = ++callId;
    if (done) calls[c] = done;
    send('cq_op', { ops: Array.isArray(ops) ? ops : [ops], call: c });
  }
  function history(dir) { closePop(); ui.pending = null; send('cq_history', { dir: dir, nonce: Math.random() }); }

  // Acceso al estado ----------------------------------------------------------------
  function byId(list, id) { for (var i = 0; i < list.length; i++) if (list[i].id === id) return list[i]; return null; }
  function doc(id) { return S ? byId(S.docs, id) : null; }
  function code(id) { return S ? S.codeMap[id] : null; }
  function seg(id) { return S.segMap[id] || null; }
  function index() {
    S.codeMap = {}; S.codes.forEach(function (c) { S.codeMap[c.id] = c; c.segs = []; c.kids = 0; });
    S.codes.forEach(function (c) { if (c.parent && S.codeMap[c.parent]) S.codeMap[c.parent].kids++; });
    S.segMap = {}; S.segList = S.segments.id.map(function (id, i) {
      return (S.segMap[id] = { id: id, doc: S.segments.doc[i], start: S.segments.start[i], end: S.segments.end[i], memo: S.segments.memo[i], codes: [] });
    });
    S.codings.segment.forEach(function (s, i) {
      var c = S.codings.code[i], v = S.codings.value[i];
      if (!S.segMap[s] || !S.codeMap[c]) return;
      S.segMap[s].codes.push({ id: c, value: typeof v === 'number' ? v : null });
      S.codeMap[c].segs.push(s);
    });
    var ord = {}; S.codes.forEach(function (c, i) { ord[c.id] = i; });
    S.segList.forEach(function (s) { s.codes.sort(function (a, b) { return ord[a.id] - ord[b.id]; }); });
    S.linkList = S.links.id.map(function (id, i) { return { id: id, from: S.links.from[i], to: S.links.to[i], type: S.links.type[i], memo: S.links.memo[i] }; });
    S.typeMap = {}; S.types.forEach(function (x) { S.typeMap[x.id] = x; });
  }
  function docSegs(id) { return S.segList.filter(function (s) { return s.doc === id; }); }
  function descendants(id) {
    var out = [id];
    S.codes.forEach(function (c) { if (c.parent && out.indexOf(c.parent) >= 0) out.push(c.id); });
    return out;
  }
  function codeSegs(id) {
    var set = descendants(id), seen = {};
    return S.segList.filter(function (s) { return !seen[s.id] && s.codes.some(function (c) { return set.indexOf(c.id) >= 0; }) && (seen[s.id] = 1); });
  }
  function path(c) { var p = []; while (c) { p.unshift(c.name); c = c.parent ? code(c.parent) : null; } return p.join(' › '); }

  // Texto y posiciones ---------------------------------------------------------------
  function prepare(text) {
    var wide = /[\ud800-\udfff]/.test(text), map = null, i, cp = 0;
    if (wide) { map = []; for (i = 0; i < text.length;) { map.push(i); i += text.codePointAt(i) > 0xffff ? 2 : 1; } map.push(text.length); }
    return {
      raw: text, length: wide ? map.length - 1 : text.length,
      u: function (c) { return map ? map[c] : c; },                      // carácter -> posición en la cadena
      c: function (u) {                                                  // y al revés
        if (!map) return u;
        var lo = 0, hi = map.length - 1;
        while (lo < hi) { cp = (lo + hi) >> 1; if (map[cp] < u) lo = cp + 1; else hi = cp; }
        return lo;
      },
      slice: function (a, b) { return text.slice(this.u(a), this.u(b)); }
    };
  }
  function snippet(s, n) {
    var x = texts[s.doc];
    if (!x) { send('cq_open', { id: s.doc, nonce: Math.random() }); return '…'; }
    var z = x.slice(s.start, s.end).replace(/\s+/g, ' ');
    return z.length > n ? z.slice(0, n - 1) + '…' : z;
  }

  // Cabecera ----------------------------------------------------------------------------
  function drawTop() {
    $('cq-title').textContent = T._title || '';
    redraw($('cq-tabs'), function () {
      return [['docs', 'file-earmark-text'], ['codes', 'tags'], ['analysis', 'bar-chart-line']].map(function (x) {
        return h('button', { type: 'button', role: 'tab', class: 'cm-tab' + (ui.tab === x[0] ? ' is-active' : ''), 'aria-selected': ui.tab === x[0] ? 'true' : 'false',
          'data-cq-tab': x[0], onclick: function (e) { e.stopPropagation(); setTab(x[0]); } }, icon(x[1]), ' ', h('span', null, t('tab_' + x[0])));
      });
    });
    redraw($('cq-actions'), function () {
      function b(ic, tip, fn, off) { return h('button', { type: 'button', class: 'btn cm-iconbtn', title: tip, 'aria-label': tip, disabled: off, onclick: fn }, icon(ic)); }
      return [b('arrow-counterclockwise', t('undo') + ' (Ctrl + Z)', function () { history('undo'); }, !(S && S.undo)),
        b('arrow-clockwise', t('redo') + ' (Ctrl + Y)', function () { history('redo'); }, !(S && S.redo)),
        b('floppy', t('save') + ' (Ctrl + S)', save)];
    });
    if (S) $('cq-status').textContent = t('status_bar', { d: S.docs.length, c: S.codes.length, s: S.segList.length, l: S.linkList.length });
  }
  function setTab(tab) {
    ui.tab = tab; closePop();
    ['docs', 'codes', 'analysis'].forEach(function (x) { $('cq-view-' + x).classList.toggle('is-active', x === tab); });
    drawTop(); drawAll();
    // Shiny no calcula lo que no se ve: se le avisa de que la pestaña ha cambiado.
    if (window.jQuery) jQuery($('cq-view-analysis')).trigger(tab === 'analysis' ? 'shown' : 'hidden');
  }
  function save() { send('cq_save', { nonce: Math.random() }); }

  // Documentos: panel izquierdo --------------------------------------------------------------
  function pickFiles() { var f = document.querySelector('#cq_files'); if (f) { f.value = ''; f.click(); } }
  function statusDot(s) { return h('span', { class: 'cq-status cq-st-' + s, title: t('st_' + s) }); }
  function drawDocs() {
    redraw($('cq-docs-side'), function () {
      var q = fold(ui.search);
      var list = S.docs.filter(function (d) { return !q || fold(d.name + ' ' + d.participant).indexOf(q) >= 0; });
      return [
        h('div', { class: 'cq-side-head' },
          btn(t('import'), 'upload', pickFiles, 'btn-primary'), btn(t('paste'), 'clipboard-plus', pasteDialog),
          mini('journal-text', t('memo_project'), projectMemo)),
        S.docs.length > 5 ? h('input', { type: 'search', class: 'form-control form-control-sm cq-search', placeholder: t('search_docs'), 'aria-label': t('search_docs'),
          id: 'cq-doc-search', value: ui.search, oninput: function (e) { ui.search = e.target.value; drawDocs(); } }) : null,
        h('ul', { class: 'cq-doclist' }, list.map(function (d) {
          var n = docSegs(d.id).length;
          return h('li', null, h('button', { type: 'button', class: 'cq-doc' + (d.id === ui.doc ? ' is-active' : ''), 'data-doc': d.id, onclick: function () { openDoc(d.id); } },
            statusDot(d.status),
            h('span', { class: 'cq-doc-main' }, h('strong', null, d.name),
              h('small', null, [d.participant, d.words + ' ' + t('words'), n ? n + ' ' + t(n === 1 ? 'segment' : 'segments') : null].filter(Boolean).join(' · '))),
            d.memo ? h('span', { class: 'cq-has-memo', title: t('memo_doc') }, icon('sticky')) : null));
        })),
        S.docs.length ? h('div', { class: 'cq-legend' }, statuses.map(function (s) { return h('span', null, statusDot(s), t('st_' + s)); })) : null
      ];
    });
  }
  function openDoc(id) {
    if (ui.doc !== id) { ui.doc = id; ui.pending = null; ui.seg = null; ui.editing = false; closePop(); $('cq-docs-main')._top = 0; }
    drawDocs(); drawMain(); drawPanel();
  }

  // Documentos: visor ----------------------------------------------------------------------------
  function field(label, input, help) { return h('div', { class: 'cm-field' }, h('label', { for: input.id || null }, label, help ? tip(help) : null), input); }
  function tip(text) { return h('span', { class: 'cm-help-tip', tabindex: '0', role: 'img', 'data-tip': text, 'aria-label': text }, icon('question-circle')); }
  // Cuadros que se aplican al salir o con Intro.
  function textInput(id, value, apply, attrs) {
    var a = { type: 'text', class: 'form-control form-control-sm', id: id, value: value || '', autocomplete: 'off',
      onchange: function (e) { apply(e.target.value); }, onkeydown: function (e) { if (e.key === 'Enter') e.target.blur(); } };
    Object.keys(attrs || {}).forEach(function (k) { a[k] = attrs[k]; });
    return h('input', a);
  }
  function memoInput(id, value, apply, rows, ph) {
    return h('textarea', { class: 'form-control form-control-sm', id: id, rows: rows || 3, placeholder: ph === undefined ? t('memo_ph') : ph, value: value || '',
      onchange: function (e) { apply(e.target.value); } });
  }

  function drawMain() { keep($('cq-docs-main'), drawMainNow); }
  function drawMainNow() {
    var main = $('cq-docs-main'), scroller = main.querySelector('.cq-text-scroll');
    var top = main._top !== undefined ? main._top : (scroller ? scroller.scrollTop : 0);
    main._top = undefined;
    main.textContent = '';
    var d = doc(ui.doc);
    if (!d) {
      append(main, h('div', { class: 'cq-empty' }, icon(S.docs.length ? 'file-earmark-text' : 'chat-square-text'),
        S.docs.length ? h('p', null, t('choose_doc')) : [h('h2', null, t('empty_title')), h('p', null, t('empty_text')),
          h('div', { class: 'cq-empty-actions' }, btn(t('import'), 'upload', pickFiles, 'btn-primary'), btn(t('paste'), 'clipboard-plus', pasteDialog),
            S.codes.length ? null : btn(t('example'), 'book', function () { goAfter = 'first'; send('cq_example', { nonce: Math.random() }); }))]));
      return;
    }
    var locked = docSegs(d.id).length > 0;
    append(main, h('div', { class: 'cq-toolbar' },
      h('div', { class: 'cq-tool-title' }, h('strong', { title: d.name }, d.name),
        h('select', { class: 'form-select form-select-sm cq-status-select', 'aria-label': t('status'), onchange: function (e) { op({ type: 'doc_update', id: d.id, status: e.target.value }); } },
          statuses.map(function (s) { return h('option', { value: s, selected: s === d.status }, t('st_' + s)); })),
        statusDot(d.status),
        h('button', { type: 'button', class: 'btn btn-sm btn-link cq-details-btn' + (ui.details ? ' is-on' : ''), 'aria-expanded': ui.details ? 'true' : 'false',
          onclick: function () { ui.details = !ui.details; drawMain(); } }, icon('card-list'), ' ', t('doc_details'))),
      h('div', { class: 'cq-tools' },
        ui.editing ? [btn(t('edit_done'), 'check-lg', saveText, 'btn-primary'), btn(t('cancel'), null, function () { ui.editing = false; drawMain(); })] : [
          h('div', { class: 'cq-seg-btns', role: 'group' }, ['code', 'link'].map(function (m) {
            return h('button', { type: 'button', class: ui.mode === m ? 'is-on' : '', 'data-mode': m, title: t('mode_' + m + '_tip'), 'aria-pressed': ui.mode === m ? 'true' : 'false',
              onclick: function () { setMode(m); } }, icon(m === 'code' ? 'highlighter' : 'bezier2'), ' ', t('mode_' + m));
          })),
          toggle('labels', 'tag', 'show_labels'), toggle('links', 'share', 'show_links'),
          h('span', { class: 'cq-edit-wrap', title: locked ? t('edit_locked') : null },
            h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary', disabled: locked, onclick: function () { ui.editing = true; closePop(); drawMain(); } },
              icon('pencil'), ' ', t('edit_text')))])));
    if (ui.linkFrom) append(main, h('div', { class: 'cq-banner', role: 'status' }, icon('bezier2'), ' ', t('link_banner'), ' ', btn(t('cancel') + ' (Esc)', null, function () { ui.linkFrom = null; drawMain(); })));
    if (ui.details) append(main, detailsPanel(d));
    var x = texts[d.id];
    if (ui.editing) {
      var area = h('textarea', { class: 'form-control cq-edit', id: 'cq-edit', 'aria-label': t('edit_text') });
      area.value = x ? x.raw : '';
      append(main, area); area.focus(); area.setSelectionRange(0, 0);
      return;
    }
    var scroll = h('div', { class: 'cq-text-scroll' }), body = h('div', { class: 'cq-text mode-' + ui.mode + (ui.labels ? ' with-labels' : ''), id: 'cq-text' });
    append(scroll, body); append(main, scroll);
    if (!x || x.hash !== d.hash) { if (!x || x.asked !== d.hash) { send('cq_open', { id: d.id, nonce: Math.random() }); if (x) x.asked = d.hash; } }
    if (x) drawText(body, d, x);
    scroll.scrollTop = top;
    drawLinks();
  }
  function toggle(key, ic, label) {
    return h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary cq-toggle' + (ui[key] ? ' is-on' : ''), title: t(label + '_tip'), 'aria-pressed': ui[key] ? 'true' : 'false',
      onclick: function () { ui[key] = !ui[key]; drawMain(); } }, icon(ic), ' ', t(label));
  }
  function setMode(m) { ui.mode = m; ui.linkFrom = null; ui.pending = null; closePop(); drawMain(); drawPanel(); }
  function saveText() {
    var v = $('cq-edit').value, id = ui.doc;
    op({ type: 'doc_update', id: id, text: v }, function (ok) { if (ok) { ui.editing = false; drawMain(); } });
  }

  function detailsPanel(d) {
    return h('div', { class: 'cq-details' },
      h('div', { class: 'cq-details-grid' },
        field(t('name'), textInput('cq-d-name', d.name, function (v) { op({ type: 'doc_update', id: d.id, name: v }); })),
        field(t('participant'), textInput('cq-d-part', d.participant, function (v) { op({ type: 'doc_update', id: d.id, participant: v }); }), t('participant_help')),
        S.attributes.map(function (a) {
          return h('div', { class: 'cm-field' }, h('label', null, a.name, ' ', mini('x-lg', t('attr_delete'), function () { op({ type: 'attr_delete', name: a.name }); })),
            textInput('cq-a-' + d.id + '-' + a.name, d.attrs[a.name] || '', function (v) { op({ type: 'doc_attr', id: d.id, name: a.name, value: v }, function (ok) { if (!ok) drawMain(); }); },
              { inputmode: a.type === 'number' ? 'decimal' : null, 'aria-label': a.name, list: a.type === 'text' ? 'cq-dl-' + a.name : null }),
            a.type === 'text' ? h('datalist', { id: 'cq-dl-' + a.name }, uniq(S.docs.map(function (z) { return z.attrs[a.name]; })).map(function (v) { return h('option', { value: v }); })) : null);
        }),
        h('div', { class: 'cm-field cq-attr-add' }, h('label', null, t('attributes'), tip(t('attributes_help'))), btn(t('attr_add'), 'plus-lg', attrDialog))),
      field(t('memo_doc'), memoInput('cq-d-memo', d.memo, function (v) { op({ type: 'doc_update', id: d.id, memo: v }); }, 2)),
      h('div', { class: 'cq-details-foot' }, btn(t('doc_delete'), 'trash', function () {
        confirm(t('doc_delete'), t('doc_delete_ask', { n: docSegs(d.id).length }), t('delete'), function () { ui.doc = null; op({ type: 'doc_delete', id: d.id }); });
      }, 'btn-link cq-danger')));
  }
  function uniq(x) { return x.filter(function (v, i) { return v && x.indexOf(v) === i; }).sort(); }

  // Texto con los segmentos resaltados. Cada trozo (span[data-s]) lleva su
  // posición; las etiquetas no son texto seleccionable y no cuentan.
  function drawText(body, d, x) {
    var segs = docSegs(d.id).slice().sort(function (a, b) { return a.start - b.start || b.end - a.end; });
    var pend = ui.pending && ui.pending.doc === d.id ? ui.pending : null;
    var linked = {};
    S.linkList.forEach(function (l) { linked[l.from] = (linked[l.from] || 0) + 1; linked[l.to] = (linked[l.to] || 0) + 1; });
    var pos = 0, num = 0, frag = document.createDocumentFragment();
    x.raw.split('\n').forEach(function (line) {
      var a = x.c(pos), b = x.c(pos + line.length);
      pos += line.length + 1;
      var blank = !line.trim();
      if (!blank) num++;
      var p = h('p', { class: blank ? 'is-blank' : '', 'data-n': blank ? null : num });
      var here = segs.filter(function (s) { return s.start < b && s.end > a; });
      var cuts = [a, b];
      here.forEach(function (s) { cuts.push(Math.max(a, s.start), Math.min(b, s.end)); });
      if (pend) [pend.start, pend.end].forEach(function (c) { if (c > a && c < b) cuts.push(c); });
      cuts = cuts.filter(function (c, i) { return cuts.indexOf(c) === i; }).sort(function (m, n) { return m - n; });
      if (cuts.length === 1) cuts.push(cuts[0]);
      for (var i = 0; i < cuts.length - 1; i++) {
        var s0 = cuts[i], e0 = cuts[i + 1];
        var on = here.filter(function (s) { return s.start <= s0 && s.end >= e0 && e0 > s0; });
        var sp = h('span', { 'data-s': s0, 'data-e': e0 }, x.slice(s0, e0));
        if (on.length) paint(sp, on);
        if (pend && pend.start <= s0 && pend.end >= e0 && e0 > s0) sp.classList.add('cq-pending');
        p.appendChild(sp);
        // Al final de cada segmento: sus códigos, memo y relaciones.
        here.filter(function (s) { return s.end === e0 && e0 > s0; }).forEach(function (s) {
          var marks = [];
          if (ui.labels) s.codes.forEach(function (c) {
            var k = code(c.id);
            marks.push(h('span', { class: 'cq-tag', style: 'background:' + alpha(k.color, .22) + ';border-color:' + k.color }, k.name,
              k.levels.length ? h('b', null, ' ' + (c.value ? k.levels[c.value - 1] : '?')) : null));
          });
          if (s.memo) marks.push(h('span', { class: 'cq-mark', title: s.memo }, icon('sticky')));
          if (linked[s.id] && (!ui.links || otherDoc(s))) marks.push(h('span', { class: 'cq-mark', title: t('links') + ': ' + linked[s.id] }, icon('bezier2')));
          if (marks.length) p.appendChild(h('span', { class: 'cq-tags', 'data-seg': s.id }, marks));
        });
      }
      frag.appendChild(p);
    });
    body.textContent = '';
    body.appendChild(frag);
  }
  function otherDoc(s) {
    return S.linkList.some(function (l) { var o = l.from === s.id ? l.to : l.to === s.id ? l.from : null; return o && seg(o).doc !== s.doc; });
  }
  function paint(sp, on) {
    var cols = [];
    on.forEach(function (s) { s.codes.forEach(function (c) { var k = code(c.id).color; if (cols.indexOf(k) < 0) cols.push(k); }); });
    sp.className = 'cq-hl' + (on.some(function (s) { return s.id === ui.seg; }) ? ' is-selected' : '') + (on.some(function (s) { return s.id === ui.linkFrom; }) ? ' is-from' : '');
    sp.setAttribute('data-segs', on.map(function (s) { return s.id; }).join(' '));
    if (!cols.length) { sp.classList.add('is-uncoded'); return; }
    // Varios códigos: una franja de cada color.
    var n = cols.length;
    sp.style.backgroundImage = 'linear-gradient(to bottom,' + cols.map(function (c, i) {
      return alpha(c, .36) + ' ' + (100 * i / n) + '%,' + alpha(c, .36) + ' ' + (100 * (i + 1) / n) + '%';
    }).join(',') + ')';
    sp.style.borderBottomColor = cols[cols.length - 1];
  }

  // Selección del texto -> posiciones.
  function pointAt(node, off) {
    var el = node.nodeType === 3 ? node.parentNode : node, sp = el.closest && el.closest('[data-s]'), x = texts[ui.doc];
    if (sp && node.nodeType === 3) return x.c(x.u(+sp.getAttribute('data-s')) + off);
    if (sp) return off ? +sp.getAttribute('data-e') : +sp.getAttribute('data-s');
    var tags = el.closest && el.closest('.cq-tags');
    if (tags) { sp = tags; while (sp && !sp.hasAttribute('data-s')) sp = sp.previousElementSibling; return sp ? +sp.getAttribute('data-e') : null; }
    var p = el.closest && el.closest('#cq-text p');
    if (p) {
      var kids = p.querySelectorAll('[data-s]');
      if (el === p && off < p.childNodes.length) { var k = p.childNodes[off]; if (k && k.hasAttribute && k.hasAttribute('data-s')) return +k.getAttribute('data-s'); }
      return kids.length ? +kids[kids.length - 1].getAttribute('data-e') : null;
    }
    if (el.id === 'cq-text') { var q = el.children[Math.min(off, el.children.length - 1)]; return q ? +(q.querySelector('[data-s]') || q).getAttribute('data-s') : null; }
    return null;
  }
  function selection() {
    var s = window.getSelection(), x = texts[ui.doc], body = $('cq-text');
    if (!s.rangeCount || s.isCollapsed || !x || !body) return null;
    var r = s.getRangeAt(0);
    if (!body.contains(r.startContainer)) return null;
    var a = pointAt(r.startContainer, r.startOffset);
    var b = body.contains(r.endContainer) ? pointAt(r.endContainer, r.endOffset) : x.length;
    if (a === null || b === null) return null;
    if (a > b) { var z = a; a = b; b = z; }
    // Sin los espacios de los extremos.
    while (a < b && /\s/.test(x.slice(a, a + 1))) a++;
    while (b > a && /\s/.test(x.slice(b - 1, b))) b--;
    return b > a ? { doc: ui.doc, start: a, end: b } : null;
  }
  function pieceRect(start, end) {
    var list = document.querySelectorAll('#cq-text [data-s]'), first = null, last = null;
    for (var i = 0; i < list.length; i++) {
      var s = +list[i].getAttribute('data-s'), e = +list[i].getAttribute('data-e');
      if (e > start && s < end) { first = first || list[i]; last = list[i]; }
    }
    if (!first) return null;
    var r1 = first.getClientRects(), r2 = last.getClientRects();
    return { first: r1[0], last: r2[r2.length - 1] };
  }

  // Ventana emergente de un segmento -------------------------------------------------------------
  function closePop() { var p = $('cq-pop'); if (!p.hidden) { p.hidden = true; p.textContent = ''; p._for = null; } }
  function placePop(rect) {
    var p = $('cq-pop'), z = zoom();
    p.hidden = false;
    if (!rect) return;
    var w = p.offsetWidth, hh = p.offsetHeight, W = window.innerWidth / z, H = window.innerHeight / z;
    var x = Math.min(Math.max(8, rect.last.left / z), W - w - 8), y = rect.last.bottom / z + 6;
    if (y + hh > H - 8) { y = rect.first.top / z - hh - 6; if (y < 8) y = Math.max(8, H - hh - 8); }
    p.style.left = x + 'px'; p.style.top = y + 'px';
  }
  // Cuadro para añadir códigos: escribe para buscar o crear; Intro elige.
  function codeAdder(ph, apply, exclude, open) {
    var box = h('div', { class: 'cq-adder' }), list = h('ul', { class: 'cq-suggest', role: 'listbox' }), at = 0, opts = [];
    var input = h('input', { type: 'text', class: 'form-control form-control-sm', placeholder: ph, 'aria-label': ph, autocomplete: 'off', spellcheck: 'false', id: 'cq-adder' });
    function build() {
      var q = fold(input.value.trim());
      opts = S.codes.filter(function (c) { return exclude.indexOf(c.id) < 0 && (!q || fold(path(c)).indexOf(q) >= 0); });
      if (q) opts.sort(function (a, b) { return (fold(a.name).indexOf(q) === 0 ? 0 : 1) - (fold(b.name).indexOf(q) === 0 ? 0 : 1); });
      opts = opts.map(function (c) { return { code: c }; });
      if (q && !S.codes.some(function (c) { return fold(c.name) === q; })) opts.push({ name: input.value.trim() });
      if (at >= opts.length) at = 0;
      list.textContent = '';
      opts.forEach(function (o, i) {
        list.appendChild(h('li', { role: 'option', class: i === at ? 'is-on' : '', 'aria-selected': i === at ? 'true' : 'false', onmousedown: function (e) { e.preventDefault(); choose(o); } },
          o.code ? [h('span', { class: 'cq-dot', style: 'background:' + o.code.color }), o.code.parent ? h('small', null, path(code(o.code.parent)) + ' › ') : null, o.code.name] :
            [icon('plus-lg'), ' ', t('create_code', { name: o.name })]));
      });
      var on = list.children[at];
      if (on && on.scrollIntoView && at) on.scrollIntoView({ block: 'nearest' });
    }
    function choose(o) { if (o.code) apply({ code: o.code.id }); else apply({ new_code: o.name }); }
    input.addEventListener('input', function () { at = 0; build(); });
    input.addEventListener('keydown', function (e) {
      if (e.key === 'ArrowDown' || e.key === 'ArrowUp') { e.preventDefault(); at = (at + (e.key === 'ArrowDown' ? 1 : -1) + opts.length) % Math.max(1, opts.length); build(); }
      else if (e.key === 'Enter') { e.preventDefault(); if (opts[at] && (input.value.trim() || at)) choose(opts[at]); }
      // Con el cuadro vacío, 1 a 9 aplican el código con ese número en el panel.
      else if (/^[1-9]$/.test(e.key) && !input.value && !e.ctrlKey && !e.altKey && !e.metaKey) {
        var c = shortcuts()[+e.key - 1];
        if (c) { e.preventDefault(); apply({ code: c.id }); }
      }
    });
    // Al editar un segmento, la lista solo se ve mientras se escribe en el cuadro.
    if (!open) {
      list.hidden = true;
      input.addEventListener('focus', function () { list.hidden = false; });
      input.addEventListener('blur', function () { list.hidden = true; });
    }
    append(box, [input, list]); build();
    return box;
  }
  function applyCode(what, value) {
    if (ui.pending) {
      var p = ui.pending, o = { type: 'segment_code', doc: p.doc, start: p.start, end: p.end, value: value || null };
      Object.keys(what).forEach(function (k) { o[k] = what[k]; });
      op(o, function (ok, id) { if (!ok) return; ui.pending = null; ui.seg = id; window.getSelection().removeAllRanges(); drawMain(); drawPanel(); openSegment(id); });
    } else if (ui.seg) {
      var o2 = { type: 'segment_add_code', id: ui.seg, value: value || null };
      Object.keys(what).forEach(function (k) { o2[k] = what[k]; });
      op(o2);
    }
  }
  function openPending() {
    var p = ui.pending, pop = $('cq-pop'), x = texts[p.doc], txt = x.slice(p.start, p.end).replace(/\s+/g, ' ');
    pop.textContent = ''; pop._for = 'pending';
    append(pop, [codeAdder(t('new_code_ph'), applyCode, [], true),
      h('div', { class: 'cq-pop-foot' }, h('button', { type: 'button', class: 'btn btn-sm btn-link', title: t('in_vivo_tip'),
        onclick: function () { applyCode({ new_code: txt.length > 60 ? txt.slice(0, 59) + '…' : txt }); } }, icon('quote'), ' ', t('in_vivo')))]);
    placePop(pieceRect(p.start, p.end));
    $('cq-adder').focus({ preventScroll: true });
  }
  function openSegment(id, keep) {
    var s = seg(id), pop = $('cq-pop');
    if (!s) return closePop();
    var typed = keep && $('cq-adder') ? $('cq-adder').value : '', focus = keep && document.activeElement && pop.contains(document.activeElement) ? document.activeElement.id : null;
    var memoNow = keep && $('cq-s-memo') && document.activeElement === $('cq-s-memo') ? $('cq-s-memo').value : null;
    ui.seg = id;
    pop.textContent = ''; pop._for = id;
    var others = s.doc === ui.doc ? docSegs(ui.doc).filter(function (o) { return o.id !== id && o.start < s.end && o.end > s.start; }) : [];
    var links = S.linkList.filter(function (l) { return l.from === id || l.to === id; });
    append(pop, [
      others.length ? h('div', { class: 'cq-overlap' }, t('overlap_here', { n: others.length + 1 }), others.concat([s]).sort(function (a, b) { return a.start - b.start; }).map(function (o) {
        return h('button', { type: 'button', class: o.id === id ? 'is-on' : '', onclick: function () { selectSegment(o.id); } }, o.codes.map(function (c) { return code(c.id).name; }).join(', ') || snippet(o, 20));
      })) : null,
      h('ul', { class: 'cq-applied' }, s.codes.map(function (c) {
        var k = code(c.id);
        return h('li', null, h('span', { class: 'cq-dot', style: 'background:' + k.color }), h('span', { class: 'cq-applied-name', title: path(k) }, k.name),
          k.levels.length ? h('select', { class: 'form-select form-select-sm' + (c.value ? '' : ' is-missing'), 'aria-label': t('choose_level'), onchange: function (e) {
            op({ type: 'segment_add_code', id: id, code: c.id, value: e.target.value ? +e.target.value : null }); } },
            h('option', { value: '' }, t('choose_level')), k.levels.map(function (l, i) { return h('option', { value: i + 1, selected: c.value === i + 1 }, (i + 1) + '. ' + l); })) : null,
          mini('x-lg', t('delete'), function () { op({ type: 'segment_remove_code', id: id, code: c.id }); }));
      })),
      codeAdder(t(s.codes.length ? 'add_code' : 'new_code_ph'), applyCode, s.codes.map(function (c) { return c.id; })),
      memoInput('cq-s-memo', memoNow !== null ? memoNow : s.memo, function (v) { op({ type: 'segment_memo', id: id, memo: v }); }, 2, t('memo_segment') + '…'),
      links.length ? h('ul', { class: 'cq-links' }, links.map(function (l) {
        var out = l.from === id, o = seg(out ? l.to : l.from), ty = S.typeMap[l.type];
        return h('li', null, h('button', { type: 'button', title: t('go_text'), onclick: function () { goTo(o.doc, o.start, o.end, o.id); } },
          h('b', null, ty.directed ? (out ? '→ ' : '← ') : '↔ ', ty.name), ' ', snippet(o, 46), o.doc !== s.doc ? h('small', null, ' (' + doc(o.doc).name + ')') : null),
          mini('pencil', t('link_title'), function () { linkDialog(l.from, l.to, l); }));
      })) : null,
      h('div', { class: 'cq-pop-foot' },
        btn(t('link_with'), 'bezier2', function () { ui.linkFrom = id; closePop(); drawMain(); }, 'btn-link'),
        btn(t('seg_delete'), 'trash', function () { closePop(); ui.seg = null; op({ type: 'segment_delete', id: id }); }, 'btn-link cq-danger'))]);
    if (typed) { $('cq-adder').value = typed; $('cq-adder').dispatchEvent(new Event('input')); }
    placePop(s.doc === ui.doc && !keep ? pieceRect(s.start, s.end) : null);
    if (keep && focus && $(focus)) $(focus).focus({ preventScroll: true });
  }
  function selectSegment(id) { ui.seg = id; ui.pending = null; drawMain(); drawPanel(); openSegment(id); }

  // Clics y arrastre en el texto ---------------------------------------------------------------------
  function segsAt(el) {
    var sp = el.closest && (el.closest('#cq-text [data-segs]') || el.closest('#cq-text .cq-tags'));
    if (!sp) return [];
    if (sp.hasAttribute('data-seg')) return [seg(sp.getAttribute('data-seg'))].filter(Boolean);
    // El más corto primero: el interior, si hay varios.
    return sp.getAttribute('data-segs').split(' ').map(seg).filter(Boolean).sort(function (a, b) { return (a.end - a.start) - (b.end - b.start); });
  }
  var drag = null;
  document.addEventListener('pointerdown', function (ev) {
    var tx = ev.target.closest && ev.target.closest('#cq-text');
    if (!tx || ev.button !== 0) return;
    if (ui.mode !== 'link' || ui.linkFrom) return;
    var on = segsAt(ev.target);
    ev.preventDefault();
    if (!on.length) { notify(t('link_need')); return; }
    drag = { from: on[0].id, x: ev.clientX, y: ev.clientY, moved: false };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!drag) return;
    if (Math.abs(ev.clientX - drag.x) + Math.abs(ev.clientY - drag.y) > 6) drag.moved = true;
    if (!drag.moved) return;
    var svg = $('cq-svg'), z = zoom();
    if (!svg) return;
    var o = svg.getBoundingClientRect(), line = svg.querySelector('.cq-draft');
    if (!line) { line = document.createElementNS('http://www.w3.org/2000/svg', 'path'); line.setAttribute('class', 'cq-draft'); svg.appendChild(line); }
    line.setAttribute('d', 'M' + (drag.x - o.left) / z + ',' + (drag.y - o.top) / z + ' L' + (ev.clientX - o.left) / z + ',' + (ev.clientY - o.top) / z);
    document.querySelectorAll('#cq-text .is-target').forEach(function (e) { e.classList.remove('is-target'); });
    var el = document.elementFromPoint(ev.clientX, ev.clientY), to = el ? segsAt(el)[0] : null;
    if (to && to.id !== drag.from) document.querySelectorAll('#cq-text [data-segs~="' + to.id + '"]').forEach(function (e) { e.classList.add('is-target'); });
  });
  document.addEventListener('pointerup', function (ev) {
    if (!drag) return;
    var d = drag; drag = null;
    var line = document.querySelector('.cq-draft');
    if (line) line.remove();
    document.querySelectorAll('#cq-text .is-target').forEach(function (e) { e.classList.remove('is-target'); });
    var el = document.elementFromPoint(ev.clientX, ev.clientY), to = el ? segsAt(el)[0] : null;
    if (d.moved) { if (to && to.id !== d.from) linkDialog(d.from, to.id); return; }
    // Sin arrastrar: el segmento queda como origen y el siguiente clic, como destino.
    ui.linkFrom = d.from; justSet = true; drawMain();
  });
  var justSet = false;
  document.addEventListener('mouseup', function (ev) {
    var pop = $('cq-pop');
    if (justSet) { justSet = false; return; }
    if (ev.button !== 0 || (ev.target.closest && ev.target.closest('.cq-pop, .cq-dialog-layer, .cq-toolbar, .cq-panel, .cq-side, .cm-appbar, .cq-details, .cq-banner'))) return;
    var inText = ev.target.closest && ev.target.closest('#cq-text');
    if (ui.linkFrom) {
      if (!inText) return;
      var to = segsAt(ev.target)[0];
      if (to && to.id !== ui.linkFrom) { var f = ui.linkFrom; ui.linkFrom = null; drawMain(); linkDialog(f, to.id); }
      return;
    }
    if (ev.target.closest && ev.target.closest('.cq-link-hit')) return;
    if (ui.mode !== 'code' || ui.tab !== 'docs') return;
    // La selección del navegador se actualiza después del evento.
    setTimeout(function () {
      var s = inText ? selection() : null;
      if (s) {
        ui.pending = s; ui.seg = null;
        drawMain(); drawPanel(); openPending();
        return;
      }
      var on = inText ? segsAt(ev.target) : [];
      if (on.length) { selectSegment(on[0].id); return; }
      if (ui.pending || ui.seg || !pop.hidden) { ui.pending = null; ui.seg = null; closePop(); drawMain(); drawPanel(); }
    }, 0);
  });
  document.addEventListener('dblclick', function (ev) { if (ev.target.closest && ev.target.closest('.cq-text.mode-link')) ev.preventDefault(); });

  // Relaciones dibujadas sobre el texto ------------------------------------------------------------------
  function drawLinks() {
    var body = $('cq-text');
    if (!body) return;
    var old = $('cq-svg'); if (old) old.remove();
    var NS = 'http://www.w3.org/2000/svg', svg = document.createElementNS(NS, 'svg'), z = zoom();
    svg.id = 'cq-svg'; svg.setAttribute('width', body.scrollWidth); svg.setAttribute('height', body.scrollHeight);
    svg.innerHTML = '<defs><marker id="cq-arrow" viewBox="0 0 10 10" refX="8.5" refY="5" markerWidth="9" markerHeight="9" markerUnits="userSpaceOnUse" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z"/></marker></defs>';
    body.appendChild(svg);
    if (!ui.links) return;
    var o = body.getBoundingClientRect(), right = body.clientWidth;
    S.linkList.forEach(function (l) {
      var a = seg(l.from), b = seg(l.to), ty = S.typeMap[l.type];
      if (!a || !b || a.doc !== ui.doc || b.doc !== ui.doc) return;
      var ra = pieceRect(a.start, a.end), rb = pieceRect(b.start, b.end);
      if (!ra || !rb) return;
      var down = a.start <= b.start;
      function pt(r, low) { var q = low ? r.last : r.first; return [((q.left + Math.min(q.right, q.left + 160)) / 2 - o.left) / z, ((low ? q.bottom : q.top) - o.top) / z]; }
      var p = pt(ra, down), q = pt(rb, !down);
      // La curva se abre hacia la derecha tanto más cuanto más lejos están.
      var bow = Math.min(120, 24 + Math.abs(q[1] - p[1]) * .25), mx = Math.min(right - 12, Math.max(p[0], q[0]) + bow);
      // En la misma línea, un arco por debajo del texto.
      var flat = Math.abs(q[1] - p[1]) < 40, low = Math.max(ra.last.bottom, rb.last.bottom);
      if (flat) { p[1] = q[1] = (low - o.top) / z; mx = (p[0] + q[0]) / 2; }
      var path_d = flat ? 'M' + p + ' C' + [p[0] + (q[0] - p[0]) * .2, p[1] + 26] + ' ' + [p[0] + (q[0] - p[0]) * .8, p[1] + 26] + ' ' + q : 'M' + p + ' C' + [mx, p[1] + (q[1] - p[1]) * .15] + ' ' + [mx, p[1] + (q[1] - p[1]) * .85] + ' ' + q;
      function el(cls) { var e = document.createElementNS(NS, 'path'); e.setAttribute('d', path_d); e.setAttribute('class', cls); return e; }
      var line = el('cq-link' + (ui.seg === l.from || ui.seg === l.to ? ' is-on' : ''));
      line.setAttribute('marker-end', 'url(#cq-arrow)');
      if (!ty.directed) line.setAttribute('marker-start', 'url(#cq-arrow)');
      var hit = el('cq-link-hit');
      hit.addEventListener('click', function (e) { e.stopPropagation(); linkDialog(l.from, l.to, l); });
      var tx = document.createElementNS(NS, 'text'), mid = flat ? [mx, p[1] + 17] : [p[0] * .125 + mx * .75 + q[0] * .125, (p[1] + q[1]) / 2];
      tx.setAttribute('x', Math.min(mid[0] + 5, right - 4)); tx.setAttribute('y', mid[1] + 3); tx.setAttribute('class', 'cq-link-label'); tx.textContent = ty.name;
      svg.appendChild(line); svg.appendChild(tx); svg.appendChild(hit);
      // Si el nombre no cabe a la derecha, va a la izquierda de la curva.
      if (tx.getBBox && mid[0] + 5 + tx.getBBox().width > right) { tx.setAttribute('text-anchor', 'end'); tx.setAttribute('x', right - 4); }
    });
  }
  window.addEventListener('resize', function () { if (ui.tab === 'docs') drawLinks(); });

  function linkDialog(from, to, l) {
    var name, dir, a = seg(from), b = seg(to), cur = l ? l.type : (S.types[0] || {}).id;
    function quote(s) { return h('blockquote', { class: 'cq-quote' }, snippet(s, 140), h('footer', null, doc(s.doc).name)); }
    dialog(l ? t('links') : t('link_title'), function (close) {
      function go(o) {
        if (l) { if (o.new_type) op([{ type: 'link_delete', id: l.id }, { type: 'link_add', from: from, to: to, new_type: o.new_type, directed: o.directed }]);
                 else op({ type: 'link_update', id: l.id, link_type: o.link_type }); }
        else { o.type = 'link_add'; o.from = from; o.to = to; op(o); }
        close();
      }
      return [h('div', { class: 'cq-link-ends' }, h('small', null, t('link_from')), quote(a), h('small', null, t('link_to')), quote(b)),
        h('div', { class: 'cq-type-list' }, S.types.map(function (x) {
          return h('button', { type: 'button', class: 'btn btn-sm ' + (l && x.id === cur ? 'btn-primary' : 'btn-outline-secondary'), onclick: function () { go({ link_type: x.id }); } }, (x.directed ? '→ ' : '↔ ') + x.name);
        })),
        h('div', { class: 'cq-type-new' }, name = h('input', { type: 'text', class: 'form-control form-control-sm', placeholder: t('link_new'), 'aria-label': t('type_name'),
          onkeydown: function (e) { if (e.key === 'Enter' && name.value.trim()) go({ new_type: name.value, directed: dir.value === '1' }); } }),
          dir = h('select', { class: 'form-select form-select-sm', 'aria-label': t('link_title') }, h('option', { value: '1' }, '→ ' + t('link_directed')), h('option', { value: '0' }, '↔ ' + t('link_mutual'))),
          btn(t('accept'), null, function () { if (name.value.trim()) go({ new_type: name.value, directed: dir.value === '1' }); }, 'btn-primary')),
        h('small', { class: 'cm-muted' }, t('type_help')),
        l ? h('div', { class: 'cq-pop-foot' }, S.typeMap[l.type].directed ? btn(t('link_reverse'), 'arrow-left-right', function () { op({ type: 'link_update', id: l.id, reverse: true }); close(); }, 'btn-link') : null,
          btn(t('delete'), 'trash', function () { op({ type: 'link_delete', id: l.id }); close(); }, 'btn-link cq-danger')) : null];
    });
  }

  // Panel de códigos junto al texto ----------------------------------------------------------------------
  function shortcuts() { return visibleCodes().filter(function (c) { return !c.kids; }).slice(0, 9); }
  function visibleCodes() {
    var q = fold(ui.codeSearch);
    return S.codes.filter(function (c) {
      if (q) return fold(path(c)).indexOf(q) >= 0;
      for (var p = c.parent; p; p = code(p).parent) if (ui.collapsed[p]) return false;
      return true;
    });
  }
  function drawPanel() {
    redraw($('cq-codes-panel'), function () {
      var here = {}, active = ui.seg && seg(ui.seg) ? seg(ui.seg).codes.map(function (c) { return c.id; }) : [];
      if (ui.doc) docSegs(ui.doc).forEach(function (s) { s.codes.forEach(function (c) { here[c.id] = (here[c.id] || 0) + 1; }); });
      var keys = {}; shortcuts().forEach(function (c, i) { keys[c.id] = i + 1; });
      return [h('div', { class: 'cm-pane-head' }, t('codes')),
        S.codes.length > 12 ? h('input', { type: 'search', class: 'form-control form-control-sm cq-search', placeholder: t('search_codes'), 'aria-label': t('search_codes'), id: 'cq-code-search', value: ui.codeSearch,
          oninput: function (e) { ui.codeSearch = e.target.value; drawPanel(); } }) : null,
        !S.codes.length ? h('p', { class: 'cq-hint' }, t('code_panel_empty')) : null,
        h('ul', { class: 'cq-palette' }, visibleCodes().map(function (c) {
          return h('li', { style: 'padding-left:' + (c.depth * 14) + 'px' },
            c.kids ? mini(ui.collapsed[c.id] ? 'chevron-right' : 'chevron-down', c.name, function () { ui.collapsed[c.id] = !ui.collapsed[c.id]; drawPanel(); }) : h('span', { class: 'cq-nokids' }),
            h('button', { type: 'button', class: 'cq-code' + (c.kids ? ' is-parent' : '') + (active.indexOf(c.id) >= 0 ? ' is-on' : ''), 'data-code': c.id, title: c.definition || path(c),
              onclick: function () { panelClick(c, active); } },
              h('span', { class: 'cq-dot', style: 'background:' + c.color }), h('span', { class: 'cq-code-name' }, c.name),
              here[c.id] ? h('span', { class: 'cq-count' }, here[c.id]) : null, keys[c.id] ? h('kbd', null, keys[c.id]) : null),
            c.levels.length ? h('span', { class: 'cq-levels' }, c.levels.map(function (l, i) {
              return h('button', { type: 'button', title: c.name + ': ' + l, 'aria-label': c.name + ': ' + l, onclick: function () { if (ui.pending || ui.seg) applyCode({ code: c.id }, i + 1); } }, i + 1);
            })) : null);
        }))];
    });
  }
  function panelClick(c, active) {
    if (ui.pending) return applyCode({ code: c.id });
    if (ui.seg) { if (active.indexOf(c.id) >= 0) op({ type: 'segment_remove_code', id: ui.seg, code: c.id }); else applyCode({ code: c.id }); return; }
    // Sin nada elegido, va al siguiente segmento de ese código en el documento.
    var list = codeSegs(c.id).filter(function (s) { return s.doc === ui.doc; }).sort(function (a, b) { return a.start - b.start; });
    if (!list.length) return;
    var i = (c.id === ui.lastCode ? (ui.lastAt || 0) + 1 : 0) % list.length;
    ui.lastCode = c.id; ui.lastAt = i;
    flash(list[i].start, list[i].end);
  }
  function flash(start, end) {
    var r = document.querySelectorAll('#cq-text [data-s]'), first = null;
    r.forEach(function (e) {
      if (+e.getAttribute('data-e') > start && +e.getAttribute('data-s') < end) { first = first || e; e.classList.remove('cq-flash'); void e.offsetWidth; e.classList.add('cq-flash'); }
    });
    if (first) first.scrollIntoView({ block: 'center' });
  }
  // Va a un punto del texto desde otra pestaña u otro documento.
  function goTo(id, start, end, segId) {
    if (!doc(id)) return;
    if (ui.tab !== 'docs') setTab('docs');
    openDoc(id);
    if (!texts[id]) { goAfter = [id, start, end, segId]; return; }
    if (segId) { ui.seg = segId; drawMain(); drawPanel(); }
    flash(start, end);
    if (segId) openSegment(segId);
  }

  // Pestaña Códigos: árbol ------------------------------------------------------------------------------------
  function drawTree() {
    redraw($('cq-tree-side'), function () {
      return [h('div', { class: 'cq-side-head' }, h('div', { class: 'cq-seg-btns' }, ['codes', 'types'].map(function (v) {
        return h('button', { type: 'button', class: ui.view === v ? 'is-on' : '', onclick: function () { ui.view = v; drawTree(); drawCode(); } }, t('view_' + v));
      })), btn(t(ui.view === 'codes' ? 'new_code' : 'type_new'), 'plus-lg', ui.view === 'codes' ? function () { newCode(''); } : newType)),
      ui.view === 'types' ? h('ul', { class: 'cq-tree' }, S.types.map(function (x) {
        var n = S.linkList.filter(function (l) { return l.type === x.id; }).length;
        return h('li', null, h('button', { type: 'button', class: 'cq-node' + (ui.type === x.id ? ' is-active' : ''), onclick: function () { ui.type = x.id; drawTree(); drawCode(); } },
          h('b', { class: 'cq-arrow-ico' }, x.directed ? '→' : '↔'), h('span', { class: 'cq-code-name' }, x.name), h('span', { class: 'cq-count' }, n)));
      })) : [
        !S.codes.length ? h('p', { class: 'cq-hint' }, t('code_tree_empty')) : null,
        h('ul', { class: 'cq-tree', title: null }, S.codes.filter(function (c) { for (var p = c.parent; p; p = code(p).parent) if (ui.collapsed[p]) return false; return true; }).map(function (c) {
          return h('li', { style: 'padding-left:' + (c.depth * 18) + 'px', 'data-node': c.id },
            c.kids ? mini(ui.collapsed[c.id] ? 'chevron-right' : 'chevron-down', c.name, function () { ui.collapsed[c.id] = !ui.collapsed[c.id]; drawTree(); }) : h('span', { class: 'cq-nokids' }),
            h('button', { type: 'button', class: 'cq-node' + (ui.code === c.id ? ' is-active' : '') + (c.kids ? ' is-parent' : ''), draggable: 'true', title: t('drag_tip'), 'data-code': c.id,
              onclick: function () { ui.code = c.id; drawTree(); drawCode(); } },
              h('span', { class: 'cq-dot', style: 'background:' + c.color }), h('span', { class: 'cq-code-name' }, c.name), c.levels.length ? h('span', { class: 'cq-scale-ico', title: c.levels.join(' – ') }, icon('sliders2')) : null,
              h('span', { class: 'cq-count' }, codeSegs(c.id).length)));
        }))]];
    });
  }
  // Arrastrar en el árbol: al centro de un código, dentro de él; al borde, delante o detrás.
  var dragCode = null;
  document.addEventListener('dragstart', function (ev) {
    var n = ev.target.closest && ev.target.closest('.cq-node[data-code]');
    if (!n) return;
    dragCode = n.getAttribute('data-code');
    ev.dataTransfer.effectAllowed = 'move'; ev.dataTransfer.setData('text/plain', dragCode);
  });
  function dropSpot(ev) {
    var n = ev.target.closest && ev.target.closest('.cq-node[data-code]');
    if (!n) return ev.target.closest && ev.target.closest('#cq-tree-side') ? { where: 'end' } : null;
    var id = n.getAttribute('data-code');
    if (descendants(dragCode).indexOf(id) >= 0) return null;
    var r = n.getBoundingClientRect(), f = (ev.clientY - r.top) / r.height;
    return { el: n, id: id, where: f < .28 ? 'before' : f > .72 ? 'after' : 'inside' };
  }
  function clearDrop() { document.querySelectorAll('.cq-node').forEach(function (e) { e.classList.remove('drop-before', 'drop-after', 'drop-inside'); }); }
  document.addEventListener('dragover', function (ev) {
    if (dragCode) {
      clearDrop();
      var s = dropSpot(ev);
      if (s) { ev.preventDefault(); if (s.el) s.el.classList.add('drop-' + s.where); }
    } else if (ev.dataTransfer && Array.prototype.indexOf.call(ev.dataTransfer.types || [], 'Files') >= 0) ev.preventDefault();
  });
  document.addEventListener('drop', function (ev) {
    if (dragCode) {
      var s = dropSpot(ev), id = dragCode;
      dragCode = null; clearDrop();
      if (!s) return;
      ev.preventDefault();
      if (s.where === 'end') return op({ type: 'code_move', id: id, parent: '' });
      if (s.where === 'inside') { ui.collapsed[s.id] = false; return op({ type: 'code_move', id: id, parent: s.id }); }
      var c = code(s.id), before = s.id;
      if (s.where === 'after') { var sib = S.codes.filter(function (k) { return k.parent === c.parent && k.id !== id; }), i = sib.indexOf(c); before = sib[i + 1] ? sib[i + 1].id : ''; }
      return op({ type: 'code_move', id: id, parent: c.parent, before: before });
    }
    // Documentos soltados en la ventana.
    if (ev.dataTransfer && ev.dataTransfer.files && ev.dataTransfer.files.length) {
      ev.preventDefault();
      var input = $('cq_files');
      input.files = ev.dataTransfer.files;
      if (window.jQuery) jQuery(input).trigger('change'); else input.dispatchEvent(new Event('change', { bubbles: true }));
    }
  });
  document.addEventListener('dragend', function () { dragCode = null; clearDrop(); });

  function newCode(parent) {
    var name;
    dialog(t(parent ? 'code_new_inside' : 'new_code'), function (close) {
      function go() { if (!name.value.trim()) return; op({ type: 'code_add', name: name.value, parent: parent }, function (ok, id) { if (ok) { close(); ui.code = id; if (parent) ui.collapsed[parent] = false; drawTree(); drawCode(); } }); }
      return [field(t('name'), name = h('input', { type: 'text', class: 'form-control', id: 'cq-new-name', onkeydown: function (e) { if (e.key === 'Enter') go(); } })),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, go, 'btn-primary'))];
    });
  }
  function newType() {
    var name, dir;
    dialog(t('type_new'), function (close) {
      function go() { if (!name.value.trim()) return; op({ type: 'link_type_add', name: name.value, directed: dir.value === '1' }, function (ok, id) { if (ok) { close(); ui.type = id; drawTree(); drawCode(); } }); }
      return [field(t('type_name'), name = h('input', { type: 'text', class: 'form-control', onkeydown: function (e) { if (e.key === 'Enter') go(); } })), h('small', { class: 'cm-muted' }, t('type_help')),
        dir = h('select', { class: 'form-select', 'aria-label': t('link_title') }, h('option', { value: '1' }, '→ ' + t('link_directed')), h('option', { value: '0' }, '↔ ' + t('link_mutual'))),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, go, 'btn-primary'))];
    });
  }

  // Pestaña Códigos: ficha del código ----------------------------------------------------------------------------
  function drawCode() {
    redraw($('cq-codes-main'), function () {
      if (ui.view === 'types') return typeCard();
      var c = code(ui.code);
      if (!c) return h('div', { class: 'cq-empty' }, icon('tags'), h('p', null, S.codes.length ? t('code_pick') : t('code_tree_empty')));
      function set(k) { return function (v) { var o = { type: 'code_update', id: c.id }; o[k] = v; op(o, function (ok) { if (!ok) drawCode(); }); }; }
      var inner = descendants(c.id), segs = codeSegs(c.id);
      var others = S.codes.filter(function (k) { return inner.indexOf(k.id) < 0; });
      function options(first) { return [h('option', { value: '' }, first)].concat(others.map(function (k) { return h('option', { value: k.id, selected: first === t('top_level') && k.id === c.parent }, '\u00a0\u00a0'.repeat(k.depth) + k.name); })); }
      return h('div', { class: 'cq-card' },
        h('div', { class: 'cq-card-head' }, h('input', { type: 'color', value: c.color, title: t('color'), 'aria-label': t('color'), list: 'cq-colors', onchange: function (e) { set('color')(e.target.value); } }),
          h('datalist', { id: 'cq-colors' }, palette.map(function (p) { return h('option', { value: p }); })),
          textInput('cq-c-name', c.name, set('name'), { class: 'form-control cq-card-name', 'aria-label': t('name') })),
        h('div', { class: 'cq-card-row' },
          field(t('inside'), h('select', { class: 'form-select form-select-sm', id: 'cq-c-parent', onchange: function (e) { op({ type: 'code_move', id: c.id, parent: e.target.value }, function (ok) { if (!ok) drawCode(); }); } }, options(t('top_level')))),
          h('div', { class: 'cq-card-actions' }, btn(t('code_new_inside'), 'plus-lg', function () { newCode(c.id); }),
            others.length ? h('select', { class: 'form-select form-select-sm cq-merge', 'aria-label': t('merge'), onchange: function (e) {
              var to = code(e.target.value); e.target.value = '';
              if (to) confirm(t('merge'), t('merge_ask', { a: c.name, b: to.name }), t('accept'), function () { op({ type: 'code_merge', id: c.id, to: to.id }, function (ok) { if (ok) { ui.code = to.id; drawTree(); drawCode(); } }); });
            } }, options(t('merge'))) : null,
            btn(t('code_delete'), 'trash', function () {
              confirm(t('code_delete'), t('code_delete_ask', { name: c.name, k: inner.length - 1, n: segs.length }), t('delete'), function () { ui.code = null; op({ type: 'code_delete', id: c.id }); });
            }, 'btn-link cq-danger'))),
        scaleField(c),
        field(t('definition'), memoInput('cq-c-def', c.definition, set('definition'), 2, '')),
        h('div', { class: 'cq-card-two' }, field(t('include'), memoInput('cq-c-inc', c.include, set('include'), 2, '')), field(t('exclude'), memoInput('cq-c-exc', c.exclude, set('exclude'), 2, ''))),
        field(t('example_field'), memoInput('cq-c-exa', c.example, set('example'), 2, '')),
        field(t('memo_code'), memoInput('cq-c-memo', c.memo, set('memo'), 2)),
        h('h3', null, t('segments').replace(/^./, function (z) { return z.toUpperCase(); }), h('span', { class: 'cq-count' }, segs.length)),
        !segs.length ? h('p', { class: 'cq-hint' }, t('no_segments')) : S.docs.map(function (d) {
          var here = segs.filter(function (s) { return s.doc === d.id; }).sort(function (a, b) { return a.start - b.start; });
          return here.length ? h('section', null, h('h4', null, d.name), here.map(function (s) { return quoteCard(s, inner); })) : null;
        }));
    });
  }
  function quoteCard(s, inner) {
    var x = texts[s.doc];
    if (!x) send('cq_open', { id: s.doc, nonce: Math.random() });
    return h('blockquote', { class: 'cq-quote cq-go', tabindex: '0', role: 'button', title: t('go_text'), 'data-doc': s.doc, 'data-start': s.start, 'data-end': s.end, 'data-segid': s.id,
      style: 'border-color:' + code(ui.code).color },
      h('p', null, x ? x.slice(s.start, s.end) : '…'), h('footer', null, s.codes.map(function (c) {
        var k = code(c.id);
        return h('span', { class: 'cq-tag' + (inner.indexOf(c.id) >= 0 ? '' : ' is-other'), style: 'background:' + alpha(k.color, .2) + ';border-color:' + k.color }, k.name, k.levels.length ? h('b', null, ' ' + (c.value ? k.levels[c.value - 1] : '?')) : null);
      })), s.memo ? h('div', { class: 'cq-quote-memo' }, icon('sticky'), ' ', s.memo) : null);
  }
  function scaleField(c) {
    var on = c.levels.length > 0;
    function set(lv) { op({ type: 'code_update', id: c.id, levels: lv }); }
    return h('fieldset', { class: 'cq-scale' }, h('legend', null, t('scale')),
      h('label', null, h('input', { type: 'radio', name: 'cq-scale', checked: !on, onchange: function () { set([]); } }), ' ', t('scale_none')),
      h('label', null, h('input', { type: 'radio', name: 'cq-scale', checked: on, onchange: function () { set(t('scale_default').split(';').map(function (z) { return z.trim(); })); } }), ' ', t('scale_yes')),
      on ? h('div', { class: 'cq-scale-levels' }, h('small', { class: 'cm-muted' }, t('scale_levels')), h('ol', null, c.levels.map(function (l, i) {
        return h('li', null, textInput('cq-level-' + i, l, function (v) { var lv = c.levels.slice(); if (v.trim()) lv[i] = v; else lv.splice(i, 1); set(lv); }, { 'aria-label': t('choose_level') + ' ' + (i + 1) }),
          mini('x-lg', t('delete'), function () { var lv = c.levels.slice(); lv.splice(i, 1); set(lv); }));
      })), btn(t('scale_add'), 'plus-lg', function () { set(c.levels.concat([String(c.levels.length + 1)])); }, 'btn-link')) : null);
  }
  function typeCard() {
    var x = S.typeMap[ui.type];
    if (!x) return h('div', { class: 'cq-empty' }, icon('bezier2'), h('p', null, t('type_help')));
    var links = S.linkList.filter(function (l) { return l.type === x.id; });
    return h('div', { class: 'cq-card' }, h('div', { class: 'cq-card-head' }, textInput('cq-t-name', x.name, function (v) { op({ type: 'link_type_update', id: x.id, name: v }, function (ok) { if (!ok) drawCode(); }); }, { class: 'form-control cq-card-name', 'aria-label': t('type_name') })),
      h('div', { class: 'cq-card-row' }, h('select', { class: 'form-select form-select-sm', style: 'width:auto', 'aria-label': t('link_title'), onchange: function (e) { op({ type: 'link_type_update', id: x.id, directed: e.target.value === '1' }); } },
        h('option', { value: '1', selected: x.directed }, '→ ' + t('link_directed')), h('option', { value: '0', selected: !x.directed }, '↔ ' + t('link_mutual'))),
        btn(t('delete'), 'trash', function () { confirm(t('delete'), t('type_delete_ask', { name: x.name, n: links.length }), t('delete'), function () { ui.type = null; op({ type: 'link_type_delete', id: x.id }); }); }, 'btn-link cq-danger')),
      h('h3', null, t('links'), h('span', { class: 'cq-count' }, links.length)),
      links.map(function (l) {
        var a = seg(l.from), b = seg(l.to);
        return h('div', { class: 'cq-link-card' }, quoteLink(a), h('b', null, x.directed ? '→' : '↔'), quoteLink(b));
      }));
  }
  function quoteLink(s) {
    var c = s.codes.length ? code(s.codes[0].id).color : '#999';
    return h('blockquote', { class: 'cq-quote cq-go', tabindex: '0', role: 'button', 'data-doc': s.doc, 'data-start': s.start, 'data-end': s.end, 'data-segid': s.id, style: 'border-color:' + c },
      h('p', null, snippet(s, 160)), h('footer', null, s.codes.map(function (k) { return code(k.id).name; }).join(', '), ' · ', doc(s.doc).name));
  }

  // Pestaña Análisis: opciones ----------------------------------------------------------------------------------------
  var anTimer = null;
  function setAn(k, v, redrawIt) {
    AN[k] = v;
    clearTimeout(anTimer);
    anTimer = setTimeout(function () { send('cq_analysis', AN); }, 300);
    if (redrawIt !== false) drawAnalysis();
  }
  function drawAnalysis() {
    if (!AN) return;
    redraw($('cq-an-side'), function () {
      function check(k, tipKey, extra) {
        return h('div', { class: 'cq-an-item' }, h('label', null, h('input', { type: 'checkbox', checked: AN[k], 'data-an': k, onchange: function (e) { setAn(k, e.target.checked); } }), ' ', t('an_' + k), tipKey ? tip(t('an_' + k + '_tip')) : null),
          AN[k] && extra ? h('div', { class: 'cq-an-extra' }, extra) : null);
      }
      function radio(k, vals, pre) { return h('div', { class: 'cq-radios' }, vals.map(function (v) {
        return h('label', null, h('input', { type: 'radio', name: 'cq-an-' + k, checked: AN[k] === v, onchange: function () { setAn(k, v); } }), ' ', t(pre + v)); })); }
      function text(k, ph) { return h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-an-' + k, value: AN[k], placeholder: ph || '', 'aria-label': ph || t('an_' + k), oninput: function (e) { setAn(k, e.target.value, false); } }); }
      function section(key, open, body) {
        var id = 'an-' + key, o = ui.collapsed[id] === undefined ? open : !ui.collapsed[id];
        return h('details', { class: 'cm-opt-section', open: o, ontoggle: function (e) { ui.collapsed[id] = !e.target.open; } }, h('summary', null, t(key)), h('div', { class: 'cq-an-body' }, body));
      }
      // Lista con casillas; null = todos (también los que se creen después).
      function picker(k, items) {
        var all = AN[k] === null || AN[k] === undefined, ids = items.map(function (i) { return i.id; }), sel = all ? ids : AN[k];
        function put(v) { setAn(k, v.length === ids.length ? null : v); }
        return [h('div', { class: 'cq-all' }, btn(t('all'), null, function () { setAn(k, null); }, 'btn-link'), btn(t('none'), null, function () { setAn(k, []); }, 'btn-link')),
          h('ul', { class: 'cq-checks' }, items.map(function (i) {
            return h('li', { style: 'padding-left:' + ((i.depth || 0) * 16) + 'px' }, h('label', null, h('input', { type: 'checkbox', checked: sel.indexOf(i.id) >= 0, onchange: function (e) {
              // Marcar una categoría marca también lo que contiene.
              var set = k === 'codes' ? descendants(i.id) : [i.id];
              put(ids.filter(function (z) { return set.indexOf(z) >= 0 ? e.target.checked : sel.indexOf(z) >= 0; }));
            } }), i.color ? h('span', { class: 'cq-dot', style: 'background:' + i.color }) : null, ' ', i.name));
          }))];
      }
      var attrs = S.attributes.map(function (a) { return a.name; });
      return [
        section('an_codes', true, [S.codes.length ? picker('codes', S.codes) : h('p', { class: 'cq-hint' }, t('code_tree_empty')),
          h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN.subcodes, onchange: function (e) { setAn('subcodes', e.target.checked); } }), ' ', t('an_subcodes'))]),
        section('an_types', false, picker('links', S.types)),
        section('an_scope', false, [radio('scope', ['started', 'coded'], 'an_scope_'), h('strong', { class: 'cq-sub' }, t('an_unit')), radio('unit', ['document', 'participant'], 'an_unit_')]),
        section('an_list', true, [
          check('segments', true, [radio('match', ['any', 'all'], 'an_match_'), text('contains', t('an_contains') + '…')]),
          check('freq', true), check('matrix', true),
          check('compare', true, h('select', { class: 'form-select form-select-sm', 'aria-label': t('an_group'), onchange: function (e) { setAn('group', e.target.value); } },
            h('option', { value: '' }, t('an_group') + '…'), attrs.map(function (a) { return h('option', { value: a, selected: AN.group === a }, a); }))),
          check('cooc', true, radio('cooc_by', ['overlap', 'document'], 'an_cooc_')),
          check('relations', true), check('line', true), check('codebook', true)]),
        section('an_text', false, [
          check('words'), check('cloud'),
          AN.words || AN.cloud ? h('div', { class: 'cq-an-extra' }, radio('words_base', ['all', 'coded'], 'an_base_'),
            h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN.stopwords, onchange: function (e) { setAn('stopwords', e.target.checked); } }), ' ', t('an_stop')),
            h('label', { class: 'cq-line' }, t('an_max'), ' ', h('input', { type: 'number', class: 'form-control form-control-sm cq-num', min: 5, max: 200, value: AN.max_words, onchange: function (e) { setAn('max_words', Math.max(1, +e.target.value || 30)); } })),
            h('label', null, t('an_speakers'), text('exclude_speakers', t('an_speakers_ph')))) : null,
          check('kwic', true, text('term', t('an_term')))]),
        section('an_export', false, [h('p', { class: 'cq-hint' }, t('an_export_help')),
          ['m_presence', 'm_n', 'm_rate', 'm_pct', 'coded_only'].map(function (k) {
            return h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN[k], onchange: function (e) { setAn(k, e.target.checked); } }), ' ', t('an_' + k)); }),
          btn(t('an_to_new'), 'table', function () { flushAn(); send('cq_export', { to: 'new', nonce: Math.random() }); }, 'btn-primary'),
          dsVars.length ? h('div', { class: 'cq-merge-box' }, h('select', { class: 'form-select form-select-sm', id: 'cq-key', 'aria-label': t('an_key'), onchange: function (e) { ui.key = e.target.value; } },
            h('option', { value: '' }, t('an_key') + '…'), dsVars.map(function (v) { return h('option', { value: v, selected: v === ui.key }, v); })),
            btn(t('an_to_merge'), 'node-plus', function () { flushAn(); send('cq_export', { to: 'merge', key: $('cq-key').value, nonce: Math.random() }); })) : null,
          btn(t('an_csv'), 'filetype-csv', function () { flushAn(); setTimeout(function () { $('cq_csv').click(); }, 250); })]),
        h('div', { class: 'cq-an-foot' }, btn(t('an_word'), 'file-earmark-word', function () { $('cq_docx').click(); }))
      ];
    });
  }
  function flushAn() { clearTimeout(anTimer); send('cq_analysis', AN); }

  // Ventanas de diálogo --------------------------------------------------------------------------------------------------
  function dialog(title, build) {
    var layer = $('cq-dialog'), back = document.activeElement;
    function close() { layer.hidden = true; layer.textContent = ''; if (back && back.focus && document.contains(back)) back.focus({ preventScroll: true }); }
    layer._close = close;
    layer.textContent = '';
    var box = h('div', { class: 'cq-dialog', role: 'dialog', 'aria-modal': 'true', 'aria-label': title }, h('header', null, h('h2', null, title), mini('x-lg', t('close'), close)), h('div', { class: 'cq-dialog-body' }, build(close)));
    layer.appendChild(box); layer.hidden = false;
    var f = box.querySelector('.cq-dialog-body input, .cq-dialog-body textarea, .cq-dialog-body .btn-primary, .cq-dialog-body button');
    if (f) f.focus();
  }
  function confirm(title, text, ok, fn) {
    dialog(title, function (close) { return [h('p', null, text), h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(ok, null, function () { close(); fn(); }, 'btn-primary'))]; });
  }
  function pasteDialog() {
    var name, text;
    dialog(t('paste_title'), function (close) {
      return [field(t('doc_name'), name = h('input', { type: 'text', class: 'form-control' })), text = h('textarea', { class: 'form-control', rows: 12, placeholder: t('paste_ph'), 'aria-label': t('paste_title') }),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, function () {
          op({ type: 'doc_add', name: name.value, text: text.value }, function (ok, id) { if (ok) { close(); openDoc(id); } });
        }, 'btn-primary'))];
    });
  }
  function attrDialog() {
    var name, kind;
    dialog(t('attr_add'), function (close) {
      function go() { op({ type: 'attr_add', name: name.value, kind: kind.value }, function (ok) { if (ok) close(); }); }
      return [field(t('attr_name'), name = h('input', { type: 'text', class: 'form-control', onkeydown: function (e) { if (e.key === 'Enter') go(); } })),
        kind = h('select', { class: 'form-select', 'aria-label': t('attributes') }, h('option', { value: 'text' }, t('attr_text')), h('option', { value: 'number' }, t('attr_number'))),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, go, 'btn-primary'))];
    });
  }
  function projectMemo() {
    var m;
    dialog(t('memo_project'), function (close) {
      return [m = h('textarea', { class: 'form-control', rows: 12, placeholder: t('memo_ph'), value: S.memo, 'aria-label': t('memo_project') }),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, function () { op({ type: 'memo', memo: m.value }); close(); }, 'btn-primary'))];
    });
  }
  function notify(text) { if (window.Shiny && Shiny.notifications) Shiny.notifications.show({ html: h('div', null, text).innerHTML, type: 'message', duration: 6000 }); }

  // Teclado ------------------------------------------------------------------------------------------------------------------
  document.addEventListener('keydown', function (ev) {
    var layer = $('cq-dialog');
    if (ev.key === 'Escape') {
      if (layer && !layer.hidden) { layer._close(); return; }
      if (ui.linkFrom) { ui.linkFrom = null; drawMain(); return; }
      if (ui.pending || ui.seg || !$('cq-pop').hidden) {
        // El memo a medio escribir se guarda antes de cerrar.
        if (document.activeElement && document.activeElement.id === 'cq-s-memo') document.activeElement.blur();
        ui.pending = null; ui.seg = null; closePop(); drawMain(); drawPanel();
      }
      return;
    }
    var field_on = /^(INPUT|TEXTAREA|SELECT)$/.test((document.activeElement || {}).tagName || '');
    if ((ev.ctrlKey || ev.metaKey) && !ev.altKey && !(field_on && document.activeElement.value)) {
      var k = ev.key.toLowerCase();
      if (k === 'z' && !ev.shiftKey) { ev.preventDefault(); history('undo'); }
      else if (k === 'y' || (k === 'z' && ev.shiftKey)) { ev.preventDefault(); history('redo'); }
    }
    if (!field_on && (ev.key === 'Delete' || ev.key === 'Backspace') && ui.seg && ui.tab === 'docs') { var id = ui.seg; ui.seg = null; closePop(); op({ type: 'segment_delete', id: id }); }
    if ((ev.key === 'Enter' || ev.key === ' ') && ev.target.classList && ev.target.classList.contains('cq-go')) { ev.preventDefault(); ev.target.click(); }
  });
  document.addEventListener('click', function (ev) {
    var g = ev.target.closest && ev.target.closest('.cq-go');
    if (g && !String(window.getSelection())) goTo(g.getAttribute('data-doc'), +g.getAttribute('data-start'), +g.getAttribute('data-end'), g.getAttribute('data-segid'));
  });

  function drawAll() {
    if (!S) return;
    drawTop();
    if (ui.tab === 'docs') { drawDocs(); drawMain(); drawPanel(); }
    if (ui.tab === 'codes') { drawTree(); drawCode(); }
    if (ui.tab === 'analysis') drawAnalysis();
  }

  // Mensajes del servidor -------------------------------------------------------------------------------------------------------
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    var on = Shiny.addCustomMessageHandler;
    on('cq-texts', function (m) {
      T = m.texts; T._title = m.title; palette = m.palette; statuses = m.statuses;
      document.documentElement.lang = m.lang; document.title = m.title + ' — COMET';
      drawTop(); drawAll();
    });
    on('cq-state', function (m) {
      S = m; index();
      if (ui.doc && !doc(ui.doc)) { ui.doc = null; closePop(); }
      if (ui.seg && !seg(ui.seg)) { ui.seg = null; closePop(); }
      if (ui.linkFrom && !seg(ui.linkFrom)) ui.linkFrom = null;
      if (ui.code && !code(ui.code)) ui.code = null;
      if (goAfter === 'first' && S.docs.length) { goAfter = null; ui.doc = S.docs[0].id; }
      // Mientras se corrige el texto, no se redibuja el visor (se perdería lo escrito).
      if (ui.editing && ui.tab === 'docs') { drawTop(); drawDocs(); drawPanel(); } else drawAll();
      var p = $('cq-pop');
      if (!p.hidden && p._for && p._for !== 'pending') openSegment(p._for, true);
    });
    on('cq-text', function (m) {
      texts[m.id] = prepare(m.text); texts[m.id].hash = m.hash;
      if (goAfter && goAfter[0] === m.id) { var g = goAfter; goAfter = null; goTo.apply(null, g); return; }
      if (ui.tab === 'docs' && ui.doc === m.id && !ui.editing) drawMain();
      if (ui.tab === 'codes') drawCode();
      var p = $('cq-pop');
      if (!p.hidden && p._for && p._for !== 'pending') openSegment(p._for, true);
    });
    on('cq-done', function (m) { var f = calls[m.call]; delete calls[m.call]; if (f) setTimeout(function () { f(m.ok, m.id); }, 0); });
    on('cq-imported', function (m) { if (m.id) { if (doc(m.id)) openDoc(m.id); else ui.doc = m.id; } });
    on('cq-analysis', function (m) { AN = m.options; ['codes', 'links'].forEach(function (k) { if (AN[k] !== null && AN[k] !== undefined) AN[k] = [].concat(AN[k]); }); if (ui.tab === 'analysis') drawAnalysis(); send('cq_analysis', AN); });
    on('cq-dataset', function (m) { dsVars = m.vars || []; if (ui.tab === 'analysis') drawAnalysis(); });
    on('cq-closed', function (m) {
      if (m.close) window.close();
      document.body.appendChild(h('div', { class: 'cq-closed' }, h('p', null, m.text)));
    });
  });

  window.CometQuali = { save: save, notify: notify };
})();
