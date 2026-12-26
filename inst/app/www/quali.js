/* Ventana del análisis cualitativo (R/app_quali.R).
 * El servidor guarda el proyecto; aquí se dibuja y se envía cada cambio como
 * una operación (cq_op), que el servidor aplica y devuelve en cq-state.
 * Las posiciones de los segmentos se cuentan en caracteres (como en R), no en
 * unidades UTF-16: solo difieren si el texto tiene emojis o similares. */
(function () {
  'use strict';

  var T = {}, S = null, palette = [], statuses = [];
  var icons = {};                       // iconos de la pantalla de inicio (SVG)
  var texts = {};                       // textos de los documentos ya recibidos
  var ui = {
    tab: 'docs', doc: null, code: null, view: 'codes', mode: 'code', labels: true, links: true, search: '', codeSearch: '',
    pending: null,                      // selección sin codificar {doc, start, end}
    seg: null,                          // segmento elegido
    linkFrom: null,                     // primer segmento de una relación
    filter: { status: [], attrs: [] }, showFilters: false, sort: 'added', group: '',     // lista de documentos
    mapSel: {},                         // códigos elegidos en el mapa
    mapMode: 'move', mapParents: true, mapEdge: null,
    emph: null, emphAt: 0,              // código resaltado en el texto
    mx: null,                           // celda de la matriz {case, code}
    mxOpen: {},                         // celdas con sus segmentos a la vista
    memoKinds: null, memoSearch: '',
    editing: false, details: false, collapsed: {}, type: null
  };
  var AN = null, items = [], exFormat = 'docx', exDrop = {}, hasPdf = false, ready = {}, dsVars = [], calls = {}, callId = 0, goAfter = null;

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
      return (S.segMap[id] = { id: id, doc: S.segments.doc[i], start: S.segments.start[i], end: S.segments.end[i], memo: S.segments.memo[i], quote: S.segments.quote[i] === 1, codes: [] });
    });
    S.codings.segment.forEach(function (s, i) {
      var c = S.codings.code[i], v = S.codings.value[i];
      if (!S.segMap[s] || !S.codeMap[c]) return;
      S.segMap[s].codes.push({ id: c, value: typeof v === 'number' ? v : null });
      S.codeMap[c].segs.push(s);
    });
    var ord = {}; S.codes.forEach(function (c, i) { ord[c.id] = i; });
    S.segList.forEach(function (s) { s.codes.sort(function (a, b) { return ord[a.id] - ord[b.id]; }); });
    S.linkList = S.links.id.map(function (id, i) { return { id: id, from: S.links.from[i], to: S.links.to[i], type: S.links.type[i], memo: S.links.memo[i],
      from_code: S.links.from_code[i], to_code: S.links.to_code[i], dx: S.links.dx[i], dy: S.links.dy[i] }; });
    S.mapLinks = S.code_links.id.map(function (id, i) { return { id: id, from: S.code_links.from[i], to: S.code_links.to[i], type: S.code_links.type[i], memo: S.code_links.memo[i], dx: S.code_links.dx[i], dy: S.code_links.dy[i] }; });
    S.mapPos = {}; S.map.forEach(function (p) { S.mapPos[p.id] = [p.x, p.y]; });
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
    redraw($('cq-tabs'), function () {
      return [['docs', 'file-earmark-text'], ['codes', 'tags'], ['matrix', 'grid-3x3'], ['memos', 'journal-text'], ['analysis', 'bar-chart-line']].map(function (x) {
        return h('button', { type: 'button', role: 'tab', class: 'cm-tab' + (ui.tab === x[0] ? ' is-active' : ''), 'aria-selected': ui.tab === x[0] ? 'true' : 'false',
          'data-cq-tab': x[0], onclick: function (e) { e.stopPropagation(); setTab(x[0]); } }, icon(x[1]), ' ', h('span', null, t('tab_' + x[0])));
      });
    });
    if (window.CometActions && S) CometActions.set(S.undo, S.redo);
    if (S) redraw($('cq-status'), function () { return [h('span', null, t('status_bar', { d: S.docs.length, c: S.codes.length, s: S.segList.length, l: S.linkList.length })), h('span', { class: 'cq-version' }, S.version)]; });
  }
  function setTab(tab) {
    ui.tab = tab; ui.mapEdge = null; closePop();
    ['docs', 'codes', 'matrix', 'memos', 'analysis'].forEach(function (x) { $('cq-view-' + x).classList.toggle('is-active', x === tab); });
    drawTop(); drawAll();
    // Shiny no calcula lo que no se ve: se le avisa de que la pestaña ha cambiado.
    if (window.jQuery) jQuery($('cq-view-analysis')).trigger(tab === 'analysis' ? 'shown' : 'hidden');
  }
  // Va a la ventana de COMET. Según el sistema, hace falta una u otra forma.
  function toComet() {
    var w = window.opener;
    if (!w || w.closed) return;
    if (/ Electron\//.test(navigator.userAgent)) { window.open('comet:principal'); return; }
    try { w.focus(); if (w.name) window.open('', w.name); } catch (e) { /* sin permiso para cambiar de ventana */ }
  }
  // Espera a que el servidor haya recibido todo lo anterior (p. ej., un memo
  // que se estaba escribiendo).
  function prepare_(m) {
    return new Promise(function (ok, no) {
      var n = String(Math.random());
      ready[n] = ok; m.nonce = n; send('cq_prepare', m);
      setTimeout(function () { if (ready[n]) { delete ready[n]; no(new Error('timeout')); } }, 60000);
    });
  }
  function commitField() { var a = document.activeElement; if (a && /^(INPUT|TEXTAREA)$/.test(a.tagName)) a.blur(); }
  // Guardar: el proyecto entero lo guarda la ventana de COMET (comet.js). La
  // primera vez, la ventana para elegir el lugar se abre aquí.
  function save() {
    commitField();
    var w = window.opener;
    if (!w || w.closed || !w.CometProject) return notify(t('save_no_main'));
    w.CometProject.saveFrom(window, function () { return prepare_({ what: 'none' }); });
  }
  var FILES = { docx: ['Word', 'application/vnd.openxmlformats-officedocument.wordprocessingml.document'], pdf: ['PDF', 'application/pdf'], html: ['HTML', 'text/html'],
    csv: ['CSV', 'text/csv'], png: ['PNG', 'image/png'] };
  // Guarda un archivo: pregunta dónde, avisa mientras se prepara y al terminar.
  function saveFile(what, name, ext, extra) {
    commitField();
    var file = name.replace(/[\\/:*?"<>|]+/g, '_') + '.' + ext, accept = {}, m = { what: what, name: file }, note = 'cq-saving-' + Math.random().toString(36).slice(2);
    accept[FILES[ext][1]] = ['.' + ext];
    Object.keys(extra || {}).forEach(function (k) { m[k] = extra[k]; });
    var pick = typeof window.showSaveFilePicker === 'function' ? window.showSaveFilePicker({ suggestedName: file, types: [{ description: FILES[ext][0], accept: accept }] }) : Promise.resolve(null);
    return pick.then(function (hd) {
      var shown = hd ? hd.name : file;
      notify(t('saving', { name: shown }), 'message', note, null);
      return prepare_(m).then(function () { return fetch($('cq_file').getAttribute('href'), { credentials: 'same-origin' }); }).then(function (r) {
        if (!r.ok) { var e = new Error('HTTP ' + r.status); e.told = true; throw e; }     // el servidor ya dice por qué
        return r.blob();
      }).then(function (b) {
        if (hd) return hd.createWritable().then(function (w) { return w.write(b).then(function () { return w.close(); }); });
        var a = h('a', { href: URL.createObjectURL(b), download: file }); document.body.appendChild(a); a.click(); a.remove();
      }).then(function () { notify(t(hd ? 'saved_as' : 'downloaded', { name: shown }), 'message', note, 7000); return true; });
    }).catch(function (e) {
      if (e && e.name === 'AbortError') return false;                                      // se canceló la ventana
      if (window.Shiny && Shiny.notifications) Shiny.notifications.remove(note);
      if (!e || !e.told) notify(t('save_error') + ' ' + (e && e.message || e), 'error');
      return false;
    });
  }

  // Documentos: panel izquierdo --------------------------------------------------------------
  function pickFiles() { var f = document.querySelector('#cq_files'); if (f) { f.value = ''; f.click(); } }
  function statusDot(s) { return h('span', { class: 'cq-status cq-st-' + s, title: t('st_' + s) }); }
  // Filtros de documentos -----------------------------------------------------------------
  // f: { status: [...], attrs: [{attr, values} o {attr, min, max}] }. La misma regla
  // que quali_select_docs() en R; en la lista, sin estados elegidos valen todos.
  function attrOk(d, f) {
    var v = d.attrs[f.attr] || '';
    if (!S.attributes.some(function (a) { return a.name === f.attr; })) return true;
    if (f.values) return !f.values.length || f.values.indexOf(v) >= 0;
    if (num(f.min) === null && num(f.max) === null) return true;
    var n = num(v);
    return n !== null && (num(f.min) === null || n >= num(f.min)) && (num(f.max) === null || n <= num(f.max));
  }
  function num(v) { if (v === null || v === undefined || v === '') return null; var n = parseFloat(String(v).replace(',', '.')); return isNaN(n) ? null : n; }
  function docMatches(d, f, anyStatus) {
    return ((anyStatus && !f.status.length) || f.status.indexOf(d.status) >= 0) && f.attrs.every(function (a) { return attrOk(d, a); });
  }
  // Controles del filtro; `change` recibe el filtro nuevo.
  function filterControls(f, key, change) {
    function copy() { return { status: f.status.slice(), attrs: f.attrs.map(function (a) { var o = {}; Object.keys(a).forEach(function (k) { o[k] = a[k]; }); return o; }) }; }
    function setAttr(i, k, v) { var n = copy(); n.attrs[i][k] = v; change(n); }
    var free = S.attributes.filter(function (a) { return !f.attrs.some(function (x) { return x.attr === a.name; }); });
    return h('div', { class: 'cq-filter' },
      h('div', { class: 'cq-filter-status' }, statuses.map(function (s) {
        return h('label', null, h('input', { type: 'checkbox', 'data-status': s, checked: f.status.indexOf(s) >= 0, onchange: function (e) {
          var n = copy(); n.status = statuses.filter(function (z) { return z === s ? e.target.checked : f.status.indexOf(z) >= 0; }); change(n); } }), statusDot(s), t('st_' + s));
      })),
      f.attrs.map(function (a, i) {
        var vals = uniq(S.docs.map(function (d) { return d.attrs[a.attr]; })), none = S.docs.some(function (d) { return !d.attrs[a.attr]; });
        return h('fieldset', { class: 'cq-filter-attr' }, h('legend', null, a.attr, mini('x-lg', t('delete'), function () { var n = copy(); n.attrs.splice(i, 1); change(n); })),
          a.values ? vals.concat(none ? [''] : []).map(function (v) {
            return h('label', null, h('input', { type: 'checkbox', checked: a.values.indexOf(v) >= 0, onchange: function (e) {
              setAttr(i, 'values', e.target.checked ? a.values.concat([v]) : a.values.filter(function (z) { return z !== v; })); } }), ' ', v || t('filter_none'));
          }) : h('div', { class: 'cq-range' }, ['min', 'max'].map(function (k) {
            return h('input', { type: 'text', inputmode: 'decimal', class: 'form-control form-control-sm', id: key + '-' + k + '-' + i, placeholder: t(k === 'min' ? 'filter_from' : 'filter_to'),
              'aria-label': a.attr + ': ' + t(k === 'min' ? 'filter_from' : 'filter_to'), value: num(a[k]) === null ? '' : a[k], onchange: function (e) { setAttr(i, k, num(e.target.value)); } });
          })));
      }),
      free.length ? h('select', { class: 'form-select form-select-sm', 'aria-label': t('filter_add'), 'data-filter-add': key, onchange: function (e) {
        var n = copy(), a = S.attributes.filter(function (z) { return z.name === e.target.value; })[0];
        if (!a) return;
        n.attrs.push(a.type === 'number' ? { attr: a.name, min: null, max: null } : { attr: a.name, values: [] }); change(n);
      } }, h('option', { value: '' }, t('filter_add')), free.map(function (a) { return h('option', { value: a.name }, a.name); })) : null);
  }
  function sortedDocs(list) {
    var by = ui.sort, out = list.slice(), n = {};
    if (by === 'segments') out.forEach(function (d) { n[d.id] = docSegs(d.id).length; });
    var cmp = { name: function (a, b) { return a.name.localeCompare(b.name, undefined, { numeric: true }); },
      status: function (a, b) { return statuses.indexOf(a.status) - statuses.indexOf(b.status); }, segments: function (a, b) { return n[b.id] - n[a.id]; } }[by];
    return cmp ? out.sort(cmp) : out;
  }
  function docItem(d) {
    var n = docSegs(d.id).length;
    return h('li', null, h('button', { type: 'button', class: 'cq-doc' + (d.id === ui.doc ? ' is-active' : ''), 'data-doc': d.id, onclick: function () { openDoc(d.id); } },
      statusDot(d.status),
      h('span', { class: 'cq-doc-main' }, h('strong', null, d.name),
        h('small', null, [d.participant, d.words + ' ' + t('words'), n ? n + ' ' + t(n === 1 ? 'segment' : 'segments') : null].filter(Boolean).join(' · '))),
      d.memo ? h('span', { class: 'cq-has-memo', title: t('memo_doc') }, icon('sticky')) : null));
  }
  function docGroups(list) {
    if (!ui.group || !S.attributes.some(function (a) { return a.name === ui.group; })) return h('ul', { class: 'cq-doclist' }, list.map(docItem));
    var vals = uniq(list.map(function (d) { return d.attrs[ui.group]; }));
    vals.sort(function (a, b) { return num(a) !== null && num(b) !== null ? num(a) - num(b) : a.localeCompare(b); });
    if (list.some(function (d) { return !d.attrs[ui.group]; })) vals.push('');
    return vals.map(function (v) {
      var here = list.filter(function (d) { return (d.attrs[ui.group] || '') === v; });
      return [h('h4', { class: 'cq-group' }, v || t('filter_none'), h('span', { class: 'cq-count' }, here.length)), h('ul', { class: 'cq-doclist' }, here.map(docItem))];
    });
  }
  function drawDocs() {
    redraw($('cq-docs-side'), function () {
      var q = fold(ui.search), f = ui.filter, active = f.status.length + f.attrs.length;
      var list = sortedDocs(S.docs.filter(function (d) {
        var all = d.name + ' ' + d.participant + ' ' + S.attributes.map(function (a) { return d.attrs[a.name] || ''; }).join(' ');
        return (!q || fold(all).indexOf(q) >= 0) && docMatches(d, f, true);
      }));
      return [
        h('div', { class: 'cq-side-head' },
          btn(t('import'), 'upload', pickFiles, 'btn-primary'), btn(t('paste'), 'clipboard-plus', pasteDialog),
          ),
        S.docs.length > 1 ? [h('div', { class: 'cq-find' }, h('input', { type: 'search', class: 'form-control form-control-sm', placeholder: t('search_docs'), 'aria-label': t('search_docs'),
          id: 'cq-doc-search', value: ui.search, oninput: function (e) { ui.search = e.target.value; drawDocs(); } }),
          h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary cq-toggle' + (ui.showFilters || active ? ' is-on' : ''), 'aria-expanded': ui.showFilters ? 'true' : 'false', id: 'cq-filters',
            title: t('filters'), 'aria-label': t('filters'), onclick: function () { ui.showFilters = !ui.showFilters; drawDocs(); } }, icon('funnel'), active ? ' ' + active : null)),
        ui.showFilters ? h('div', { class: 'cq-filter-box' }, filterControls(f, 'cq-f', function (n) { ui.filter = n; drawDocs(); }),
          h('div', { class: 'cq-range' },
            h('select', { class: 'form-select form-select-sm', 'aria-label': t('sort'), title: t('sort'), id: 'cq-sort', onchange: function (e) { ui.sort = e.target.value; drawDocs(); } },
              ['added', 'name', 'status', 'segments'].map(function (k) { return h('option', { value: k, selected: ui.sort === k }, t('sort_' + k)); })),
            h('select', { class: 'form-select form-select-sm', 'aria-label': t('group'), title: t('group'), id: 'cq-group', onchange: function (e) { ui.group = e.target.value; drawDocs(); } },
              h('option', { value: '' }, t('group_none')), S.attributes.map(function (a) { return h('option', { value: a.name, selected: ui.group === a.name }, t('group_by', { a: a.name })); })))) : null,
        active || q ? h('div', { class: 'cq-filter-count' }, t('filter_count', { n: list.length, t: S.docs.length }), btn(t('filters_clear'), null, function () { ui.filter = { status: [], attrs: [] }; ui.search = ''; if (document.activeElement) document.activeElement.blur(); drawDocs(); }, 'btn-link')) : null] : null,
        list.length ? docGroups(list) : S.docs.length ? h('p', { class: 'cq-hint' }, t('filter_empty')) : null,
        S.docs.length ? h('div', { class: 'cq-legend' }, statuses.map(function (s) { return h('span', null, statusDot(s), t('st_' + s)); })) : null,
        S.docs.length ? h('div', { class: 'cq-side-foot' }, btn(t('search_all'), 'search', searchDialog, 'btn-link'), btn(t('people'), 'people', peopleDialog, 'btn-link'),
          btn(t('pseudo'), 'incognito', pseudoDialog, 'btn-link'), btn(t('docs_export'), 'file-earmark-arrow-down', docsDialog, 'btn-link')) : null
      ];
    });
  }
  function openDoc(id) {
    if (ui.doc !== id) { ui.emphAt = 0; ui.doc = id; ui.pending = null; ui.seg = null; ui.editing = false; closePop(); $('cq-docs-main')._top = 0; }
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
  // Inicio, con el mismo aspecto que el de COMET (output$welcome).
  function welcome() {
    function svg(n) { var x = h('span'); x.innerHTML = icons[n] || ''; return x.firstChild || x; }
    function b(label, ic, fn, cls) { return h('button', { type: 'button', class: 'btn ' + (cls || 'btn-outline-secondary'), onclick: fn }, svg(ic), ' ', label); }
    return h('div', { class: 'cm-welcome cq-welcome' },
      h('div', { class: 'cq-welcome-logo' }, h('img', { src: 'comet-www/comet-logo.svg', alt: 'COMET' }), svg('logo'), h('img', { class: 'cq-logo', src: 'comet-www/quali-logo.svg', alt: 'QUALIA' })),
      h('h2', null, t('empty_title')), h('p', null, t('empty_text')),
      h('div', { class: 'cm-welcome-actions' }, b(t('import'), 'import', pickFiles, 'btn-primary'), b(t('paste'), 'paste', function () { pasteDialog(); }),
        S.codes.length ? null : b(t('example'), 'example', function () { goAfter = 'first'; send('cq_example', { nonce: Math.random() }); })));
  }
  function drawMainNow() {
    var main = $('cq-docs-main'), scroller = main.querySelector('.cq-text-scroll');
    var top = main._top !== undefined ? main._top : (scroller ? scroller.scrollTop : 0);
    main._top = undefined;
    main.textContent = '';
    var d = doc(ui.doc);
    if (!d) {
      append(main, S.docs.length ? h('div', { class: 'cq-empty' }, icon('file-earmark-text'), h('p', null, t('choose_doc'))) : welcome());
      return;
    }
    append(main, h('div', { class: 'cq-toolbar' },
      h('div', { class: 'cq-tool-title' }, h('strong', { title: d.name }, d.name),
        h('select', { class: 'form-select form-select-sm cq-status-select', 'aria-label': t('status'), onchange: function (e) { op({ type: 'doc_update', id: d.id, status: e.target.value }); } },
          statuses.map(function (s) { return h('option', { value: s, selected: s === d.status }, t('st_' + s)); })),
        statusDot(d.status),
        h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary cq-toggle cq-details-btn' + (ui.details ? ' is-on' : ''), 'aria-expanded': ui.details ? 'true' : 'false',
          onclick: function () { ui.details = !ui.details; drawMain(); } }, icon('card-list'), ' ', t('doc_details'))),
      h('div', { class: 'cq-tools' },
        ui.editing ? [btn(t('edit_done'), 'check-lg', saveText, 'btn-primary'), btn(t('cancel'), null, function () { ui.editing = false; drawMain(); })] : [
          h('div', { class: 'cq-seg-btns', role: 'group' }, ['code', 'link'].map(function (m) {
            return h('button', { type: 'button', class: ui.mode === m ? 'is-on' : '', 'data-mode': m, title: t('mode_' + m + '_tip'), 'aria-pressed': ui.mode === m ? 'true' : 'false',
              onclick: function () { setMode(m); } }, icon(m === 'code' ? 'highlighter' : 'bezier2'), ' ', t('mode_' + m));
          })),
          toggle('labels', 'tag', 'show_labels'), toggle('links', 'share', 'show_links'),
          btn(t('edit_text'), 'pencil', function () { ui.editing = true; ui.pending = null; ui.seg = null; closePop(); drawMain(); }, null, t('edit_text_tip'))])));
    if (ui.editing) append(main, h('div', { class: 'cq-banner' }, icon('pencil'), ' ', t(docSegs(d.id).length ? 'edit_coded' : 'edit_free')));
    var em = ui.emph && code(ui.emph) && !ui.editing ? code(ui.emph) : null;
    if (em) {
      var eList = emphSegs();
      append(main, h('div', { class: 'cq-banner cq-emph-bar', role: 'status' }, h('span', { class: 'cq-dot', style: 'background:' + em.color }), h('strong', null, em.name),
        h('span', null, eList.length ? t('emph_at', { i: Math.min(ui.emphAt + 1, eList.length), n: eList.length }) : t('emph_none')),
        eList.length > 1 ? [mini('chevron-left', t('previous'), function () { emphGo(-1); }), mini('chevron-right', t('next'), function () { emphGo(1); })] : null,
        btn(t('emph_off'), 'x-lg', function () { ui.emph = null; drawMain(); drawPanel(); }, 'btn-link')));
    }
    if (ui.linkFrom) append(main, h('div', { class: 'cq-banner', role: 'status' }, icon('bezier2'), ' ', t('link_banner'), ' ', btn(t('cancel') + ' (Esc)', null, function () { ui.linkFrom = null; drawMain(); })));
    if (ui.details) append(main, detailsPanel(d));
    var x = texts[d.id];
    if (ui.editing) {
      var area = h('textarea', { class: 'form-control cq-edit', id: 'cq-edit', 'aria-label': t('edit_text') });
      area.value = x ? x.raw : '';
      append(main, area); area.focus(); area.setSelectionRange(0, 0);
      return;
    }
    var scroll = h('div', { class: 'cq-text-scroll' }), body = h('div', { class: 'cq-text mode-' + ui.mode + (em ? ' has-emph' : '') + (ui.labels ? ' with-labels' : ''), id: 'cq-text' });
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
    function done(ok, x, lost) {
      if (ok) { ui.editing = false; drawMain(); return; }
      // El cambio deja segmentos sin texto: se eliminarían.
      if (lost) confirm(t('edit_text'), t('edit_lost', { n: lost }), t('edit_done'), function () { op({ type: 'doc_update', id: id, text: v, force: true }, done); });
    }
    op({ type: 'doc_update', id: id, text: v }, done);
  }

  function detailsPanel(d) {
    return h('div', { class: 'cq-details' },
      h('button', { type: 'button', class: 'cm-mini cq-danger cq-doc-delete', title: t('doc_delete'), 'aria-label': t('doc_delete'), onclick: function () {
        confirm(t('doc_delete'), t('doc_delete_ask', { n: docSegs(d.id).length }), t('delete'), function () { ui.doc = null; op({ type: 'doc_delete', id: d.id }); });
      } }, icon('trash')),
      h('div', { class: 'cq-details-grid' },
        field(t('name'), textInput('cq-d-name', d.name, function (v) { op({ type: 'doc_update', id: d.id, name: v }); })),
        field(t('participant'), textInput('cq-d-part', d.participant, function (v) { op({ type: 'doc_update', id: d.id, participant: v }); }), t('participant_help')),
        S.attributes.map(function (a) {
          return h('div', { class: 'cm-field' }, h('label', null, a.name, ' ', mini('x-lg', t('attr_delete'), function () { op({ type: 'attr_delete', name: a.name }); })),
            textInput('cq-a-' + d.id + '-' + a.name, d.attrs[a.name] || '', function (v) { op({ type: 'doc_attr', id: d.id, name: a.name, value: v }, function (ok) { if (!ok) drawMain(); }); },
              { inputmode: a.type === 'number' ? 'decimal' : null, 'aria-label': a.name, list: a.type === 'text' ? 'cq-dl-' + a.name : null }),
            a.type === 'text' ? h('datalist', { id: 'cq-dl-' + a.name }, uniq(S.docs.map(function (z) { return z.attrs[a.name]; })).map(function (v) { return h('option', { value: v }); })) : null);
        }),
        h('div', { class: 'cm-field cq-attr-add' }, h('label', null, t('attributes'), tip(t('attributes_help'))), btn(t('attr_add'), 'plus-lg', function () { attrDialog(); }))),
      field(t('memo_doc'), memoInput('cq-d-memo', d.memo, function (v) { op({ type: 'doc_update', id: d.id, memo: v }); }, 2)));
  }
  function uniq(x) { return x.filter(function (v, i) { return v && x.indexOf(v) === i; }).sort(); }

  // Texto con los segmentos resaltados. Cada trozo (span[data-s]) lleva su
  // posición; las etiquetas no son texto seleccionable y no cuentan.
  function drawText(body, d, x) {
    var segs = docSegs(d.id).slice().sort(function (a, b) { return a.start - b.start || b.end - a.end; });
    var pend = ui.pending && ui.pending.doc === d.id ? ui.pending : null;
    var linked = {};
    S.linkList.forEach(function (l) { linked[l.from] = (linked[l.from] || 0) + 1; linked[l.to] = (linked[l.to] || 0) + 1; });
    var em = ui.emph && code(ui.emph) ? descendants(ui.emph) : null;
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
        if (em && on.some(function (s) { return s.codes.some(function (c) { return em.indexOf(c.id) >= 0; }); })) sp.classList.add('is-emph');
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
          if (s.quote) marks.push(h('span', { class: 'cq-mark', title: t('quote') }, icon('star-fill')));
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
      // Con el cuadro vacío, 1 a 9 (y 0, el décimo) aplican el código con ese número en el panel.
      else if (/^[0-9]$/.test(e.key) && !input.value && !e.ctrlKey && !e.altKey && !e.metaKey) {
        var c = shortcuts()[(+e.key + 9) % 10];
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
        btn(t(s.quote ? 'quote' : 'quote_add'), s.quote ? 'star-fill' : 'star', function () { op({ type: 'segment_quote', id: id, on: !s.quote }); }, 'btn-link cq-quote-btn' + (s.quote ? ' is-on' : ''), t('quote_tip')),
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
    if (ev.button !== 0 || (ev.target.closest && ev.target.closest('.cq-pop, .cq-dialog-layer, .cq-toolbar, .cq-panel, .cq-side, .cm-appbar, .cm-drawer, .cq-details, .cq-banner'))) return;
    var inText = ev.target.closest && ev.target.closest('#cq-text');
    if (ui.linkFrom) {
      if (!inText) return;
      var to = segsAt(ev.target)[0];
      if (to && to.id !== ui.linkFrom) { var f = ui.linkFrom; ui.linkFrom = null; drawMain(); linkDialog(f, to.id); }
      return;
    }
    if (ev.target.closest && ev.target.closest('.cq-link-hit, .cq-link-label')) return;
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
    var o = body.getBoundingClientRect(), right = body.clientWidth, busy = null, placed = [];
    // Lo que ocupa el texto, para poner cada etiqueta donde no lo tape.
    function boxes() {
      if (!busy) {
        busy = [];
        body.querySelectorAll('[data-s], .cq-tag').forEach(function (e) {
          var r = e.getClientRects();
          for (var i = 0; i < r.length; i++) if (r[i].width > 1) busy.push([(r[i].left - o.left) / z, (r[i].top - o.top) / z + 4, (r[i].right - o.left) / z, (r[i].bottom - o.top) / z - 3]);
        });
      }
      return busy;
    }
    function hidden(x, y, w) {
      var a = x - w / 2 - 2, b = x + w / 2 + 2, c = y - 7, d = y + 6, sum = 0;
      function add(r, k) { var u = Math.min(b, r[2]) - Math.max(a, r[0]), v = Math.min(d, r[3]) - Math.max(c, r[1]); if (u > 0 && v > 0) sum += u * v * k; }
      boxes().forEach(function (r) { if (r[1] < d && r[3] > c) add(r, 1); });
      placed.forEach(function (r) { add(r, 2); });
      return sum;
    }
    S.linkList.forEach(function (l) {
      var a = seg(l.from), b = seg(l.to), ty = S.typeMap[l.type];
      if (!a || !b || a.doc !== ui.doc || b.doc !== ui.doc) return;
      var ra = pieceRect(a.start, a.end), rb = pieceRect(b.start, b.end);
      if (!ra || !rb) return;
      var down = a.start <= b.start;
      function pt(r, low) { var q = low ? r.last : r.first; return [((q.left + Math.min(q.right, q.left + 160)) / 2 - o.left) / z, ((low ? q.bottom : q.top) - o.top) / z]; }
      var p = pt(ra, down), q = pt(rb, !down), flat = Math.abs(q[1] - p[1]) < 40;
      // En la misma línea, un arco por debajo del texto.
      if (flat) p[1] = q[1] = (Math.max(ra.last.bottom, rb.last.bottom) - o.top) / z;
      var tx = document.createElementNS(NS, 'text'), mid = [(p[0] + q[0]) / 2, (p[1] + q[1]) / 2];
      tx.setAttribute('class', 'cq-link-label'); tx.setAttribute('text-anchor', 'middle'); tx.textContent = ty.name; svg.appendChild(tx);
      var w = tx.getBBox ? tx.getBBox().width : ty.name.length * 6, at;
      function clamp(x) { return Math.max(w / 2 + 4, Math.min(right - w / 2 - 4, x)); }
      if (ldrag && ldrag.id === l.id && ldrag.at) at = ldrag.at;
      // Puesta a mano: a la misma distancia de sus segmentos, aunque el texto se recoloque.
      else if (l.dx !== null && l.dy !== null) at = [clamp(mid[0] + l.dx), mid[1] + l.dy];
      else {
        var far = Math.abs(q[1] - p[1]), x0 = flat ? mid[0] : Math.max(p[0], q[0]) + Math.min(90, 18 + far * .19) + w / 2, best = Infinity;
        (flat ? [0, 30, -30, 60, -60, 100, -100] : [0, 25, -25, 50, -50, 80, 120, 170, 230, 300, 380, 460]).forEach(function (dx) {
          (flat ? [18, 24, 12, 30, 40] : [0, 8, -8, 16, -16, 24, -24, 34, -34, 46, -46]).forEach(function (dy) {
            var x = clamp(x0 + dx), y = mid[1] + dy, cost = hidden(x, y, w) + (Math.abs(x - x0) + 2 * Math.abs(dy)) * .12;
            if (cost < best) { best = cost; at = [x, y]; }
          });
        });
      }
      placed.push([at[0] - w / 2, at[1] - 7, at[0] + w / 2, at[1] + 6]);
      // La curva pasa por la etiqueta.
      var c = [2 * at[0] - mid[0], 2 * at[1] - mid[1]], d = 'M' + p + ' Q' + c + ' ' + q;
      function el(cls) { var e = document.createElementNS(NS, 'path'); e.setAttribute('d', d); e.setAttribute('class', cls); return e; }
      var line = el('cq-link' + (ui.seg === l.from || ui.seg === l.to ? ' is-on' : ''));
      line.setAttribute('marker-end', 'url(#cq-arrow)');
      if (!ty.directed) line.setAttribute('marker-start', 'url(#cq-arrow)');
      tx.setAttribute('x', at[0]); tx.setAttribute('y', at[1] + 3);
      var hit = el('cq-link-hit');
      [hit, tx].forEach(function (e) {
        e.setAttribute('data-link', l.id);
        e.addEventListener('pointerdown', function (ev) {
          if (ev.button !== 0) return;
          ev.preventDefault(); ev.stopPropagation();
          ldrag = { id: l.id, x: ev.clientX, y: ev.clientY, from: at, mid: mid, at: null };
        });
      });
      svg.insertBefore(line, tx); svg.insertBefore(hit, tx);
    });
  }
  // Arrastrar una relación (la etiqueta o la línea) la cambia de sitio; un clic la abre.
  var ldrag = null;
  document.addEventListener('pointermove', function (ev) {
    if (!ldrag) return;
    var z = zoom(), dx = (ev.clientX - ldrag.x) / z, dy = (ev.clientY - ldrag.y) / z;
    if (!ldrag.at && Math.abs(dx) + Math.abs(dy) < 5) return;
    ldrag.at = [Math.max(10, ldrag.from[0] + dx), Math.max(4, ldrag.from[1] + dy)];
    drawLinks();
  });
  document.addEventListener('pointerup', function () {
    if (!ldrag) return;
    var g = ldrag, l = byId(S.linkList, g.id); ldrag = null; justSet = true;
    setTimeout(function () { justSet = false; }, 0);
    if (!l) return;
    if (!g.at) return linkDialog(l.from, l.to, l);
    l.dx = g.at[0] - g.mid[0]; l.dy = g.at[1] - g.mid[1];
    drawLinks(); op({ type: 'link_place', id: l.id, dx: l.dx, dy: l.dy });
  });
  window.addEventListener('resize', function () { if (ui.tab === 'docs') drawLinks(); if (S && ui.tab === 'codes' && ui.view === 'map') drawMap(); });

  function linkDialog(from, to, l) {
    var name, dir, a = seg(from), b = seg(to), cur = l ? l.type : (S.types[0] || {}).id;
    function quote(s) { return h('blockquote', { class: 'cq-quote' }, snippet(s, 140), h('footer', null, doc(s.doc).name)); }
    // Con varios códigos en un segmento, se puede decir a cuál se refiere.
    function codePick(s, value, field) {
      if (s.codes.length < 2) return null;
      return h('select', { class: 'form-select form-select-sm', 'aria-label': t('link_codes'), 'data-end': field, onchange: function (e) {
        ends[field] = e.target.value;
        if (l) { var o = { type: 'link_update', id: l.id }; o[field] = e.target.value; op(o); }
      } }, h('option', { value: '' }, t('link_any')), s.codes.map(function (c) { return h('option', { value: c.id, selected: c.id === value }, code(c.id).name); }));
    }
    function lone(s) { return s.codes.length === 1 ? s.codes[0].id : ''; }
    var ends = { from_code: l ? l.from_code : lone(a), to_code: l ? l.to_code : lone(b) }, pa = codePick(a, ends.from_code, 'from_code'), pb = codePick(b, ends.to_code, 'to_code');
    dialog(l ? t('links') : t('link_title'), function (close) {
      function go(o) {
        if (l) { o.type = 'link_update'; o.id = l.id; }
        else { o.type = 'link_add'; o.from = from; o.to = to; o.from_code = ends.from_code; o.to_code = ends.to_code; }
        op(o);
        close();
      }
      return [h('div', { class: 'cq-link-ends' }, h('small', null, t('link_from')), quote(a), pa ? h('label', { class: 'cq-end' }, h('small', null, t('link_codes')), pa) : null,
        h('small', null, t('link_to')), quote(b), pb ? h('label', { class: 'cq-end' }, h('small', null, t('link_codes')), pb) : null),
        h('div', { class: 'cq-type-list' }, S.types.map(function (x) {
          return h('button', { type: 'button', class: 'btn btn-sm ' + (l && x.id === cur ? 'btn-primary' : 'btn-outline-secondary'), onclick: function () { go({ link_type: x.id }); } }, (x.directed ? '→ ' : '↔ ') + x.name);
        })),
        h('div', { class: 'cq-type-new' }, name = h('input', { type: 'text', class: 'form-control form-control-sm', placeholder: t('link_new'), 'aria-label': t('type_name'),
          onkeydown: function (e) { if (e.key === 'Enter' && name.value.trim()) go({ new_type: name.value, directed: dir.value === '1' }); } }),
          dir = h('select', { class: 'form-select form-select-sm', 'aria-label': t('link_title') }, h('option', { value: '1' }, '→ ' + t('link_directed')), h('option', { value: '0' }, '↔ ' + t('link_mutual'))),
          btn(t('accept'), null, function () { if (name.value.trim()) go({ new_type: name.value, directed: dir.value === '1' }); }, 'btn-primary')),
        h('small', { class: 'cm-muted' }, t('type_help')),
        l && l.dx !== null ? btn(t('link_replace'), 'magic', function () { op({ type: 'link_place', id: l.id }); close(); }, 'btn-link') : null,
        l ? h('div', { class: 'cq-pop-foot' }, S.typeMap[l.type].directed ? btn(t('link_reverse'), 'arrow-left-right', function () { op({ type: 'link_update', id: l.id, reverse: true }); close(); }, 'btn-link') : null,
          btn(t('delete'), 'trash', function () { op({ type: 'link_delete', id: l.id }); close(); }, 'btn-link cq-danger')) : null];
    });
  }

  // Panel de códigos junto al texto ----------------------------------------------------------------------
  function shortcuts() { return visibleCodes().filter(function (c) { return !c.kids; }).slice(0, 10); }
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
      var keys = {}; shortcuts().forEach(function (c, i) { keys[c.id] = String((i + 1) % 10); });
      return [h('div', { class: 'cm-pane-head' }, t('codes')),
        S.codes.length > 12 ? h('input', { type: 'search', class: 'form-control form-control-sm cq-search', placeholder: t('search_codes'), 'aria-label': t('search_codes'), id: 'cq-code-search', value: ui.codeSearch,
          oninput: function (e) { ui.codeSearch = e.target.value; drawPanel(); } }) : null,
        !S.codes.length ? h('p', { class: 'cq-hint' }, t('code_panel_empty')) : null,
        h('ul', { class: 'cq-palette' }, visibleCodes().map(function (c) {
          return h('li', { style: 'padding-left:' + (c.depth * 14) + 'px' },
            c.kids ? mini(ui.collapsed[c.id] ? 'chevron-right' : 'chevron-down', c.name, function () { ui.collapsed[c.id] = !ui.collapsed[c.id]; drawPanel(); }) : h('span', { class: 'cq-nokids' }),
            h('button', { type: 'button', class: 'cq-code' + (c.kids ? ' is-parent' : '') + (active.indexOf(c.id) >= 0 ? ' is-on' : '') + (ui.emph === c.id ? ' is-emph' : ''), 'data-code': c.id, title: c.definition || path(c),
              onclick: function () { panelClick(c, active); } },
              h('span', { class: 'cq-dot', style: 'background:' + c.color }), h('span', { class: 'cq-code-name' }, c.name),
              here[c.id] ? h('span', { class: 'cq-count' }, here[c.id]) : null, keys[c.id] ? h('kbd', { title: t('code_key_tip', { n: keys[c.id] }) }, keys[c.id]) : null),
            c.levels.length ? h('span', { class: 'cq-levels' }, c.levels.map(function (l, i) {
              return h('button', { type: 'button', title: c.name + ': ' + l, 'aria-label': c.name + ': ' + l, onclick: function () { if (ui.pending || ui.seg) applyCode({ code: c.id }, i + 1); } }, i + 1);
            })) : null);
        }))];
    });
  }
  function panelClick(c, active) {
    if (ui.pending) return applyCode({ code: c.id });
    if (ui.seg) { if (active.indexOf(c.id) >= 0) op({ type: 'segment_remove_code', id: ui.seg, code: c.id }); else applyCode({ code: c.id }); return; }
    // Sin nada elegido, resalta todos los segmentos del código y de los que contiene.
    ui.emph = ui.emph === c.id ? null : c.id; ui.emphAt = 0;
    drawMain(); drawPanel();
    if (ui.emph) emphGo(0);
  }
  function emphSegs() {
    return codeSegs(ui.emph).filter(function (s) { return s.doc === ui.doc; }).sort(function (a, b) { return a.start - b.start; });
  }
  function emphGo(step) {
    var list = emphSegs();
    if (!list.length) return;
    ui.emphAt = (ui.emphAt + step + list.length) % list.length;
    if (step) drawMain();
    flash(list[ui.emphAt].start, list[ui.emphAt].end);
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
      return [h('div', { class: 'cq-side-head' }, h('div', { class: 'cq-seg-btns' }, ['codes', 'types', 'map'].map(function (v) {
        return h('button', { type: 'button', class: ui.view === v ? 'is-on' : '', 'data-code-view': v, onclick: function () { ui.view = v; ui.mapEdge = null; closePop(); drawTree(); drawCode(); } }, t('view_' + v));
      })), btn(t(ui.view === 'types' ? 'type_new' : 'new_code'), 'plus-lg', ui.view === 'types' ? newType : function () { newCode(''); }),
        ui.view === 'map' ? null : mini('box-arrow-in-down', t('book_import'), pickBook)),
      ui.view === 'map' ? mapSide() : ui.view === 'types' ? h('ul', { class: 'cq-tree' }, S.types.map(function (x) {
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
      function go() { if (!name.value.trim()) return; op({ type: 'code_add', name: name.value, parent: parent }, function (ok, id) { if (ok) { close(); if (ui.view === 'map') { op({ type: 'map_add', ids: [id] }); return; } ui.code = id; if (parent) ui.collapsed[parent] = false; drawTree(); drawCode(); } }); }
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
    if (ui.view === 'map') return drawMap();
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
            btn(t('split'), 'signpost-split', function () { splitCode(c); }),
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
  function quoteCard(s, inner, color) {
    var x = texts[s.doc];
    if (!x) send('cq_open', { id: s.doc, nonce: Math.random() });
    return h('blockquote', { class: 'cq-quote cq-go', tabindex: '0', role: 'button', title: t('go_text'), 'data-doc': s.doc, 'data-start': s.start, 'data-end': s.end, 'data-segid': s.id,
      style: 'border-color:' + (color || code(ui.code).color) },
      h('button', { type: 'button', class: 'cm-mini cq-star' + (s.quote ? ' is-on' : ''), title: t(s.quote ? 'quote' : 'quote_add'), 'aria-label': t(s.quote ? 'quote' : 'quote_add'), 'aria-pressed': s.quote ? 'true' : 'false',
        onclick: function (e) { e.stopPropagation(); op({ type: 'segment_quote', id: s.id, on: !s.quote }); } }, icon(s.quote ? 'star-fill' : 'star')),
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
    var links = S.linkList.filter(function (l) { return l.type === x.id; }), arrows = S.mapLinks.filter(function (l) { return l.type === x.id; });
    var others = S.types.filter(function (y) { return y.id !== x.id; }), sign = x.directed ? ' → ' : ' ↔ ';
    function set(k) { return function (v) { var o = { type: 'link_type_update', id: x.id }; o[k] = v; op(o, function (ok) { if (!ok) drawCode(); }); }; }
    return h('div', { class: 'cq-card' },
      h('div', { class: 'cq-card-head' }, h('b', { class: 'cq-arrow-ico' }, sign), textInput('cq-t-name', x.name, set('name'), { class: 'form-control cq-card-name', 'aria-label': t('type_name') })),
      h('div', { class: 'cq-card-row' },
        field(t('link_title'), h('select', { class: 'form-select form-select-sm', id: 'cq-t-dir', onchange: function (e) { op({ type: 'link_type_update', id: x.id, directed: e.target.value === '1' }); } },
          h('option', { value: '1', selected: x.directed }, '→ ' + t('link_directed')), h('option', { value: '0', selected: !x.directed }, '↔ ' + t('link_mutual')))),
        h('div', { class: 'cq-card-actions' },
          others.length ? h('select', { class: 'form-select form-select-sm cq-merge', id: 'cq-t-merge', 'aria-label': t('merge'), onchange: function (e) {
            var to = S.typeMap[e.target.value]; e.target.value = '';
            if (to) confirm(t('merge'), t('type_merge_ask', { a: x.name, b: to.name }), t('accept'), function () { op({ type: 'link_type_merge', id: x.id, to: to.id }, function (ok) { if (ok) { ui.type = to.id; drawTree(); drawCode(); } }); });
          } }, h('option', { value: '' }, t('merge')), others.map(function (y) { return h('option', { value: y.id }, y.name); })) : null,
          btn(t('split'), 'signpost-split', function () {
            splitDialog({ title: t('split_title', { name: x.name }), help: t('type_split_help', { name: x.name }), need: t('type_split_need'), label: t('type_split_new'),
              items: links.map(function (l) { var a = seg(l.from), b = seg(l.to); return { id: l.id, text: function () { return '«' + snippet(a, 110) + '»' + sign + '«' + snippet(b, 110) + '»'; }, sub: doc(a.doc).name }; })
                .concat(arrows.map(function (l) { return { id: l.id, text: function () { return code(l.from).name + sign + code(l.to).name; }, sub: t('view_map') }; })),
              save: function (parts, done) { op({ type: 'link_type_split', id: x.id, parts: parts.map(function (p) { return { name: p.name, links: p.ids }; }) }, function (ok) { if (ok) { done(); drawTree(); drawCode(); } }); } });
          }),
          btn(t('type_delete'), 'trash', function () { confirm(t('type_delete'), t('type_delete_ask', { name: x.name, n: links.length }), t('delete'), function () { ui.type = null; op({ type: 'link_type_delete', id: x.id }); }); }, 'btn-link cq-danger'))),
      field(t('definition'), memoInput('cq-t-def', x.definition, set('definition'), 2, '')),
      h('div', { class: 'cq-card-two' }, field(t('include'), memoInput('cq-t-inc', x.include, set('include'), 2, '')), field(t('exclude'), memoInput('cq-t-exc', x.exclude, set('exclude'), 2, ''))),
      field(t('example_field'), memoInput('cq-t-exa', x.example, set('example'), 2, '')),
      field(t('memo_type'), memoInput('cq-t-memo', x.memo, set('memo'), 2)),
      h('h3', null, t('type_links'), h('span', { class: 'cq-count' }, links.length)),
      links.map(function (l) { return h('div', { class: 'cq-link-card' }, quoteLink(seg(l.from)), h('b', null, sign), quoteLink(seg(l.to))); }),
      h('h3', null, t('type_arrows'), h('span', { class: 'cq-count' }, arrows.length)),
      arrows.map(function (l) { return h('p', { class: 'cq-type-arrow' }, code(l.from).name, h('b', null, sign), code(l.to).name, l.memo ? h('small', null, l.memo) : null); }));
  }
  function quoteLink(s) {
    var c = s.codes.length ? code(s.codes[0].id).color : '#999';
    return h('blockquote', { class: 'cq-quote cq-go', tabindex: '0', role: 'button', 'data-doc': s.doc, 'data-start': s.start, 'data-end': s.end, 'data-segid': s.id, style: 'border-color:' + c },
      h('p', null, snippet(s, 160)), h('footer', null, s.codes.map(function (k) { return code(k.id).name; }).join(', '), ' · ', doc(s.doc).name));
  }

  // ¿Hay participantes con varios documentos? Solo entonces cambia algo contar por unos u otros.
  function multi() { var seen = {}; return S.docs.some(function (d) { if (!d.participant) return false; if (seen[d.participant]) return true; seen[d.participant] = 1; return false; }); }
  // Casos: participantes o, sin identificador, documentos (quali_cases() en R).
  function caseOf(d) { return d.participant ? 'p:' + d.participant : 'd:' + d.id; }
  function cases() {
    var out = [], by = {};
    S.docs.forEach(function (d) { var k = caseOf(d); if (!by[k]) { by[k] = { id: k, label: d.participant || d.name, participant: d.participant, docs: [] }; out.push(by[k]); } by[k].docs.push(d); });
    return out;
  }

  // Opciones de las palabras (frecuentes y nube).
  function wordOptions() {
    return h('div', { class: 'cq-an-extra', id: 'cq-word-options' }, h('div', { class: 'cq-radios' }, ['all', 'coded'].map(function (v) {
      return h('label', null, h('input', { type: 'radio', name: 'cq-an-words_base', checked: AN.words_base === v, onchange: function () { setAn('words_base', v); } }), ' ', t('an_base_' + v)); })),
      h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN.stopwords, onchange: function (e) { setAn('stopwords', e.target.checked); } }), ' ', t('an_stop')),
      h('label', { class: 'cq-line' }, t('an_max'), ' ', h('input', { type: 'number', class: 'form-control form-control-sm cq-num', min: 5, max: 200, value: AN.max_words, onchange: function (e) { setAn('max_words', Math.max(1, +e.target.value || 30)); } })),
      h('label', null, t('an_speakers'), h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-an-exclude_speakers', value: AN.exclude_speakers, placeholder: t('an_speakers_ph'), oninput: function (e) { setAn('exclude_speakers', e.target.value, false); } })),
      AN.words && AN.cloud ? h('small', { class: 'cm-muted' }, t('an_words_both')) : null);
  }

  // Exportar -----------------------------------------------------------------------------
  function formats(name, value, change) {
    return h('div', { class: 'cq-radios cq-inline cq-formats' }, ['docx', 'pdf', 'html'].filter(function (f) { return f !== 'pdf' || hasPdf; }).map(function (f) {
      return h('label', null, h('input', { type: 'radio', name: name, value: f, checked: value === f, onchange: function () { change(f); } }), ' ', { docx: 'Word', pdf: 'PDF', html: t('format_html') }[f]);
    }));
  }
  function resultsExport() {
    var on = items.filter(function (x) { return !exDrop[x]; });
    return [formats('cq-ex-format', exFormat, function (f) { exFormat = f; }), hasPdf ? null : h('small', { class: 'cm-muted' }, t('no_pdf')),
      h('strong', { class: 'cq-sub' }, t('an_results_which')),
      items.length ? [h('div', { class: 'cq-all' }, btn(t('all'), null, function () { exDrop = {}; drawAnalysis(); }, 'btn-link'), btn(t('none'), null, function () { items.forEach(function (x) { exDrop[x] = 1; }); drawAnalysis(); }, 'btn-link')),
        h('ul', { class: 'cq-checks', id: 'cq-ex-list' }, items.map(function (x) {
          return h('li', null, h('label', null, h('input', { type: 'checkbox', checked: !exDrop[x], 'data-ex': x, onchange: function (e) { if (e.target.checked) delete exDrop[x]; else exDrop[x] = 1; drawAnalysis(); } }), ' ', x)); }))] : h('p', { class: 'cq-hint' }, t('an_results_none')),
      h('button', { type: 'button', class: 'btn btn-sm btn-primary', id: 'cq-ex-go', disabled: !on.length, onclick: function () { flushAn(); saveFile('results', 'QUALIA', exFormat, { format: exFormat, drop: Object.keys(exDrop) }); } }, icon('file-earmark-arrow-down'), ' ', t('export'))];
  }
  function docsDialog() {
    var pick = {}, fmt = 'docx', memos = false, comments = false, body = h('div', { class: 'cq-dialog-grid' });
    S.docs.forEach(function (d) { pick[d.id] = docSegs(d.id).length > 0; });
    function draw() {
      var n = S.docs.filter(function (d) { return pick[d.id]; }).length;
      redraw(body, function () {
        return [h('p', null, t('docs_export_help')), formats('cq-dx-format', fmt, function (f) { fmt = f; draw(); }), hasPdf ? null : h('small', { class: 'cm-muted' }, t('no_pdf')),
          fmt === 'docx' ? h('div', { class: 'cq-radios' }, [false, true].map(function (v) {
            return h('label', null, h('input', { type: 'radio', name: 'cq-dx-where', checked: comments === v, onchange: function () { comments = v; } }), ' ', t(v ? 'docs_comments' : 'docs_inline')); })) : null,
          h('label', null, h('input', { type: 'checkbox', id: 'cq-dx-memos', checked: memos, onchange: function (e) { memos = e.target.checked; } }), ' ', t('docs_memos')),
          h('div', { class: 'cq-all' }, btn(t('all'), null, function () { S.docs.forEach(function (d) { pick[d.id] = true; }); draw(); }, 'btn-link'), btn(t('none'), null, function () { pick = {}; draw(); }, 'btn-link')),
          h('ul', { class: 'cq-checks cq-doc-checks' }, S.docs.map(function (d) {
            return h('li', null, h('label', null, h('input', { type: 'checkbox', checked: !!pick[d.id], 'data-dx': d.id, onchange: function (e) { pick[d.id] = e.target.checked; draw(); } }), statusDot(d.status), d.name, h('small', { class: 'cm-muted' }, ' ' + docSegs(d.id).length + ' ' + t('segments')))); })),
          h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, function () { $('cq-dialog')._close(); }), h('button', { type: 'button', class: 'btn btn-sm btn-primary', id: 'cq-dx-go', disabled: !n, onclick: function () {
            var ids = S.docs.filter(function (d) { return pick[d.id]; }).map(function (d) { return d.id; });
            saveFile('docs', ids.length === 1 ? doc(ids[0]).name : t('docs_file'), fmt, { format: fmt, docs: ids, comments: comments, memos: memos }).then(function (ok) { if (ok) $('cq-dialog')._close(); });
          } }, icon('file-earmark-arrow-down'), ' ', t('export')))];
      });
    }
    draw();
    dialog(t('docs_export'), function () { return body; }, true);
  }

  // Buscar en todos los documentos y codificar lo encontrado -----------------------------------
  function searchDialog() {
    var term, unit = ui.findUnit || 'sentence', skip, list = h('div', { class: 'cq-find-list' }), foot = h('div'), rows = null, total = 0, off = {}, timer, asked = '';
    closePop();
    function key(r) { return r.doc + ' ' + r.start + ' ' + r.end; }
    function ask() {
      clearTimeout(timer);
      timer = setTimeout(function () {
        if (!term.value.trim()) { rows = null; draw(); return; }
        asked = String(Math.random()); send('cq_search', { term: term.value, unit: unit, skip: skip.value, nonce: asked });
      }, 250);
    }
    function chosen() { return (rows || []).filter(function (r) { return !off[key(r)]; }); }
    function marked(r) {
      var ch = Array.from(r.text), out = [], at = 0;
      r.hits.split(' ').map(function (x) { return x.split('-').map(Number); }).sort(function (a, b) { return a[0] - b[0]; }).forEach(function (m) {
        if (m[0] < at) return;
        out.push(ch.slice(at, m[0]).join(''), h('mark', null, ch.slice(m[0], m[1]).join(''))); at = m[1]; });
      return out.concat(ch.slice(at).join(''));
    }
    function draw() {
      redraw(list, function () {
        if (!rows) return h('p', { class: 'cq-hint' }, t('find_help'));
        if (!rows.length) return h('p', { class: 'cq-hint' }, t('find_none'));
        return S.docs.map(function (d) {
          var here = rows.filter(function (r) { return r.doc === d.id; });
          return here.length ? [h('h4', { class: 'cq-group' }, d.name, h('span', { class: 'cq-count' }, here.length)), here.map(function (r) {
            // Los códigos que ya tiene ese trozo del texto.
            var has = uniq([].concat.apply([], docSegs(d.id).filter(function (s) { return s.start < r.end && s.end > r.start; }).map(function (s) { return s.codes.map(function (c) { return c.id; }); })));
            return h('div', { class: 'cq-split-item' + (off[key(r)] ? ' is-off' : '') }, h('input', { type: 'checkbox', checked: !off[key(r)], 'aria-label': r.text, 'data-find': key(r), onchange: function (e) { if (e.target.checked) delete off[key(r)]; else off[key(r)] = 1; draw(); } }),
              h('span', null, marked(r), has.length ? h('small', null, has.map(function (c) { var k = code(c); return h('span', { class: 'cq-tag', style: 'background:' + alpha(k.color, .2) + ';border-color:' + k.color }, k.name); })) : null),
              mini('box-arrow-up-right', t('go_text'), function () { $('cq-dialog')._close(); goTo(d.id, r.start, r.end); }));
          })] : null;
        });
      });
      foot.textContent = '';
      var n = chosen().length;
      if (rows && rows.length) append(foot, [h('div', { class: 'cq-find-count' }, h('span', { id: 'cq-find-n' }, t('find_count', { n: n, t: total })), total > rows.length ? ' ' + t('find_max', { n: rows.length }) : null,
        btn(t('all'), null, function () { off = {}; draw(); }, 'btn-link'), btn(t('none'), null, function () { rows.forEach(function (r) { off[key(r)] = 1; }); draw(); }, 'btn-link')),
        n ? [h('strong', { class: 'cq-sub' }, t('find_code')), codeAdder(t('new_code_ph'), function (what) {
          var o = { type: 'segments_code', items: chosen().map(function (r) { return { doc: r.doc, start: r.start, end: r.end }; }) };
          Object.keys(what).forEach(function (k) { o[k] = what[k]; });
          op(o, function (ok, id) { if (ok) { notify(t('find_done', { n: n, code: code(id).name })); draw(); } });
        }, [], true)] : null]);
    }
    ui.onSearch = function (m) { if (!document.contains(list)) { ui.onSearch = null; return; } if (m.nonce !== asked) return; rows = m.rows; total = m.total; off = {}; draw(); };
    dialog(t('search_all'), function () {
      return [h('div', { class: 'cq-type-new' }, term = h('input', { type: 'search', class: 'form-control form-control-sm', id: 'cq-find-term', placeholder: t('find_ph'), 'aria-label': t('search_all'), oninput: ask }),
          h('select', { class: 'form-select form-select-sm', id: 'cq-find-unit', 'aria-label': t('find_unit'), onchange: function (e) { unit = ui.findUnit = e.target.value; ask(); } }, ['word', 'sentence', 'paragraph'].map(function (u) { return h('option', { value: u, selected: u === unit }, t('find_' + u)); }))),
        h('label', { class: 'cq-find-skip' }, h('small', null, t('an_speakers')), skip = h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-find-skip', placeholder: t('an_speakers_ph'), oninput: ask })), list, foot];
    }, true);
    draw();
  }

  // Participantes y sus atributos -------------------------------------------------------------
  function peopleDialog() {
    var body = h('div', { class: 'cq-people' }), vars = {}, open = false;
    closePop();
    function cell(c, a, i, j) {
      var vals = c.docs.map(function (d) { return d.attrs[a.name] || ''; }), same = vals.every(function (v) { return v === vals[0]; });
      return h('td', null, textInput('cq-pe-' + i + '-' + j, same ? vals[0] : '', function (v) { if (same || v) op({ type: 'case_attr', case: c.id, name: a.name, value: v }, function (ok) { if (!ok) draw(); }); },
        { 'aria-label': c.label + ': ' + a.name, inputmode: a.type === 'number' ? 'decimal' : null, placeholder: same ? null : t('people_mixed'), onpaste: function (e) { paste(e, i, j); } }));
    }
    // Pegar varias celdas copiadas de una hoja de cálculo.
    function paste(ev, i, j) {
      var tx = (ev.clipboardData || window.clipboardData).getData('text').replace(/\r/g, '').replace(/\n$/, '');
      if (!/[\t\n]/.test(tx)) return;
      ev.preventDefault(); ev.target.value = ev.target.defaultValue;
      var cs = cases(), ops = [];
      tx.split('\n').forEach(function (line, r) { line.split('\t').forEach(function (v, k) { var c = cs[i + r], a = S.attributes[j + k]; if (c && a) ops.push({ type: 'case_attr', case: c.id, name: a.name, value: v.trim() }); }); });
      if (ops.length) op(ops, draw);
    }
    function draw() {
      if (!document.contains(body) && body._shown) { ui.onState = null; return; }
      redraw(body, function () {
        var cs = cases(), picked = dsVars.filter(function (v) { return vars[v]; });
        return [h('p', null, t('people_help')),
          h('div', { class: 'cq-people-table' }, h('table', null, h('thead', null, h('tr', null, h('th', null, t('participant')), h('th', null, t('tab_docs')), S.attributes.map(function (a) { return h('th', null, a.name); }))),
            h('tbody', null, cs.map(function (c, i) {
              return h('tr', null, h('td', null, textInput('cq-pe-id-' + i, c.participant, function (v) { op({ type: 'case_rename', case: c.id, participant: v }); }, { 'aria-label': t('participant'), placeholder: t('people_none') })),
                h('td', { class: 'cq-people-docs' }, c.docs.map(function (d) { return d.name; }).join(', ')), S.attributes.map(function (a, j) { return cell(c, a, i, j); })); })))),
          h('div', { class: 'cq-type-new' }, btn(t('attr_add'), 'plus-lg', function () { attrDialog(peopleDialog); }),
            dsVars.length ? h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary', id: 'cq-pe-base', 'aria-expanded': open ? 'true' : 'false', onclick: function () { open = !open; draw(); } }, icon('table'), ' ', t('people_base')) : h('small', { class: 'cm-muted' }, t('people_no_base'))),
          open && dsVars.length ? h('div', { class: 'cq-filter-box' }, h('label', null, t('an_key'), h('select', { class: 'form-select form-select-sm', id: 'cq-pe-key', onchange: function (e) { ui.key = e.target.value; draw(); } },
              h('option', { value: '' }, t('cross_choose')), dsVars.map(function (v) { return h('option', { value: v, selected: v === ui.key }, v); }))),
            h('strong', { class: 'cq-sub' }, t('people_vars')), h('ul', { class: 'cq-checks cq-doc-checks cq-vars' }, dsVars.filter(function (v) { return v !== ui.key; }).map(function (v) {
              return h('li', null, h('label', null, h('input', { type: 'checkbox', checked: !!vars[v], 'data-var': v, onchange: function (e) { vars[v] = e.target.checked; draw(); } }), v)); })),
            h('button', { type: 'button', class: 'btn btn-sm btn-primary', id: 'cq-pe-go', disabled: !ui.key || !picked.length, onclick: function () { send('cq_attrs', { key: ui.key, vars: picked, nonce: Math.random() }); open = false; vars = {}; draw(); } }, t('people_bring'))) : null];
      });
    }
    draw();
    dialog(t('people'), function () { return body; }, 'xl');
    body._shown = true; ui.onState = draw;
  }

  // Libro de códigos de otro proyecto -----------------------------------------------------------
  function pickBook() { var f = $('cq_book'); if (f) { f.value = ''; f.click(); } }
  function bookDialog(m) {
    var on = {}, types = m.types > 0, by = {}, body = h('div', { class: 'cq-dialog-grid' });
    m.codes.forEach(function (c) { on[c.id] = true; by[c.id] = c; });
    function draw() {
      var n = m.codes.filter(function (c) { return on[c.id]; }).length;
      redraw(body, function () {
        return [h('p', null, t('book_help')), h('div', { class: 'cq-all' }, btn(t('all'), null, function () { m.codes.forEach(function (c) { on[c.id] = true; }); draw(); }, 'btn-link'), btn(t('none'), null, function () { on = {}; draw(); }, 'btn-link')),
          h('ul', { class: 'cq-checks cq-book-list' }, m.codes.map(function (c) {
            return h('li', { style: 'padding-left:' + c.depth * 18 + 'px' }, h('label', { title: c.definition || null }, h('input', { type: 'checkbox', checked: !!on[c.id], 'data-book': c.id, onchange: function (e) {
              // Con una categoría va lo que contiene; con un código, sus categorías.
              var set = [c.id]; m.codes.forEach(function (k) { if (set.indexOf(k.parent) >= 0) set.push(k.id); });
              set.forEach(function (k) { on[k] = e.target.checked; });
              if (e.target.checked) for (var p = c.parent; p; p = by[p].parent) on[p] = true;
              draw();
            } }), h('span', { class: 'cq-dot', style: 'background:' + c.color }), ' ', c.name, c.same ? h('small', { class: 'cm-muted' }, ' (' + t('book_same') + ')') : null)); })),
          m.types ? h('label', null, h('input', { type: 'checkbox', checked: types, onchange: function (e) { types = e.target.checked; draw(); } }), ' ', t('book_types', { n: m.types })) : null,
          h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, function () { $('cq-dialog')._close(); }), h('button', { type: 'button', class: 'btn btn-sm btn-primary', id: 'cq-book-go', disabled: !n && !types, onclick: function () {
            send('cq_book_add', { codes: m.codes.filter(function (c) { return on[c.id]; }).map(function (c) { return c.id; }), types: types, nonce: Math.random() }); $('cq-dialog')._close(); } }, t('book_add')))];
      });
    }
    draw();
    dialog(t('book_title', { name: m.name }), function () { return body; }, true);
  }

  // Pestaña Matriz: un resumen por caso y categoría ------------------------------------------------
  function matrixCodes() {
    var own = S.codes.filter(function (c) { return S.matrix.indexOf(c.id) >= 0; });
    return own.length ? own : S.codes.filter(function (c) { return !c.parent; });
  }
  function summary(c, k) { for (var i = 0; i < S.summaries.case.length; i++) if (S.summaries.case[i] === c && S.summaries.code[i] === k) return S.summaries.text[i]; return ''; }
  function cellSegs(c, k) { var ids = c.docs.map(function (d) { return d.id; }); return codeSegs(k).filter(function (s) { return ids.indexOf(s.doc) >= 0; }).sort(function (a, b) { return ids.indexOf(a.doc) - ids.indexOf(b.doc) || a.start - b.start; }); }
  function drawMatrix() { drawMatrixSide(); drawMatrixMain(); }
  function drawMatrixSide() {
    var cols = matrixCodes().map(function (c) { return c.id; });
    redraw($('cq-mx-side'), function () {
      var c = ui.mx ? cases().filter(function (x) { return x.id === ui.mx.case; })[0] : null, k = ui.mx ? code(ui.mx.code) : null, list = c && k ? cellSegs(c, k.id) : [];
      return [h('div', { class: 'cq-an-body' },
        h('details', { class: 'cq-mx-cols', open: !ui.collapsed['mx-cols'], ontoggle: function (e) { ui.collapsed['mx-cols'] = !e.target.open; } }, h('summary', null, t('mx_cols')),
          !S.codes.length ? h('p', { class: 'cq-hint' }, t('code_tree_empty')) : h('ul', { class: 'cq-checks' }, S.codes.map(function (x) {
            return h('li', { style: 'padding-left:' + x.depth * 16 + 'px' }, h('label', null, h('input', { type: 'checkbox', checked: cols.indexOf(x.id) >= 0, 'data-mx-code': x.id, onchange: function (e) {
              op({ type: 'matrix_codes', codes: e.target.checked ? cols.concat([x.id]) : cols.filter(function (z) { return z !== x.id; }) }); } }), h('span', { class: 'cq-dot', style: 'background:' + x.color }), ' ', x.name)); }))),
        c && k ? [h('h3', { class: 'cq-mx-head' }, c.label, ' · ', k.name, h('span', { class: 'cq-count' }, list.length)),
          list.length ? list.map(function (s) { return quoteCard(s, descendants(k.id), k.color); }) : h('p', { class: 'cq-hint' }, t('mx_no_segments'))] : h('p', { class: 'cq-hint' }, t('mx_pick')))];
    });
  }
  // Número de segmentos de una celda: al pulsarlo, se leen debajo del resumen.
  function mxSegments(c, k, n) {
    var id = c.id + '|' + k.id, on = !!ui.mxOpen[id] && n > 0, label = n + ' ' + t(n === 1 ? 'segment' : 'segments');
    if (!n) return h('span', { class: 'cq-count' }, label);
    // Fuera del recorrido con Tab, que va de un resumen al siguiente.
    return [h('button', { type: 'button', tabindex: '-1', class: 'cq-count cq-mx-n' + (on ? ' is-on' : ''), 'aria-expanded': on ? 'true' : 'false', title: t(on ? 'mx_hide' : 'mx_show'),
      onclick: function () { if (on) delete ui.mxOpen[id]; else ui.mxOpen[id] = true; drawMatrixMain(); } }, icon(on ? 'chevron-up' : 'chevron-down'), ' ', label),
      on ? h('div', { class: 'cq-mx-list' }, cellSegs(c, k.id).map(function (s) { return quoteCard(s, descendants(k.id), k.color); })) : null];
  }
  function drawMatrixMain() {
    redraw($('cq-mx-main'), function () {
      var cs = cases(), cols = matrixCodes();
      if (!cs.length || !cols.length) return h('div', { class: 'cq-empty' }, icon('grid-3x3'), h('p', null, t('mx_empty')));
      return [h('p', { class: 'cq-mx-help' }, t('mx_help')), h('table', { class: 'cq-matrix' },
        h('thead', null, h('tr', null, h('th', null, t('mx_case')), cols.map(function (k) { return h('th', { title: k.definition || path(k) }, h('span', { class: 'cq-dot', style: 'background:' + k.color }), ' ', k.name); }))),
        h('tbody', null, cs.map(function (c, i) {
          return h('tr', null, h('th', { scope: 'row' }, c.label, c.participant ? h('small', null, c.docs.map(function (d) { return d.name; }).join(', ')) : null), cols.map(function (k, j) {
            var n = cellSegs(c, k.id).length, on = ui.mx && ui.mx.case === c.id && ui.mx.code === k.id;
            return h('td', { class: on ? 'is-active' : '' }, h('textarea', { id: 'cq-mx-' + i + '-' + j, value: summary(c.id, k.id), 'aria-label': c.label + ', ' + k.name, placeholder: n ? t('mx_ph') : '',
              onfocus: function (e) {
                if (ui.mx && ui.mx.case === c.id && ui.mx.code === k.id) return;
                ui.mx = { case: c.id, code: k.id };
                document.querySelectorAll('.cq-matrix td.is-active').forEach(function (z) { z.classList.remove('is-active'); });
                e.target.closest('td').classList.add('is-active'); drawMatrixSide();
              },
              onchange: function (e) { op({ type: 'summary_set', case: c.id, code: k.id, text: e.target.value }); } }), mxSegments(c, k, n));
          })); })))];
    });
  }

  // Pestaña Memos: diario y todos los memos ----------------------------------------------------------
  function allMemos() {
    var out = [];
    function put(kind, id, title, text, save, go, extra) { out.push({ kind: kind, id: kind + '-' + id, title: title, text: text, save: save, go: go, extra: extra }); }
    S.diary.slice().reverse().forEach(function (n) {
      put('diary', n.id, n.created, n.text, function (v) { op(v.trim() ? { type: 'diary_update', id: n.id, text: v } : { type: 'diary_delete', id: n.id }); }, null, { edited: n.edited, del: function () { confirm(t('delete'), t('diary_delete_ask'), t('delete'), function () { op({ type: 'diary_delete', id: n.id }); }); } }); });
    put('project', 'p', t('memo_project'), S.memo, function (v) { op({ type: 'memo', memo: v }); });
    S.docs.forEach(function (d) { if (d.memo) put('docs', d.id, d.name, d.memo, function (v) { op({ type: 'doc_update', id: d.id, memo: v }); }, function () { ui.details = true; setTab('docs'); openDoc(d.id); }); });
    S.codes.forEach(function (c) { if (c.memo) put('codes', c.id, path(c), c.memo, function (v) { op({ type: 'code_update', id: c.id, memo: v }); }, function () { ui.view = 'codes'; ui.code = c.id; setTab('codes'); }); });
    S.types.forEach(function (x) { if (x.memo) put('types', x.id, x.name, x.memo, function (v) { op({ type: 'link_type_update', id: x.id, memo: v }); }, function () { ui.view = 'types'; ui.type = x.id; setTab('codes'); }); });
    S.docs.forEach(function (d) { docSegs(d.id).sort(function (a, b) { return a.start - b.start; }).forEach(function (s) {
      if (s.memo) put('segments', s.id, d.name, s.memo, function (v) { op({ type: 'segment_memo', id: s.id, memo: v }); }, function () { goTo(s.doc, s.start, s.end, s.id); }, { quote: '«' + snippet(s, 160) + '»', codes: s.codes }); }); });
    S.mapLinks.forEach(function (l) { if (l.memo) put('map', l.id, code(l.from).name + (S.typeMap[l.type].directed ? ' → ' : ' ↔ ') + code(l.to).name, l.memo, function (v) { op({ type: 'code_link_update', id: l.id, memo: v }); }, function () { ui.view = 'map'; setTab('codes'); }); });
    return out;
  }
  function drawMemos() {
    var all = allMemos(), kinds = ['diary', 'project', 'docs', 'codes', 'types', 'segments', 'map'], sel = ui.memoKinds || kinds, q = fold(ui.memoSearch);
    redraw($('cq-memo-side'), function () {
      return [h('div', { class: 'cq-an-body' }, h('input', { type: 'search', class: 'form-control form-control-sm', id: 'cq-memo-search', placeholder: t('memo_search'), 'aria-label': t('memo_search'), value: ui.memoSearch, oninput: function (e) { ui.memoSearch = e.target.value; drawMemos(); } }),
        h('ul', { class: 'cq-checks cq-memo-kinds' }, kinds.map(function (k) {
          var n = all.filter(function (m) { return m.kind === k && m.text; }).length;
          return h('li', null, h('label', null, h('input', { type: 'checkbox', checked: sel.indexOf(k) >= 0, 'data-memo-kind': k, onchange: function (e) { ui.memoKinds = kinds.filter(function (z) { return z === k ? e.target.checked : sel.indexOf(z) >= 0; }); drawMemos(); } }), ' ', t('mk_' + k), h('span', { class: 'cq-count' }, n))); })),
        h('p', { class: 'cq-hint' }, t('memo_help')))];
    });
    redraw($('cq-memo-main'), function () {
      var note;
      function add() { if (!note.value.trim()) return; op({ type: 'diary_add', text: note.value }, function (ok) { if (ok) { var n = $('cq-diary-new'); if (n) n.value = ''; } }); }
      return h('div', { class: 'cq-card' }, sel.indexOf('diary') >= 0 ? h('div', { class: 'cq-diary-new' }, note = memoInput('cq-diary-new', '', function () {}, 3, t('diary_ph')), btn(t('diary_add'), 'plus-lg', add, 'btn-primary')) : null,
        kinds.filter(function (k) { return sel.indexOf(k) >= 0; }).map(function (k) {
          var here = all.filter(function (m) { return m.kind === k && (!q || fold(m.title + ' ' + m.text).indexOf(q) >= 0); });
          return here.length ? h('section', null, h('h3', null, t('mk_' + k)), here.map(function (m) {
            var x = m.extra || {};
            return h('div', { class: 'cq-memo-card', 'data-memo': m.id }, h('header', null, h('strong', null, m.title), x.edited ? h('small', null, t('diary_edited', { d: x.edited })) : null,
              m.go ? mini('box-arrow-up-right', t('memo_go'), m.go) : null, x.del ? mini('trash', t('delete'), x.del) : null),
              x.quote ? h('p', { class: 'cq-memo-quote' }, x.quote, ' ', x.codes.map(function (c) { var z = code(c.id); return h('span', { class: 'cq-tag', style: 'background:' + alpha(z.color, .2) + ';border-color:' + z.color }, z.name); })) : null,
              memoInput('cq-m-' + m.id, m.text, m.save, Math.min(10, Math.max(2, m.text.split('\n').length + Math.floor(m.text.length / 95)))));
          })) : null;
        }));
    });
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
      return [
        section('an_codes', false, [S.codes.length ? picker('codes', S.codes) : h('p', { class: 'cq-hint' }, t('code_tree_empty')),
          h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN.subcodes, onchange: function (e) { setAn('subcodes', e.target.checked); } }), ' ', t('an_subcodes'))]),
        section('an_types', false, picker('links', S.types)),
        section('an_docs', false, docPicker().concat(multi() ? [h('strong', { class: 'cq-sub' }, t('an_unit'), tip(t('an_unit_tip'))), radio('unit', ['document', 'participant'], 'an_unit_')] : [])),
        section('an_list', false, [
          check('segments', true, [radio('match', ['any', 'all'], 'an_match_'), text('contains', t('an_contains') + '…')]),
          check('freq', true), check('matrix', true),
          check('cross', true, crossControls()),
          check('cooc', true, radio('cooc_by', ['overlap', 'document'], 'an_cooc_')),
          check('map', true), check('relations', true), check('line', true), check('codebook', true), check('summary', true), check('quotes', true)]),
        section('an_text', false, [
          check('words'), AN.words ? wordOptions() : null, check('cloud'), AN.cloud && !AN.words ? wordOptions() : null,
          check('kwic', true, text('term', t('an_term')))]),
        section('an_export', false, [h('p', { class: 'cq-hint' }, t('an_export_help')),
          ['m_presence', 'm_n', 'm_rate', 'm_pct'].map(function (k) {
            return h('label', { class: 'cq-line' }, h('input', { type: 'checkbox', checked: AN[k], onchange: function (e) { setAn(k, e.target.checked); } }), ' ', t('an_' + k)); }),
          btn(t('an_to_new'), 'table', function () { flushAn(); send('cq_export', { to: 'new', nonce: Math.random() }); }, 'btn-primary'),
          dsVars.length ? h('div', { class: 'cq-merge-box' }, h('select', { class: 'form-select form-select-sm', id: 'cq-key', 'aria-label': t('an_key'), onchange: function (e) { ui.key = e.target.value; } },
            h('option', { value: '' }, t('an_key') + '…'), dsVars.map(function (v) { return h('option', { value: v, selected: v === ui.key }, v); })),
            btn(t('an_to_merge'), 'node-plus', function () { flushAn(); send('cq_export', { to: 'merge', key: $('cq-key').value, nonce: Math.random() }); })) : null,
          btn(t('an_csv'), 'filetype-csv', function () { flushAn(); saveFile('csv', 'QUALIA', 'csv'); })]),
        section('an_results', false, resultsExport())
      ];
    });
  }
  // Documentos que entran: filtros y, para añadir o quitar sueltos, la lista.
  function docIncluded(d) {
    var f = docMatches(d, { status: AN.doc_status, attrs: AN.doc_filters }, false);
    return { on: (f || AN.doc_add.indexOf(d.id) >= 0) && AN.doc_remove.indexOf(d.id) < 0, rule: f };
  }
  function docPicker() {
    var inc = {}, n = 0, q = fold(ui.anSearch || '');
    S.docs.forEach(function (d) { inc[d.id] = docIncluded(d); if (inc[d.id].on) n++; });
    var manual = S.docs.some(function (d) { return inc[d.id].on !== inc[d.id].rule; });
    return [h('p', { class: 'cq-doc-total' }, h('strong', { id: 'cq-an-total' }, t('filter_count', { n: n, t: S.docs.length })), tip(t('an_docs_tip'))),
      filterControls({ status: AN.doc_status, attrs: AN.doc_filters }, 'cq-g', function (f) { AN.doc_status = f.status; setAn('doc_filters', f.attrs); }),
      S.docs.length > 6 ? h('input', { type: 'search', class: 'form-control form-control-sm', id: 'cq-an-search', placeholder: t('search_docs'), 'aria-label': t('search_docs'), value: ui.anSearch || '',
        oninput: function (e) { ui.anSearch = e.target.value; drawAnalysis(); } }) : null,
      h('ul', { class: 'cq-checks cq-doc-checks' }, S.docs.filter(function (d) { return !q || fold(d.name + ' ' + d.participant).indexOf(q) >= 0; }).map(function (d) {
        var i = inc[d.id];
        return h('li', null, h('label', null, h('input', { type: 'checkbox', checked: i.on, 'data-doc-in': d.id, onchange: function (e) {
          var on = e.target.checked, a = AN.doc_add.filter(function (z) { return z !== d.id; }), r = AN.doc_remove.filter(function (z) { return z !== d.id; });
          if (on && !i.rule) a.push(d.id);
          if (!on && i.rule) r.push(d.id);
          AN.doc_add = a; setAn('doc_remove', r);
        } }), statusDot(d.status), d.name, i.on !== i.rule ? h('small', { class: 'cm-muted' }, ' (' + t(i.on ? 'added' : 'removed') + ')') : null));
      })),
      h('small', { class: 'cm-muted' }, t('an_docs_manual')),
      manual ? btn(t('an_docs_reset'), 'arrow-counterclockwise', function () { AN.doc_add = []; setAn('doc_remove', []); }, 'btn-link') : null];
  }
  function crossControls() {
    var opts = [['codes', t('cross_codes')]];
    S.codes.forEach(function (c) { if (c.kids) opts.push(['cat:' + c.id, t('cross_cat', { n: c.name })]); });
    S.codes.forEach(function (c) { if (c.levels.length) opts.push(['lev:' + c.id, t('cross_lev', { n: c.name })]); });
    S.attributes.forEach(function (a) { opts.push(['attr:' + a.name, t('cross_attr', { n: a.name })]); });
    function pick(k, first) {
      return h('label', { class: 'cq-cross' }, h('span', null, t(k)), h('select', { class: 'form-select form-select-sm', id: 'cq-' + k, onchange: function (e) {
        // Con un atributo en las columnas, lo habitual es comparar los grupos.
        if (k === 'cross_cols') AN.cross_pct = e.target.value.indexOf('attr:') === 0 ? 'col' : 'row';
        setAn(k, e.target.value);
      } }, first ? h('option', { value: '' }, first) : null, opts.map(function (o) { return h('option', { value: o[0], selected: AN[k] === o[0] }, o[1]); })));
    }
    function sel(k, vals) { return h('select', { class: 'form-select form-select-sm', id: 'cq-' + k, 'aria-label': t('cross_by'), onchange: function (e) { setAn(k, e.target.value); } },
      vals.map(function (v) { return h('option', { value: v, selected: AN[k] === v }, t(k + '_' + v)); })); }
    // Por segmentos, el % de columna solo se ofrece con un atributo en las columnas.
    var col = AN.cross_by !== 'segment' || AN.cross_cols.indexOf('attr:') === 0;
    if (!col && AN.cross_pct === 'col') AN.cross_pct = 'row';
    return [pick('cross_rows'), pick('cross_cols', t('cross_choose')), h('label', { class: 'cq-cross' }, h('span', null, t('cross_by')), sel('cross_by', ['segment', 'document'].concat(multi() ? ['participant'] : []))),
      sel('cross_pct', ['none', 'row'].concat(col ? ['col'] : []))];
  }
  function flushAn() { clearTimeout(anTimer); send('cq_analysis', AN); }

  // Mapa de códigos ------------------------------------------------------------------------------------------------------------
  // Mismas medidas y curvas que quali_map_plot() en R.
  function wrap(s, w) {
    var out = [], line = '';
    s.split(/\s+/).forEach(function (x) { if (line && (line + ' ' + x).length >= w) { out.push(line); line = x; } else line = line ? line + ' ' + x : x; });
    return out.concat(line ? [line] : []);
  }
  function mapBox(c) { var l = wrap(c.name, 22); return { lines: l, w: Math.max(84, 7.4 * Math.max.apply(null, l.map(function (x) { return x.length; })) + 26), h: 16 * l.length + 16 }; }
  function mapCurve(p, q, bp, bq, bow, by) {
    var dx = q[0] - p[0], dy = q[1] - p[1], len = Math.max(1, Math.sqrt(dx * dx + dy * dy));
    var c = [(p[0] + q[0]) / 2 - dy / len * bow, (p[1] + q[1]) / 2 + dx / len * bow];
    function edge(f, b) {
      var v = [c[0] - f[0], c[1] - f[1]], s = Math.min(1, v[0] ? (b.w / 2 + 4) / Math.abs(v[0]) : 1e9, v[1] ? (b.h / 2 + 4) / Math.abs(v[1]) : 1e9);
      return [f[0] + v[0] * s, f[1] + v[1] * s];
    }
    if (by && by[0] !== null && by[1] !== null) {
      // Movida a mano: la curva pasa por ese punto (como quali_map_curve() en R).
      var m = [Math.max(10, (p[0] + q[0]) / 2 + (dx * by[0] - dy * by[1]) / len), Math.max(10, (p[1] + q[1]) / 2 + (dy * by[0] + dx * by[1]) / len)];
      c = [2 * m[0] - (p[0] + q[0]) / 2, 2 * m[1] - (p[1] + q[1]) / 2];
      for (var k = 0; k < 12; k++) { var e1 = edge(p, bp), e2 = edge(q, bq); c = [(4 * m[0] - e1[0] - e2[0]) / 2, (4 * m[1] - e1[1] - e2[1]) / 2]; }
    }
    var a = edge(p, bp), z = edge(q, bq);
    return { a: a, c: c, z: z, mid: [(a[0] + 2 * c[0] + z[0]) / 4, (a[1] + 2 * c[1] + z[1]) / 4] };
  }
  function mapBows() {
    var n = {}, k = {};
    function key(l) { return [l.from, l.to].sort().join(' '); }
    S.mapLinks.forEach(function (l) { n[key(l)] = (n[key(l)] || 0) + 1; });
    return S.mapLinks.map(function (l) {
      var y = key(l); k[y] = (k[y] || 0) + 1;
      var b = n[y] === 1 ? 26 : (k[y] - (n[y] + 1) / 2) * 56;
      return l.from <= l.to ? b : -b;
    });
  }
  // Relaciones entre segmentos que van de un código a otro (quali_map_support()).
  function endCodes(s, given) {
    if (given) return [given];
    var plain = s.codes.filter(function (c) { return !code(c.id).levels.length; });
    return (plain.length ? plain : s.codes).map(function (c) { return c.id; });
  }
  function mapSupport(m) {
    var a = descendants(m.from), b = descendants(m.to);
    function any(x, set) { return x.some(function (z) { return set.indexOf(z) >= 0; }); }
    return S.linkList.filter(function (l) {
      var f = endCodes(seg(l.from), l.from_code), z = endCodes(seg(l.to), l.to_code);
      return (any(f, a) && any(z, b)) || (!S.typeMap[l.type].directed && any(f, b) && any(z, a));
    });
  }
  function mapSide() {
    return [!S.codes.length ? h('p', { class: 'cq-hint' }, t('code_tree_empty')) : h('div', { class: 'cq-all cq-map-all' }, btn(t('map_add_all'), null, function () { op({ type: 'map_add', ids: S.codes.map(function (c) { return c.id; }) }); }, 'btn-link')),
      h('ul', { class: 'cq-checks cq-map-codes' }, S.codes.map(function (c) {
        return h('li', { style: 'padding-left:' + (c.depth * 16) + 'px' }, h('label', null, h('input', { type: 'checkbox', checked: !!S.mapPos[c.id], 'data-map-code': c.id, onchange: function (e) {
          op({ type: e.target.checked ? 'map_add' : 'map_remove', ids: [c.id] }); } }), h('span', { class: 'cq-dot', style: 'background:' + c.color }), ' ', c.name));
      }))];
  }
  var NS = 'http://www.w3.org/2000/svg';
  function sv(tag, attrs, text) { var e = document.createElementNS(NS, tag); Object.keys(attrs).forEach(function (k) { e.setAttribute(k, attrs[k]); }); if (text !== undefined) e.textContent = text; return e; }
  function drawMap() {
    var main = $('cq-codes-main'), old = main.querySelector('.cq-map-scroll'), top = old ? old.scrollTop : 0, left = old ? old.scrollLeft : 0;
    main.textContent = '';
    var ids = Object.keys(S.mapPos);
    function tog(m) { return h('button', { type: 'button', class: ui.mapMode === m ? 'is-on' : '', 'data-map-mode': m, title: t('map_' + m + '_tip'), 'aria-pressed': ui.mapMode === m ? 'true' : 'false',
      onclick: function () { ui.mapMode = m; closePop(); drawMap(); } }, icon(m === 'move' ? 'arrows-move' : 'bezier2'), ' ', t('map_' + m)); }
    append(main, h('div', { class: 'cq-toolbar cq-map-bar' }, h('div', { class: 'cq-tools' }, h('div', { class: 'cq-seg-btns', role: 'group' }, tog('move'), tog('link')),
      btn(t('map_layout'), 'grid', function () { op({ type: 'map_layout' }); }, null, t('map_layout_tip')),
      h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary cq-toggle' + (ui.mapParents ? ' is-on' : ''), title: t('map_parents_tip'), 'aria-pressed': ui.mapParents ? 'true' : 'false',
        onclick: function () { ui.mapParents = !ui.mapParents; send('cq_map_parents', ui.mapParents); drawMap(); } }, icon('diagram-2'), ' ', t('map_parents'))),
      ids.length ? btn(t('map_png'), 'image', function () { saveFile('map', t('an_map'), 'png', { parents: ui.mapParents }); }) : null));
    if (!ids.length) { append(main, h('div', { class: 'cq-empty' }, icon('diagram-3'), h('p', null, t('map_empty')))); return; }
    var scroll = h('div', { class: 'cq-map-scroll' }), svg = sv('svg', { id: 'cq-map', class: 'mode-' + ui.mapMode });
    scroll.appendChild(svg); main.appendChild(scroll);
    svg.innerHTML = '<defs><marker id="cq-map-arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="10" markerHeight="10" markerUnits="userSpaceOnUse" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z"/></marker></defs>';
    var box = {}, W = scroll.clientWidth - 4, H = scroll.clientHeight - 4;
    ids.forEach(function (i) { box[i] = mapBox(code(i)); W = Math.max(W, S.mapPos[i][0] + box[i].w / 2 + 60); H = Math.max(H, S.mapPos[i][1] + box[i].h / 2 + 60); });
    var bows = mapBows(), curves = S.mapLinks.map(function (l, i) {
      var c = mapCurve(S.mapPos[l.from], S.mapPos[l.to], box[l.from], box[l.to], bows[i], [l.dx, l.dy]);
      W = Math.max(W, c.mid[0] + 60); H = Math.max(H, c.mid[1] + 40);
      return c;
    });
    svg.setAttribute('width', W); svg.setAttribute('height', H);
    if (ui.mapParents) ids.forEach(function (i) {
      var p = code(i).parent;
      if (p && S.mapPos[p]) svg.appendChild(sv('line', { x1: S.mapPos[p][0], y1: S.mapPos[p][1], x2: S.mapPos[i][0], y2: S.mapPos[i][1], class: 'cq-map-parent' }));
    });
    S.mapLinks.forEach(function (l, i) {
      var c = curves[i], ty = S.typeMap[l.type], n = mapSupport(l).filter(function (x) { return x.type === l.type; }).length;
      var d = 'M' + c.a + ' Q' + c.c + ' ' + c.z, on = ui.mapEdge === l.id || (edrag && edrag.id === l.id) ? ' is-on' : '';
      var line = sv('path', { d: d, class: 'cq-map-link' + on, 'marker-end': 'url(#cq-map-arrow)' });
      if (!ty.directed) line.setAttribute('marker-start', 'url(#cq-map-arrow)');
      svg.appendChild(line);
      var hit = sv('path', { d: d, class: 'cq-link-hit', 'data-edge': l.id, tabindex: '0', role: 'button', 'aria-label': code(l.from).name + ' – ' + ty.name + ' – ' + code(l.to).name });
      svg.appendChild(hit);
      svg.appendChild(sv('text', { x: c.mid[0], y: c.mid[1] + 4, class: 'cq-map-label', 'data-edge': l.id, 'text-anchor': 'middle' }, ty.name + (n ? ' (' + n + ')' : '')));
    });
    ids.forEach(function (i) {
      var c = code(i), b = box[i], g = sv('g', { class: 'cq-map-node' + (ui.mapSel[i] ? ' is-selected' : ''), 'data-code': i, transform: 'translate(' + S.mapPos[i] + ')', tabindex: '0', role: 'button', 'aria-label': c.name });
      g.appendChild(sv('rect', { x: -b.w / 2, y: -b.h / 2, width: b.w, height: b.h, rx: 6, style: 'stroke:' + c.color }));
      b.lines.forEach(function (x, k) { g.appendChild(sv('text', { x: 0, y: (k - (b.lines.length - 1) / 2) * 16 + 4.5, 'text-anchor': 'middle' }, x)); });
      svg.appendChild(g);
    });
    scroll.scrollTop = top; scroll.scrollLeft = left;
  }
  // Arrastrar una flecha (la línea o su nombre) cambia su curva; un clic la abre.
  var edrag = null, edragged = false;
  document.addEventListener('pointerdown', function (ev) {
    edragged = false;
    var e = ev.button === 0 && ev.target.closest && ev.target.closest('#cq-map [data-edge]'), l = e && byId(S.mapLinks, e.getAttribute('data-edge'));
    if (!l) return;
    ev.preventDefault();
    var c = mapCurve(S.mapPos[l.from], S.mapPos[l.to], mapBox(code(l.from)), mapBox(code(l.to)), mapBows()[S.mapLinks.indexOf(l)], [l.dx, l.dy]);
    edrag = { id: l.id, at: mapPoint(ev), from: c.mid, was: [l.dx, l.dy], moved: false };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!edrag || !$('cq-map')) return;
    var l = byId(S.mapLinks, edrag.id), p = mapPoint(ev), x = p[0] - edrag.at[0], y = p[1] - edrag.at[1];
    if (!l || (!edrag.moved && Math.abs(x) + Math.abs(y) < 5)) return;
    if (!edrag.moved) {
      edrag.moved = true; ui.mapEdge = null;
      if (document.activeElement) document.activeElement.blur();
      closePop();
    }
    var a = S.mapPos[l.from], b = S.mapPos[l.to], ux = b[0] - a[0], uy = b[1] - a[1], len = Math.max(1, Math.sqrt(ux * ux + uy * uy));
    x = Math.max(10, edrag.from[0] + x) - (a[0] + b[0]) / 2; y = Math.max(10, edrag.from[1] + y) - (a[1] + b[1]) / 2;
    l.dx = (x * ux + y * uy) / len; l.dy = (y * ux - x * uy) / len;
    drawMap();
  });
  function edgeDrop(keep) {
    if (!edrag) return;
    var g = edrag, l = byId(S.mapLinks, g.id); edrag = null;
    if (!g.moved) return;
    edragged = true;
    if (l && !keep) { l.dx = g.was[0]; l.dy = g.was[1]; }
    if (ui.tab === 'codes' && ui.view === 'map') drawMap();
    if (l && keep) op({ type: 'code_link_place', id: l.id, dx: l.dx, dy: l.dy });
  }
  document.addEventListener('pointerup', function () { edgeDrop(true); });
  document.addEventListener('pointercancel', function () { edgeDrop(false); });
  var mdrag = null;
  function paintMapSel() { document.querySelectorAll('.cq-map-node').forEach(function (n) { n.classList.toggle('is-selected', !!ui.mapSel[n.getAttribute('data-code')]); }); }
  function mapPoint(ev) { var r = $('cq-map').getBoundingClientRect(), z = zoom(); return [(ev.clientX - r.left) / z, (ev.clientY - r.top) / z]; }
  function nodeAt(ev) { var e = document.elementFromPoint(ev.clientX, ev.clientY), n = e && e.closest && e.closest('.cq-map-node'); return n ? n.getAttribute('data-code') : null; }
  document.addEventListener('pointerdown', function (ev) {
    var n = ev.target.closest && ev.target.closest('.cq-map-node'), plus = ev.ctrlKey || ev.metaKey || ev.shiftKey;
    if (ev.button !== 0) return;
    if (!n) {
      // Zona vacía, en el modo Mover: rectángulo de selección (con Ctrl, se añade).
      if (ui.mapMode !== 'move' || !ev.target.closest || !ev.target.closest('#cq-map') || ev.target.closest('[data-edge]')) return;
      ev.preventDefault(); if (document.activeElement) document.activeElement.blur();
      mdrag = { band: true, at: mapPoint(ev), base: plus ? Object.keys(ui.mapSel) : [], moved: false };
      return;
    }
    ev.preventDefault();
    var id = n.getAttribute('data-code');
    if (plus && ui.mapMode === 'move') { if (ui.mapSel[id]) delete ui.mapSel[id]; else ui.mapSel[id] = 1; paintMapSel(); return; }
    // Al arrastrar un código elegido se mueven todos los elegidos.
    var ids = ui.mapMode === 'move' && ui.mapSel[id] ? Object.keys(ui.mapSel).filter(function (k) { return S.mapPos[k]; }) : [id];
    mdrag = { id: id, el: n, ids: ids, at: mapPoint(ev), from: S.mapPos[id].slice(), moved: false };
  });
  document.addEventListener('pointermove', function (ev) {
    if (!mdrag || !$('cq-map')) return;
    var p = mapPoint(ev), dx = p[0] - mdrag.at[0], dy = p[1] - mdrag.at[1];
    if (Math.abs(dx) + Math.abs(dy) > 4) mdrag.moved = true;
    if (!mdrag.moved) return;
    if (mdrag.band) {
      var x0 = Math.min(p[0], mdrag.at[0]), x1 = Math.max(p[0], mdrag.at[0]), y0 = Math.min(p[1], mdrag.at[1]), y1 = Math.max(p[1], mdrag.at[1]);
      var r = $('cq-map').querySelector('.cq-map-band');
      if (!r) { r = sv('rect', { class: 'cq-map-band' }); $('cq-map').appendChild(r); }
      r.setAttribute('x', x0); r.setAttribute('y', y0); r.setAttribute('width', x1 - x0); r.setAttribute('height', y1 - y0);
      ui.mapSel = {}; mdrag.base.forEach(function (k) { ui.mapSel[k] = 1; });
      Object.keys(S.mapPos).forEach(function (k) { var c = S.mapPos[k], w = mapBox(code(k)); if (c[0] + w.w / 2 > x0 && c[0] - w.w / 2 < x1 && c[1] + w.h / 2 > y0 && c[1] - w.h / 2 < y1) ui.mapSel[k] = 1; });
      paintMapSel();
      return;
    }
    if (ui.mapMode === 'move') {
      // El grupo entero se para en el borde, sin deformarse.
      mdrag.ids.forEach(function (k) { var b = mapBox(code(k)); dx = Math.max(dx, b.w / 2 + 4 - S.mapPos[k][0]); dy = Math.max(dy, b.h / 2 + 4 - S.mapPos[k][1]); });
      mdrag.by = [dx, dy];
      mdrag.ids.forEach(function (k) { $('cq-map').querySelector('.cq-map-node[data-code="' + k + '"]').setAttribute('transform', 'translate(' + [S.mapPos[k][0] + dx, S.mapPos[k][1] + dy] + ')'); });
      return;
    }
    var svg = $('cq-map'), line = svg.querySelector('.cq-draft');
    if (!line) { line = sv('path', { class: 'cq-draft' }); svg.insertBefore(line, svg.querySelector('.cq-map-node')); }
    line.setAttribute('d', 'M' + mdrag.from + ' L' + p);
    svg.querySelectorAll('.is-target').forEach(function (e) { e.classList.remove('is-target'); });
    var to = nodeAt(ev);
    if (to && to !== mdrag.id) svg.querySelector('.cq-map-node[data-code="' + to + '"]').classList.add('is-target');
  });
  document.addEventListener('pointerup', function (ev) {
    if (!mdrag) return;
    var d = mdrag; mdrag = null;
    if (d.band) {
      var r = document.querySelector('.cq-map-band'); if (r) r.remove();
      if (!d.moved && !d.base.length) { ui.mapSel = {}; paintMapSel(); }
      return;
    }
    if (!d.moved) { if (!ui.mapSel[d.id]) { ui.mapSel = {}; paintMapSel(); } return nodePop(d.id); }
    if (ui.mapMode === 'move') {
      d.ids.forEach(function (k) { S.mapPos[k] = [S.mapPos[k][0] + d.by[0], S.mapPos[k][1] + d.by[1]]; });
      drawMap(); op({ type: 'map_place', places: d.ids.map(function (k) { return { id: k, x: S.mapPos[k][0], y: S.mapPos[k][1] }; }) });
      return;
    }
    var to = nodeAt(ev);
    drawMap();
    if (to && to !== d.id) mapLinkDialog(d.id, to);
  });
  document.addEventListener('click', function (ev) {
    if (ui.tab !== 'codes' || ui.view !== 'map' || !ev.target.closest) return;
    if (edragged) { edragged = false; return; }
    var e = ev.target.closest('#cq-map [data-edge]');
    if (e) return edgePop(e.getAttribute('data-edge'));
    if (ev.target.closest('#cq-map') && !ev.target.closest('.cq-map-node') && (ui.mapEdge || !$('cq-pop').hidden)) { ui.mapEdge = null; closePop(); drawMap(); }
  });
  document.addEventListener('keydown', function (ev) {
    if ((ev.key !== 'Enter' && ev.key !== ' ') || !ev.target.closest || !ev.target.closest('#cq-map')) return;
    ev.preventDefault();
    if (ev.target.hasAttribute('data-edge')) edgePop(ev.target.getAttribute('data-edge')); else if (ev.target.hasAttribute('data-code')) nodePop(ev.target.getAttribute('data-code'));
  });
  function popAt(el) { var r = el.getBoundingClientRect(); placePop({ first: r, last: r }); }
  function nodePop(id) {
    var c = code(id), pop = $('cq-pop');
    pop.textContent = ''; pop._for = null;
    append(pop, [h('strong', null, path(c)), c.definition ? h('p', { class: 'cq-pop-def' }, c.definition) : null,
      h('div', { class: 'cq-pop-foot' }, btn(t('map_card'), 'tag', function () { closePop(); ui.view = 'codes'; ui.code = id; drawTree(); drawCode(); }, 'btn-link'),
        btn(t('map_remove'), 'x-lg', function () { closePop(); op({ type: 'map_remove', ids: [id] }); }, 'btn-link cq-danger'))]);
    popAt(document.querySelector('.cq-map-node[data-code="' + id + '"]'));
  }
  function supportList(list) {
    return h('ul', { class: 'cq-links' }, list.map(function (l) {
      var a = seg(l.from), b = seg(l.to), ty = S.typeMap[l.type];
      return h('li', null, h('button', { type: 'button', title: t('go_text'), onclick: function () { ui.mapEdge = null; closePop(); goTo(a.doc, a.start, a.end, a.id); } },
        '«' + snippet(a, 60) + '» ', h('b', null, (ty.directed ? '→ ' : '↔ ') + ty.name), ' «' + snippet(b, 60) + '»', h('small', null, ' ' + doc(a.doc).name)));
    }));
  }
  function edgePop(id) {
    var l = byId(S.mapLinks, id), pop = $('cq-pop');
    if (!l) return;
    ui.mapEdge = id; drawMap();
    var ty = S.typeMap[l.type], all = mapSupport(l), same = all.filter(function (x) { return x.type === l.type; }), other = all.filter(function (x) { return x.type !== l.type; });
    pop.textContent = ''; pop._for = null; pop._edge = id;
    append(pop, [h('strong', null, code(l.from).name, ty.directed ? ' → ' : ' ↔ ', code(l.to).name),
      h('select', { class: 'form-select form-select-sm', id: 'cq-e-type', 'aria-label': t('link_title'), onchange: function (e) { op({ type: 'code_link_update', id: id, link_type: e.target.value }); } },
        S.types.map(function (x) { return h('option', { value: x.id, selected: x.id === l.type }, (x.directed ? '→ ' : '↔ ') + x.name); })),
      memoInput('cq-e-memo', l.memo, function (v) { op({ type: 'code_link_update', id: id, memo: v }); }, 2, t('map_memo') + '…'),
      h('h5', null, t('map_support'), h('span', { class: 'cq-count' }, same.length)), same.length ? supportList(same) : h('p', { class: 'cq-hint' }, t('map_no_support')),
      other.length ? [h('h5', null, t('map_other'), h('span', { class: 'cq-count' }, other.length)), supportList(other)] : null,
      l.dx !== null ? btn(t('map_curve_auto'), 'magic', function () { op({ type: 'code_link_place', id: id }); }, 'btn-link') : null,
      h('div', { class: 'cq-pop-foot' }, ty.directed ? btn(t('link_reverse'), 'arrow-left-right', function () { op({ type: 'code_link_update', id: id, reverse: true }); }, 'btn-link') : h('span'),
        btn(t('delete'), 'trash', function () { ui.mapEdge = null; closePop(); op({ type: 'code_link_delete', id: id }); }, 'btn-link cq-danger'))]);
    var r = document.querySelector('#cq-map [data-edge="' + id + '"]').getBoundingClientRect(), m = { left: (r.left + r.right) / 2, right: (r.left + r.right) / 2, top: (r.top + r.bottom) / 2, bottom: (r.top + r.bottom) / 2 + 12 };
    placePop({ first: m, last: m });
  }
  function mapLinkDialog(from, to) {
    var name, dir;
    dialog(t('link_title'), function (close) {
      function go(o) { o.type = 'code_link_add'; o.from = from; o.to = to; op(o); close(); }
      function fresh() { if (name.value.trim()) go({ new_type: name.value, directed: dir.value === '1' }); }
      return [h('p', { class: 'cq-map-pair' }, code(from).name, ' → ', code(to).name),
        h('div', { class: 'cq-type-list' }, S.types.map(function (x) { return btn((x.directed ? '→ ' : '↔ ') + x.name, null, function () { go({ link_type: x.id }); }); })),
        h('div', { class: 'cq-type-new' }, name = h('input', { type: 'text', class: 'form-control form-control-sm', placeholder: t('link_new'), 'aria-label': t('type_name'), onkeydown: function (e) { if (e.key === 'Enter') fresh(); } }),
          dir = h('select', { class: 'form-select form-select-sm', 'aria-label': t('link_title') }, h('option', { value: '1' }, '→ ' + t('link_directed')), h('option', { value: '0' }, '↔ ' + t('link_mutual'))), btn(t('accept'), null, fresh, 'btn-primary')),
        h('small', { class: 'cm-muted' }, t('type_help'))];
    });
  }

  // Dividir un código --------------------------------------------------------------------------------------------------------------
  // x: { title, help, need, label, items: [{id, text(), sub}], save(parts, done) }
  function splitCode(c) {
    splitDialog({ title: t('split_title', { name: c.name }), help: t('split_help', { name: c.name }), need: t('split_need'), label: t('split_new'),
      items: S.segList.filter(function (s) { return s.codes.some(function (k) { return k.id === c.id; }); }).map(function (s) { return { id: s.id, text: function () { return snippet(s, 400); }, sub: doc(s.doc).name }; }),
      save: function (parts, done) { op({ type: 'code_split', id: c.id, parts: parts.map(function (p) { return { name: p.name, segments: p.ids }; }) }, function (ok) { if (ok) { done(); ui.collapsed[c.id] = false; drawTree(); drawCode(); } }); } });
  }
  function splitDialog(cfg) {
    var own = cfg.items;
    if (!own.length) return notify(cfg.need);
    var parts = [], where = {}, marked = {}, bar = h('div', { class: 'cq-split-bar' }), list = h('div', { class: 'cq-split-list' }), name, foot;
    var cols = palette.length ? palette : ['#888888'];
    function add() { var v = name.value.trim(); if (!v || parts.some(function (p) { return fold(p) === fold(v); })) return; parts.push(v); name.value = ''; draw(); name.focus(); }
    function count(p) { return own.filter(function (s) { return where[s.id] === p; }).length; }
    function assign(p) { own.forEach(function (s) { if (marked[s.id]) { if (p === null) delete where[s.id]; else where[s.id] = p; } }); marked = {}; draw(); }
    function draw() {
      var any = own.some(function (s) { return marked[s.id]; });
      redraw(bar, function () { return parts.map(function (p, i) {
        return h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary', disabled: !any, 'data-part': p, onclick: function () { assign(p); } }, h('span', { class: 'cq-dot', style: 'background:' + cols[i % cols.length] }), ' ', p, h('span', { class: 'cq-count' }, count(p)));
      }).concat(parts.length ? [h('button', { type: 'button', class: 'btn btn-sm btn-outline-secondary', disabled: !any, onclick: function () { assign(null); } }, t('split_rest'), h('span', { class: 'cq-count' }, own.length - Object.keys(where).length))] : []); });
      redraw(list, function () { return own.map(function (s) {
        var p = where[s.id], x = s.text();
        return h('label', { class: 'cq-split-item', style: p ? 'border-color:' + cols[parts.indexOf(p) % cols.length] : null }, h('input', { type: 'checkbox', checked: marked[s.id], 'data-split': s.id, onchange: function (e) { marked[s.id] = e.target.checked; draw(); } }),
          h('span', null, x, h('small', null, s.sub, p ? h('b', null, ' · ' + p) : null)));
      }); });
      if (foot) foot.disabled = !parts.length;
    }
    dialog(cfg.title, function (close) {
      var out = [h('p', null, cfg.help),
        h('div', { class: 'cq-type-new' }, name = h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-split-name', placeholder: cfg.label, 'aria-label': cfg.label, onkeydown: function (e) { if (e.key === 'Enter') add(); } }), btn(t('split_add'), 'plus-lg', add)),
        bar, h('div', { class: 'cq-all' }, btn(t('all'), null, function () { own.forEach(function (s) { marked[s.id] = true; }); draw(); }, 'btn-link'), btn(t('none'), null, function () { marked = {}; draw(); }, 'btn-link')), list,
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), foot = btn(t('accept'), null, function () {
          cfg.save(parts.map(function (p) { return { name: p, ids: own.filter(function (s) { return where[s.id] === p; }).map(function (s) { return s.id; }) }; }), close);
        }, 'btn-primary'))];
      draw();
      return out;
    }, true);
    // Los textos que aún no han llegado se piden al dibujar la lista.
    ui.onText = function () { if (document.contains(list)) draw(); else ui.onText = null; };
  }

  // Seudonimizar -------------------------------------------------------------------------------------------------------------------------
  function pseudoDialog() {
    var body = h('div', { class: 'cq-pseudo' }, h('p', null, t('pseudo_searching'))), rows = [], labels = [], fict = [], style = 'labels', apply;
    closePop();
    dialog(t('pseudo'), function (close) {
      ui.found = function (m) {
        ui.found = null; labels = [].concat(m.labels); fict = [].concat(m.fictional);
        rows = m.rows.map(function (r, i) { r.on = true; r.to = labels[i]; r.i = i; return r; }); draw();
      };
      ui.pseudoDone = function () {
        ui.pseudoDone = null;
        body.textContent = '';
        append(body, [h('p', null, h('strong', null, t('pseudo_done'))), h('p', null, t('pseudo_done_help')), h('div', { class: 'cq-dialog-foot' }, btn(t('close'), null, close), btn(t('pseudo_key'), 'download', function () { saveFile('key', t('pseudo_file'), 'csv'); }, 'btn-primary'))]);
      };
      return body;
    }, true);
    function n() { return rows.filter(function (r) { return r.on && r.to.trim() && r.text.trim(); }).length; }
    function refresh() { apply.textContent = t('pseudo_apply', { n: n() }); apply.disabled = !n(); }
    function draw() {
      var term;
      redraw(body, function () {
        return [h('p', null, t('pseudo_help')), h('p', { class: 'cq-warn' }, icon('exclamation-triangle'), ' ', t('pseudo_warn')),
          h('div', { class: 'cq-radios cq-inline' }, ['labels', 'fictional'].map(function (k) {
            return h('label', null, h('input', { type: 'radio', name: 'cq-pseudo-style', value: k, checked: style === k, onchange: function () { style = k; rows.forEach(function (r) { if (r.i !== undefined) r.to = (k === 'labels' ? labels : fict)[r.i]; }); draw(); } }), ' ', t('pseudo_' + k)); })),
          !rows.length ? h('p', { class: 'cq-hint' }, t('pseudo_none')) : h('table', { class: 'cq-pseudo-table' }, h('thead', null, h('tr', null, h('th'), h('th', null, t('pseudo_find')), h('th', null, t('pseudo_to')))), h('tbody', null, rows.map(function (r, i) {
            return h('tr', { class: r.on ? '' : 'is-off' }, h('td', null, h('input', { type: 'checkbox', checked: r.on, 'aria-label': r.text, onchange: function (e) { r.on = e.target.checked; e.target.closest('tr').classList.toggle('is-off', !r.on); refresh(); } })),
              h('td', null, h('strong', null, r.text), r.n ? h('span', { class: 'cq-count' }, r.n) : null, r.example ? h('small', null, r.example) : null),
              h('td', null, h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-ps-' + i, value: r.to, 'aria-label': t('pseudo_to') + ': ' + r.text, oninput: function (e) { r.to = e.target.value; refresh(); } })));
          }))),
          h('div', { class: 'cq-type-new' }, term = h('input', { type: 'text', class: 'form-control form-control-sm', id: 'cq-ps-add', placeholder: t('pseudo_add'), 'aria-label': t('pseudo_add'), onkeydown: function (e) { if (e.key === 'Enter') more(); } }), btn(t('split_add'), 'plus-lg', more)),
          h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, function () { $('cq-dialog')._close(); }), apply = btn('', null, function () {
            apply.disabled = true;
            send('cq_pseudo', { pairs: rows.filter(function (r) { return r.on && r.to.trim(); }).map(function (r) { return { from: r.text, to: r.to }; }), nonce: Math.random() });
          }, 'btn-primary'))];
      });
      refresh();
      function more() {
        var v = term.value.trim();
        if (!v || rows.some(function (r) { return r.text === v; })) return;
        var k = rows.filter(function (r) { return r.i === undefined; }).length + 1;
        term.value = ''; rows.push({ text: v, to: '[' + String.fromCharCode(64 + Math.min(k, 26)) + ']', on: true }); draw();
      }
    }
    send('cq_find', { nonce: Math.random() });
  }

  // Ventanas de diálogo --------------------------------------------------------------------------------------------------
  function dialog(title, build, wide) {
    var layer = $('cq-dialog'), back = document.activeElement;
    function close() { ui.onState = null; layer.hidden = true; layer.textContent = ''; if (back && back.focus && document.contains(back)) back.focus({ preventScroll: true }); }
    layer._close = close;
    layer.textContent = '';
    var box = h('div', { class: 'cq-dialog' + (wide ? ' is-wide' : '') + (wide === 'xl' ? ' is-xl' : ''), role: 'dialog', 'aria-modal': 'true', 'aria-label': title }, h('header', null, h('h2', null, title), mini('x-lg', t('close'), close)), h('div', { class: 'cq-dialog-body' }, build(close)));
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
  function attrDialog(back) {
    var name, kind;
    dialog(t('attr_add'), function (close) {
      function go() { op({ type: 'attr_add', name: name.value, kind: kind.value }, function (ok) { if (ok) { close(); if (back) back(); } }); }
      return [field(t('attr_name'), name = h('input', { type: 'text', class: 'form-control', onkeydown: function (e) { if (e.key === 'Enter') go(); } })),
        kind = h('select', { class: 'form-select', 'aria-label': t('attributes') }, h('option', { value: 'text' }, t('attr_text')), h('option', { value: 'number' }, t('attr_number'))),
        h('div', { class: 'cq-dialog-foot' }, btn(t('cancel'), null, close), btn(t('accept'), null, go, 'btn-primary'))];
    });
  }
  function notify(text, type, id, ms) {
    if (window.Shiny && Shiny.notifications) Shiny.notifications.show({ html: h('div', null, text).innerHTML, type: type || 'message', id: id, duration: ms === undefined ? 6000 : ms });
  }

  // Teclado ------------------------------------------------------------------------------------------------------------------
  document.addEventListener('keydown', function (ev) {
    var layer = $('cq-dialog');
    if (ev.key === 'Escape') {
      if (layer && !layer.hidden) { layer._close(); return; }
      if (ui.tab === 'codes' && ui.view === 'map' && $('cq-pop').hidden && !ui.mapEdge && Object.keys(ui.mapSel).length) { ui.mapSel = {}; paintMapSel(); return; }
      if (ui.tab === 'codes' && (ui.mapEdge || !$('cq-pop').hidden)) { ui.mapEdge = null; closePop(); drawCode(); return; }
      if (ui.linkFrom) { ui.linkFrom = null; drawMain(); return; }
      if (ui.tab === 'docs' && ui.emph && !ui.pending && !ui.seg && $('cq-pop').hidden) { ui.emph = null; drawMain(); drawPanel(); return; }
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
    // En el mapa, Supr quita los elegidos (del mapa, no del libro de códigos).
    var chosen = Object.keys(ui.mapSel).filter(function (k) { return S && S.mapPos[k]; });
    if (!field_on && (ev.key === 'Delete' || ev.key === 'Backspace') && ui.tab === 'codes' && ui.view === 'map' && chosen.length) { ui.mapSel = {}; closePop(); op({ type: 'map_remove', ids: chosen }); }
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
    if (ui.tab === 'matrix') drawMatrix();
    if (ui.tab === 'memos') drawMemos();
    if (ui.tab === 'analysis') drawAnalysis();
  }

  // Mensajes del servidor -------------------------------------------------------------------------------------------------------
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.Shiny) return;
    var on = Shiny.addCustomMessageHandler;
    on('cq-texts', function (m) {
      T = m.texts; T._title = m.title; icons = m.icons || {}; palette = m.palette; statuses = m.statuses; hasPdf = m.pdf;
      document.documentElement.lang = m.lang; document.title = m.title;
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
      if (ui.emph && !code(ui.emph)) ui.emph = null;
      if (ui.onState) ui.onState();
      var p = $('cq-pop');
      if (!p.hidden && p._for && p._for !== 'pending') openSegment(p._for, true);
      if (ui.mapEdge) { if (byId(S.mapLinks, ui.mapEdge) && !p.hidden) { if (!p.contains(document.activeElement) || document.activeElement.id !== 'cq-e-memo') edgePop(ui.mapEdge); } else ui.mapEdge = null; }
    });
    on('cq-text', function (m) {
      texts[m.id] = prepare(m.text); texts[m.id].hash = m.hash;
      if (goAfter && goAfter[0] === m.id) { var g = goAfter; goAfter = null; goTo.apply(null, g); return; }
      if (ui.tab === 'docs' && ui.doc === m.id && !ui.editing) drawMain();
      if (ui.tab === 'matrix') drawMatrix();
      if (ui.tab === 'memos') drawMemos();
      if (ui.tab === 'codes') { drawCode(); if (ui.mapEdge && !$('cq-pop').hidden) edgePop(ui.mapEdge); }
      if (ui.onText) ui.onText();
      var p = $('cq-pop');
      if (!p.hidden && p._for && p._for !== 'pending') openSegment(p._for, true);
    });
    on('cq-done', function (m) { var f = calls[m.call]; delete calls[m.call]; if (f) setTimeout(function () { f(m.ok, m.id, m.lost); }, 0); });
    on('cq-ready', function (m) { var f = ready[m.nonce]; delete ready[m.nonce]; if (f) f(); });
    on('cq-items', function (m) { items = [].concat(m.titles || []); if (ui.tab === 'analysis') drawAnalysis(); });
    on('cq-search', function (m) { if (ui.onSearch) ui.onSearch(m); });
    on('cq-book', bookDialog);
    on('cq-imported', function (m) { if (m.id) { if (doc(m.id)) openDoc(m.id); else ui.doc = m.id; } });
    on('cq-analysis', function (m) { AN = m.options; ['codes', 'links', 'doc_status', 'doc_add', 'doc_remove', 'doc_filters'].forEach(function (k) { if (AN[k] !== null && AN[k] !== undefined) AN[k] = [].concat(AN[k]); }); AN.doc_filters.forEach(function (f) { if (f.values !== undefined) f.values = [].concat(f.values); }); if (ui.tab === 'analysis') drawAnalysis(); send('cq_analysis', AN); });
    on('cq-plots', function (m) { if (AN) AN.plots = m.plots; });
    on('cq-dataset', function (m) { dsVars = m.vars || []; if (ui.tab === 'analysis') drawAnalysis(); });
    on('cq-found', function (m) { if (ui.found) ui.found(m); });
    on('cq-pseudo-done', function (m) { if (m.ok && ui.pseudoDone) ui.pseudoDone(); });
    on('cq-closed', function (m) {
      if (m.close) window.close();
      document.body.appendChild(h('div', { class: 'cq-closed' }, h('p', null, m.text)));
    });
  });

  window.CometQuali = { save: save, history: history, toComet: toComet, notify: notify, downloaded: function (n) { notify(t('downloaded', { name: n })); }, failed: function (m) { notify(t('save_error') + ' ' + m, 'error'); },
    handOver: function (w, hd) { w.postMessage({ cometHandle: hd }, location.origin); } };
})();
