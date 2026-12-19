/* Lista de variables de la sección Variables (todos los análisis y gráficos).
 *
 * Se seleccionan varias variables (clic, Ctrl/Cmd + clic, Mayús + clic,
 * Ctrl + A) y se llevan a las cajas arrastrando, con la flecha de cada caja o
 * con doble clic (a la primera caja compatible). Las variables de una caja
 * también se pueden arrastrar a otra caja o de vuelta a la lista (se quitan).
 *
 * Solo se rellenan las cajas (selectize); el servidor recibe los cambios como
 * si se hubieran elegido a mano. Una caja acepta una variable si la tiene entre
 * sus opciones (las de su nivel de medida). */
(function () {
  'use strict';

  var DRAG_THRESHOLD = 4;

  // Lista plegada o desplegada: se recuerda en el navegador.
  var KEY_OPEN = 'comet.varlist.open';
  function storedOpen() { try { return localStorage.getItem(KEY_OPEN) === '1'; } catch (e) { return false; } }
  function setOpen(open) {
    document.documentElement.classList.toggle('cm-varlist-open', open);
    try { localStorage.setItem(KEY_OPEN, open ? '1' : '0'); } catch (e) { /* sin almacenamiento */ }
    syncToggles();
  }
  function syncToggles() {
    var open = document.documentElement.classList.contains('cm-varlist-open') ? 'true' : 'false';
    document.querySelectorAll('.cm-varlist-toggle').forEach(function (b) { b.setAttribute('aria-expanded', open); });
  }
  // 0.1.4: la lista está siempre visible (a la izquierda de las cajas).
  document.documentElement.classList.add('cm-varlist-open');
  document.addEventListener('click', function (ev) {
    if (!closest(ev.target, '.cm-varlist-toggle')) return;
    setOpen(!document.documentElement.classList.contains('cm-varlist-open'));
  });
  if (window.jQuery) jQuery(document).on('shiny:value', function () { setTimeout(syncToggles, 0); });

  function norm(s) {
    return String(s).toLowerCase().normalize('NFD').replace(/[̀-ͯ]/g, '');
  }
  function closest(el, sel) { return el && el.closest ? el.closest(sel) : null; }
  function blockOf(el) { return closest(el, '.cm-opt-variables-block'); }
  function listOf(block) { return block ? block.querySelector('.cm-varlist') : null; }
  function itemsOf(list) { return Array.prototype.slice.call(list.querySelectorAll('.cm-varlist-item')); }
  function visibleItems(list) { return itemsOf(list).filter(function (li) { return !li.hidden; }); }
  function selectedVars(list) {
    return itemsOf(list).filter(function (li) { return li.classList.contains('is-selected'); })
      .map(function (li) { return li.getAttribute('data-var'); });
  }
  function isShown(el) { return el.offsetParent !== null && !closest(el, '.cm-cond-hidden'); }
  function boxesOf(block) {
    return Array.prototype.slice.call(block.querySelectorAll('.cm-opt-variables')).filter(isShown);
  }
  function selectizeOf(box) {
    var sel = box.querySelector('select');
    return sel && sel.selectize ? sel.selectize : null;
  }
  function boxValues(box) {
    var s = selectizeOf(box);
    if (!s) return [];
    var v = s.getValue();
    if (v === null || v === undefined || v === '') return [];
    return Array.isArray(v) ? v.slice() : [v];
  }
  function accepts(box, v) { var s = selectizeOf(box); return !!(s && s.options && s.options[v]); }
  function fmt(tpl, map) {
    return String(tpl || '').replace(/\{(\w+)\}/g, function (m, k) { return map[k] !== undefined ? map[k] : m; });
  }

  // Mensaje breve bajo la lista.
  function message(list, text) {
    if (!list) return;
    var box = list.querySelector('.cm-varlist-msg');
    if (!box) return;
    box.textContent = text || '';
    box.classList.toggle('is-on', !!text);
    clearTimeout(box._t);
    if (text) box._t = setTimeout(function () { box.textContent = ''; box.classList.remove('is-on'); }, 6000);
  }

  // Marca en la lista las variables que ya están en alguna caja.
  function refreshUsed(block) {
    var list = listOf(block);
    if (!list) return;
    var used = {};
    boxesOf(block).forEach(function (b) { boxValues(b).forEach(function (v) { used[v] = true; }); });
    itemsOf(list).forEach(function (li) { li.classList.toggle('is-used', !!used[li.getAttribute('data-var')]); });
  }
  function refreshAll() {
    Array.prototype.forEach.call(document.querySelectorAll('.cm-opt-variables-block'), refreshUsed);
  }

  // Añade variables a una caja. Devuelve las que han entrado.
  function addToBox(box, vars, list) {
    var s = selectizeOf(box);
    if (!s || !vars.length) return [];
    var label = box.getAttribute('data-label') || '';
    var ok = vars.filter(function (v) { return accepts(box, v); });
    var bad = vars.filter(function (v) { return !accepts(box, v); });
    var msgs = [];
    if (bad.length) msgs.push(fmt(list && list.getAttribute('data-msg-measure'), { box: label, vars: bad.join(', ') }));
    if (ok.length) {
      if (box.getAttribute('data-multiple') === 'true') {
        var cur = boxValues(box);
        var add = ok.filter(function (v) { return cur.indexOf(v) < 0; });
        if (add.length) s.setValue(cur.concat(add));
      } else {
        s.setValue(ok[0]);
        if (ok.length > 1) msgs.push(fmt(list && list.getAttribute('data-msg-single'), { box: label, 'var': ok[0] }));
        ok = [ok[0]];
      }
    }
    message(list, msgs.join(' '));
    refreshUsed(blockOf(box));
    return ok;
  }
  function removeFromBox(box, vars) {
    var s = selectizeOf(box);
    if (!s) return;
    var cur = boxValues(box).filter(function (v) { return vars.indexOf(v) < 0; });
    s.setValue(box.getAttribute('data-multiple') === 'true' ? cur : (cur[0] || ''));
    refreshUsed(blockOf(box));
  }

  // Primera caja compatible: múltiple, o de una variable y vacía.
  function firstBox(block, v) {
    var boxes = boxesOf(block);
    for (var i = 0; i < boxes.length; i++) {
      var b = boxes[i];
      if (!accepts(b, v)) continue;
      if (boxValues(b).indexOf(v) >= 0) continue;
      if (b.getAttribute('data-multiple') === 'true' || !boxValues(b).length) return b;
    }
    return null;
  }
  function sendToFirst(list, vars) {
    var block = blockOf(list), none = [];
    vars.forEach(function (v) {
      var b = firstBox(block, v);
      if (b) addToBox(b, [v], list); else none.push(v);
    });
    if (none.length) message(list, fmt(list.getAttribute('data-msg-none'), { vars: none.join(', ') }));
  }

  // Selección en la lista ------------------------------------------------------
  function setSelected(li, on) {
    li.classList.toggle('is-selected', on);
    li.setAttribute('aria-selected', on ? 'true' : 'false');
  }
  function clickItem(list, li, ev) {
    var vis = visibleItems(list);
    if (ev.shiftKey && list._anchor && vis.indexOf(list._anchor) >= 0) {
      var a = vis.indexOf(list._anchor), b = vis.indexOf(li);
      if (!(ev.ctrlKey || ev.metaKey)) itemsOf(list).forEach(function (x) { setSelected(x, false); });
      vis.slice(Math.min(a, b), Math.max(a, b) + 1).forEach(function (x) { setSelected(x, true); });
    } else if (ev.ctrlKey || ev.metaKey) {
      setSelected(li, !li.classList.contains('is-selected'));
      list._anchor = li;
    } else {
      itemsOf(list).forEach(function (x) { setSelected(x, x === li); });
      list._anchor = li;
    }
  }

  document.addEventListener('input', function (ev) {
    if (!ev.target.classList || !ev.target.classList.contains('cm-varlist-search')) return;
    var list = closest(ev.target, '.cm-varlist');
    var q = norm(ev.target.value.trim());
    itemsOf(list).forEach(function (li) {
      li.hidden = q !== '' && norm(li.textContent + ' ' + li.getAttribute('data-var')).indexOf(q) < 0;
      if (li.hidden) setSelected(li, false);
    });
  });

  document.addEventListener('keydown', function (ev) {
    var ul = closest(ev.target, '.cm-varlist-items');
    if (!ul) return;
    var list = closest(ul, '.cm-varlist');
    var vis = visibleItems(list);
    if ((ev.ctrlKey || ev.metaKey) && (ev.key === 'a' || ev.key === 'A')) {
      ev.preventDefault();
      vis.forEach(function (x) { setSelected(x, true); });
    } else if (ev.key === 'ArrowDown' || ev.key === 'ArrowUp') {
      ev.preventDefault();
      var i = vis.indexOf(list._anchor);
      i = ev.key === 'ArrowDown' ? Math.min(vis.length - 1, i + 1) : Math.max(0, i - 1);
      if (vis[i]) { clickItem(list, vis[i], { shiftKey: ev.shiftKey }); vis[i].scrollIntoView({ block: 'nearest' }); }
    } else if (ev.key === 'Enter') {
      ev.preventDefault();
      sendToFirst(list, selectedVars(list));
    }
  });

  document.addEventListener('dblclick', function (ev) {
    var li = closest(ev.target, '.cm-varlist-item');
    if (!li) return;
    var list = closest(li, '.cm-varlist');
    sendToFirst(list, [li.getAttribute('data-var')]);
  });

  document.addEventListener('click', function (ev) {
    var btn = closest(ev.target, '.cm-varlist-send');
    if (!btn) return;
    ev.preventDefault();
    var box = closest(btn, '.cm-opt-variables');
    var list = listOf(blockOf(box));
    if (!list) return;
    var vars = selectedVars(list);
    if (vars.length) addToBox(box, vars, list);
  });

  // Arrastre -------------------------------------------------------------------
  var drag = null;

  function startDrag() {
    var g = document.createElement('div');
    g.className = 'cm-varlist-ghost';
    g.textContent = drag.vars.length > 3
      ? drag.vars.slice(0, 3).join(', ') + ' … (' + drag.vars.length + ')'
      : drag.vars.join(', ');
    document.body.appendChild(g);
    drag.ghost = g;
    drag.active = true;
    document.body.classList.add('cm-var-dragging');
  }
  function clearTargets() {
    Array.prototype.forEach.call(document.querySelectorAll('.cm-opt-variables.is-drop, .cm-opt-variables.is-drop-no, .cm-varlist.is-drop, .cm-subscale-row.is-drop, .cm-subscale-row.is-drop-no, .cm-subscale-new.is-drop, .cm-subscale-new.is-drop-no'),
      function (el) { el.classList.remove('is-drop', 'is-drop-no'); });
  }
  function targetAt(x, y, block) {
    var el = document.elementFromPoint(x, y);
    var box = closest(el, '.cm-opt-variables');
    if (box && blockOf(box) === block && isShown(box)) return { box: box };
    var list = closest(el, '.cm-varlist');
    if (list && blockOf(list) === block) return { list: list };
    return null;
  }

  document.addEventListener('pointerdown', function (ev) {
    if (ev.button !== 0) return;
    var li = closest(ev.target, '.cm-varlist-item');
    var item = !li && closest(ev.target, '.cm-opt-variables .selectize-input .item');
    if (!li && !item) return;
    if (li) {
      var list = closest(li, '.cm-varlist');
      if (!li.classList.contains('is-selected') || ev.shiftKey || ev.ctrlKey || ev.metaKey) clickItem(list, li, ev);
      else list._pending = li;   // clic sin arrastre sobre una seleccionada: se queda solo ella
      drag = { from: 'list', list: list, block: blockOf(list), vars: selectedVars(list), x: ev.clientX, y: ev.clientY };
      ev.preventDefault();
      var ul = closest(li, '.cm-varlist-items');
      if (ul) ul.focus({ preventScroll: true });
    } else {
      var box = closest(item, '.cm-opt-variables');
      var s = selectizeOf(box);
      var v = item.getAttribute('data-value');
      var vars = [v];
      if (s && s.$activeItems && s.$activeItems.length) {
        var act = s.$activeItems.map(function (x) { return x.getAttribute('data-value'); });
        if (act.indexOf(v) >= 0) vars = act;
      }
      drag = { from: 'box', box: box, block: blockOf(box), vars: vars, x: ev.clientX, y: ev.clientY };
    }
  }, true);

  document.addEventListener('pointermove', function (ev) {
    if (!drag) return;
    if (!drag.active) {
      if (Math.abs(ev.clientX - drag.x) + Math.abs(ev.clientY - drag.y) < DRAG_THRESHOLD) return;
      if (drag.list) drag.list._pending = null;
      startDrag();
    }
    drag.ghost.style.left = (ev.clientX + 12) + 'px';
    drag.ghost.style.top = (ev.clientY + 8) + 'px';
    clearTargets();
    var sub = drag.from === 'list' && window.CometSubscales ? CometSubscales.target(ev.clientX, ev.clientY) : null;
    if (sub && sub.box.closest('.cm-stack-item') === closest(drag.list, '.cm-stack-item')) {
      sub.el.classList.add(CometSubscales.accepts(sub, drag.vars) ? 'is-drop' : 'is-drop-no');
      return;
    }
    var t = targetAt(ev.clientX, ev.clientY, drag.block);
    if (t && t.box && t.box !== drag.box) {
      var any = drag.vars.some(function (v) { return accepts(t.box, v); });
      t.box.classList.add(any ? 'is-drop' : 'is-drop-no');
    } else if (t && t.list && drag.from === 'box') {
      t.list.classList.add('is-drop');
    }
  });

  document.addEventListener('pointerup', function (ev) {
    if (!drag) return;
    var d = drag; drag = null;
    if (!d.active) {
      if (d.list && d.list._pending) {
        var li = d.list._pending; d.list._pending = null;
        itemsOf(d.list).forEach(function (x) { setSelected(x, x === li); });
        d.list._anchor = li;
      }
      return;
    }
    if (d.ghost) d.ghost.remove();
    document.body.classList.remove('cm-var-dragging');
    clearTargets();
    var sub = d.from === 'list' && window.CometSubscales ? CometSubscales.target(ev.clientX, ev.clientY) : null;
    if (sub && sub.box.closest('.cm-stack-item') === closest(d.list, '.cm-stack-item')) {
      var got = CometSubscales.drop(sub, d.vars);
      if (got.length < d.vars.length) message(d.list, d.vars.filter(function (v) { return got.indexOf(v) < 0; }).join(', ') + ' \u2717');
      return;
    }
    var t = targetAt(ev.clientX, ev.clientY, d.block);
    var list = listOf(d.block);
    if (t && t.box && t.box !== d.box) {
      var moved = addToBox(t.box, d.vars, list);
      if (d.from === 'box' && moved.length) removeFromBox(d.box, moved);
    } else if (t && t.list && d.from === 'box') {
      removeFromBox(d.box, d.vars);
    }
  });

  // Marcar las variables usadas cuando cambian las cajas o se redibuja el panel.
  document.addEventListener('change', function (ev) {
    var box = closest(ev.target, '.cm-opt-variables');
    if (box) refreshUsed(blockOf(box));
  });
  if (window.jQuery) {
    jQuery(document).on('shiny:value shiny:bound', function () { setTimeout(refreshAll, 0); });
  }
})();
