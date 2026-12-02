/* Hoja de datos de COMET (sobre Tabulator).
 *
 * El servidor envía los datos con el mensaje "grid-load" y las correcciones
 * de celdas con "grid-update". Las ediciones del usuario se agrupan y se
 * envían al servidor como input$grid_edits; las acciones del menú contextual,
 * como input$grid_action, y la columna seleccionada, como input$grid_selected.
 *
 * Al final hay siempre una columna y una fila vacías: escribir en ellas crea
 * una variable o un caso nuevos. */
(function () {
  'use strict';

  var table = null;
  var meta = {};            // field -> información de la variable
  var nRows = 0;
  var texts = {};
  var showLabels = false;
  var queue = [];
  var flushTimer = null;
  var lastColumnsKey = '';
  var NEW_FIELD = '__new__';
  var excluded = {};        // casos que no cumplen el filtro (fila -> true)

  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }

  function queueEdit(row, name, value) {
    queue.push({ row: row, var: name, value: value === null || value === undefined ? '' : String(value) });
    clearTimeout(flushTimer);
    flushTimer = setTimeout(function () {
      var edits = queue; queue = [];
      if (edits.length) send('grid_edits', { edits: edits, nonce: Math.random() });
    }, 60);
  }

  function isMissing(m, v) {
    return v !== null && v !== undefined && v !== '' && m.missing.indexOf(String(v)) >= 0;
  }

  function formatter(cell) {
    var field = cell.getField();
    var m = meta[field];
    var v = cell.getValue();
    var el = cell.getElement();
    el.classList.remove('cm-cell-missing', 'cm-cell-label');
    if (!m || v === null || v === undefined || v === '') return '';
    if (isMissing(m, v)) el.classList.add('cm-cell-missing');
    if (showLabels && m.labels && Object.prototype.hasOwnProperty.call(m.labels, String(v))) {
      el.classList.add('cm-cell-label');
      return escapeHtml(m.labels[String(v)]);
    }
    // Decimales de la variable: solo la presentación.
    if (m.type === 'numeric' && m.decimals !== undefined && m.decimals !== null && typeof v === 'number' && isFinite(v))
      return escapeHtml(v.toFixed(m.decimals));
    return escapeHtml(String(v));
  }

  function escapeHtml(s) {
    return s.replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }

  function headerTitle(m) {
    return '<span class="cm-measure cm-measure-' + m.measure + '"></span>' + escapeHtml(m.name) +
      (m.derived ? ' <i class="bi bi-calculator cm-derived-icon"></i>' : '');
  }

  function setExcluded(rows) {
    excluded = {};
    (rows || []).forEach(function (r) { excluded[r] = true; });
  }
  function rowFormatter(row) {
    var d = row.getData();
    row.getElement().classList.toggle('cm-row-excluded', !d.__blank && !!excluded[row.getPosition()]);
  }

  function columnDefs(columns) {
    meta = {};
    var defs = columns.map(function (c) {
      meta[c.field] = c;
      return {
        title: headerTitle(c), field: c.field, formatter: formatter,
        // Las variables calculadas no se editan.
        editor: c.derived ? false : 'input', cssClass: c.derived ? 'cm-col-derived' : '',
        hozAlign: c.type === 'numeric' ? 'right' : 'left',
        headerTooltip: c.label || c.name,
        headerClick: function () { send('grid_selected', c.name); },
        headerContextMenu: headerMenu
      };
    });
    defs.push({
      title: '<i class="bi bi-plus-lg"></i>', field: NEW_FIELD, cssClass: 'cm-new-col', width: 120,
      headerTooltip: texts.new_column, headerSort: false, formatter: function () { return ''; }
    });
    return defs;
  }

  function headerMenu() {
    return [
      { label: '<i class="bi bi-pencil"></i> ' + texts.edit_variable, action: function (e, column) { send('grid_selected', meta[column.getField()].name); } },
      { label: '<i class="bi bi-arrow-bar-left"></i> ' + texts.insert_variable, action: function (e, column) { send('grid_action', { action: 'insert_variable', var: meta[column.getField()].name, nonce: Math.random() }); } },
      { separator: true },
      { label: '<i class="bi bi-trash"></i> ' + texts.delete_variable, action: function (e, column) { send('grid_action', { action: 'delete_variable', var: meta[column.getField()].name, nonce: Math.random() }); } }
    ];
  }

  function rowMenu() {
    return [
      { label: '<i class="bi bi-arrow-bar-up"></i> ' + texts.insert_case, action: function (e, cell) { send('grid_action', { action: 'insert_case', row: cell.getRow().getPosition(), nonce: Math.random() }); } },
      { separator: true },
      { label: '<i class="bi bi-trash"></i> ' + texts.delete_case, action: function (e, cell) { send('grid_action', { action: 'delete_case', row: cell.getRow().getPosition(), nonce: Math.random() }); } }
    ];
  }

  function rowsFrom(payload) {
    var fields = payload.columns.map(function (c) { return c.field; });
    var rows = [];
    for (var i = 0; i < payload.n; i++) {
      var r = { __row: i + 1 };
      for (var j = 0; j < fields.length; j++) {
        var col = payload.data[fields[j]];
        r[fields[j]] = col ? col[i] : null;
      }
      rows.push(r);
    }
    rows.push({ __row: payload.n + 1, __blank: true });
    return rows;
  }

  function cellEdited(cell) {
    var field = cell.getField();
    var row = cell.getRow().getPosition();
    var value = cell.getValue();
    var old = cell.getOldValue();
    if ((value === '' || value === null || value === undefined) && (old === '' || old === null || old === undefined)) return;
    if (field === NEW_FIELD) {
      send('grid_action', { action: 'new_variable_with_value', row: row, value: String(value), nonce: Math.random() });
      return;
    }
    queueEdit(row, meta[field].name, value);
  }

  function create(el) {
    table = new Tabulator(el, {
      height: '100%',
      layout: 'fitData',
      renderVertical: 'virtual',
      renderHorizontal: 'virtual',
      index: '__row',
      rowFormatter: rowFormatter,
      data: [],
      columns: [],
      selectableRange: 1,
      selectableRangeColumns: true,
      selectableRangeRows: true,
      selectableRangeClearCells: true,
      selectableRangeClearCellsValue: '',
      editTriggerEvent: 'dblclick',
      clipboard: true,
      clipboardCopyStyled: false,
      clipboardCopyConfig: { rowHeaders: false, columnHeaders: false },
      clipboardCopyRowRange: 'range',
      clipboardPasteParser: 'range',
      clipboardPasteAction: 'range',
      rowHeader: {
        title: '', field: '__row', resizable: false, frozen: true, width: 54, hozAlign: 'center',
        headerSort: false, cssClass: 'cm-row-header', editor: false,
        formatter: function (cell) { var d = cell.getRow().getData(); return d.__blank ? '' : String(cell.getRow().getPosition()); },
        contextMenu: rowMenu
      },
      columnDefaults: { headerSort: false, editor: 'input', resizable: 'header', minWidth: 70, maxWidth: 320 }
    });

    table.on('cellEdited', cellEdited);
    table.on('clipboardPasted', function (clipboard, rowData, rows) {
      rows.forEach(function (row) {
        var d = row.getData();
        Object.keys(rowData[0] || {}).forEach(function (field) {
          if (field === '__row' || field === NEW_FIELD || !meta[field] || meta[field].derived) return;
          queueEdit(row.getPosition(), meta[field].name, d[field]);
        });
      });
    });
    table.on('cellClick', function (e, cell) {
      var m = meta[cell.getField()];
      if (m) send('grid_selected', m.name);
    });
    table.on('rangeChanged', function (range) {
      var cols = range.getColumns();
      if (cols.length) {
        var m = meta[cols[0].getField()];
        if (m) send('grid_selected', m.name);
      }
    });

    // Como en una hoja de cálculo: al escribir sobre una celda seleccionada
    // empieza la edición sustituyendo su contenido. Las teclas pulsadas
    // mientras se abre el editor se guardan para no perderlas.
    var typed = null;
    el.addEventListener('keydown', function (e) {
      if (typed !== null) {
        if (e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) { typed += e.key; e.preventDefault(); e.stopPropagation(); }
        return;
      }
      if (e.ctrlKey || e.metaKey || e.altKey || e.key.length !== 1) return;
      var mod = table.modules.selectRange, edit = table.modules.edit;
      if (!mod || !edit || edit.currentCell) return;
      var cell = mod.getActiveCell && mod.getActiveCell();
      if (!cell) return;
      var cm = meta[cell.getField()];
      if (cm && cm.derived) return;
      e.preventDefault();
      e.stopPropagation();
      typed = e.key;
      edit.editCell(cell);
      var tries = 0;
      (function fill() {
        var input = cell.getElement().querySelector('input');
        if (input && document.activeElement === input) {
          input.value = typed;
          input.setSelectionRange(typed.length, typed.length);
          typed = null;
        } else if (tries++ < 20) {
          setTimeout(fill, 10);
        } else {
          typed = null;
        }
      })();
    }, true);
  }

  // Si la hoja está oculta (p. ej., al guardar variables desde un análisis),
  // Tabulator no puede medir las columnas y las cabeceras se descuadran de
  // las celdas: los datos se guardan y la hoja se rehace al volver a verla.
  var pending = null;
  function visible(el) { return el && el.offsetParent !== null && el.clientWidth > 0; }

  function load(payload) {
    texts = payload.texts || texts;
    nRows = payload.n;
    setExcluded(payload.excluded);
    var el = document.getElementById('cm-grid');
    if (!el) return;
    if (!table) create(el);
    if (!visible(el)) { pending = payload; return; }
    pending = null;
    var key = JSON.stringify(payload.columns) + '|' + JSON.stringify(texts);
    var rows = rowsFrom(payload);
    var apply = function () {
      if (key !== lastColumnsKey) {
        table.setColumns(columnDefs(payload.columns));
        lastColumnsKey = key;
      }
      table.replaceData(rows).then(function () { table.redraw(true); });
    };
    if (table.initialized) apply(); else table.on('tableBuilt', apply);
  }

  function update(msg) {
    if (!table) return;
    msg.cells.forEach(function (c) {
      var row = table.getRow(c.row);
      if (row) {
        var d = {}; d[c.field] = c.value;
        row.update(d);
      }
    });
    if (msg.n !== undefined && msg.n !== nRows) {
      // Se han añadido casos: la fila vacía final pasa a ser un caso más.
      var blank = table.getRows().filter(function (r) { return r.getData().__blank; });
      blank.forEach(function (r) { r.update({ __blank: false }); });
      for (var i = nRows + 1; i <= msg.n; i++) {
        if (!table.getRow(i)) table.addRow({ __row: i }, false);
      }
      table.addRow({ __row: msg.n + 1, __blank: true }, false);
      nRows = msg.n;
    }
    if (msg.excluded !== undefined) setExcluded(msg.excluded);
    table.getRows().forEach(function (r) { r.reformat(); });
  }

  window.CometGrid = {
    setShowLabels: function (value) {
      showLabels = value;
      if (table) table.getRows().forEach(function (r) { r.reformat(); });
    },
    redraw: function () {
      if (!table) return;
      if (pending) {
        var el = document.getElementById('cm-grid');
        if (visible(el)) { lastColumnsKey = ''; load(pending); return; }
      }
      table.redraw();
    },
    clear: function () { if (table) { table.clearData(); } }
  };

  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('grid-load', load);
    Shiny.addCustomMessageHandler('grid-update', update);
    Shiny.addCustomMessageHandler('grid-clear', function (msg) { if (table) { table.setColumns([]); table.clearData(); lastColumnsKey = ''; } });
  });
})();
