/* Botones de copiar de los resultados exportados (página web). Copian tablas
   con formato APA, figuras como imagen e informes con sus cursivas. */
(function () {
  'use strict';
  var FONT = "font-family:'Times New Roman',Times,serif;font-size:12pt;color:#000;";
  function tableHtml(fig) {
    var label = fig.querySelector('.res-label'), caption = fig.querySelector('figcaption');
    var table = fig.querySelector('table'), note = fig.querySelector('.res-table-note');
    var rows = table.querySelectorAll('tr'), nHead = table.querySelectorAll('thead tr').length, html = '';
    if (label) html += '<p style="' + FONT + 'font-weight:bold;margin:0;">' + label.innerHTML + '</p>';
    if (caption) html += '<p style="' + FONT + 'font-style:italic;margin:0 0 6pt 0;">' + caption.innerHTML + '</p>';
    html += '<table style="border-collapse:collapse;' + FONT + '">';
    rows.forEach(function (tr, i) {
      var last = i === rows.length - 1;
      html += '<tr>';
      tr.querySelectorAll('th,td').forEach(function (c) {
        var st = FONT + 'padding:2pt 8pt;text-align:' + (c.classList.contains('num') ? 'right' : 'left') + ';';
        if (i === 0) st += 'border-top:1.5pt solid #000;';
        if (i === nHead - 1) st += 'border-bottom:1pt solid #000;';
        if (last) st += 'border-bottom:1.5pt solid #000;';
        if (c.getAttribute('style')) st += c.getAttribute('style') + ';';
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
    ['.res-label', 'figcaption'].forEach(function (s) { var e = fig.querySelector(s); if (e) out.push(e.innerText); });
    fig.querySelectorAll('table tr').forEach(function (tr) {
      out.push([].map.call(tr.querySelectorAll('th,td'), function (c) { return c.innerText.trim(); }).join('\t'));
    });
    var note = fig.querySelector('.res-table-note');
    if (note) out.push(note.innerText);
    return out.join('\n');
  }
  function writeHtml(html, text) {
    if (window.ClipboardItem && navigator.clipboard && navigator.clipboard.write) {
      return navigator.clipboard.write([new ClipboardItem({
        'text/html': new Blob([html], { type: 'text/html' }), 'text/plain': new Blob([text], { type: 'text/plain' }) })]);
    }
    return navigator.clipboard.writeText(text);
  }
  function done(btn) {
    var span = btn.querySelector('span') || btn, label = span.textContent;
    span.textContent = btn.getAttribute('data-done') || label;
    btn.classList.add('is-done');
    setTimeout(function () { span.textContent = label; btn.classList.remove('is-done'); }, 1500);
  }
  document.addEventListener('click', function (ev) {
    var btn = ev.target.closest('.cm-copy-obj, .cm-copy');
    if (!btn) return;
    var p;
    var report = btn.closest('.res-report');
    if (report) {
      var body = report.querySelector('.res-report-body');
      p = writeHtml(body.innerHTML, body.innerText);
    } else {
      var fig = btn.closest('.res-copyable');
      if (!fig) return;
      if (fig.classList.contains('res-table')) p = writeHtml(tableHtml(fig), tableText(fig));
      else if (fig.classList.contains('res-figure')) {
        var img = fig.querySelector('img');
        p = fetch(img.src).then(function (r) { return r.blob(); })
          .then(function (b) { return navigator.clipboard.write([new ClipboardItem({ 'image/png': b })]); });
      } else p = writeHtml(fig.innerHTML, fig.innerText);
    }
    if (p && p.then) p.then(function () { done(btn); }, function () { /* sin permiso para copiar */ });
  });
})();
