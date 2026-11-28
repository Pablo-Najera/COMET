/* Comportamiento de la interfaz de COMET.
 * Los clics se gestionan por delegación, porque la mayor parte del
 * contenido se genera desde el servidor y se sustituye a menudo. */
(function () {
  'use strict';

  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }

  window.CometUI = {
    renderVariable: function (d, esc, measures) {
      var m = measures[d.value];
      var icon = m ? '<span class="cm-measure cm-measure-' + m + '"></span>' : '';
      return '<div>' + icon + esc(d.label) + '</div>';
    }
  };

  document.addEventListener('click', function (ev) {
    var t = ev.target;
    var el;

    if ((el = t.closest('.cm-remove'))) {
      ev.stopPropagation();
      send('remove_instance', el.getAttribute('data-id'));
      return;
    }
    if ((el = t.closest('.cm-copy'))) {
      ev.stopPropagation();
      var code = el.closest('.cm-syntax').querySelector('code').innerText;
      var label = el.textContent;
      navigator.clipboard.writeText(code).then(function () {
        el.textContent = el.getAttribute('data-done');
        setTimeout(function () { el.textContent = label; }, 1500);
      });
      return;
    }
    if ((el = t.closest('.cm-new-analysis'))) {
      send('new_analysis', el.getAttribute('data-analysis'));
      return;
    }
    if ((el = t.closest('.cm-tab'))) {
      send('view_switch', el.getAttribute('data-view'));
      return;
    }
    if ((el = t.closest('.cm-result'))) {
      if (window.getSelection && String(window.getSelection()).length) return;
      send('select_instance', el.getAttribute('data-id'));
    }
  });

  document.addEventListener('change', function (ev) {
    var el = ev.target.closest('.cm-measure-select');
    if (el) send('set_measure', { var: el.getAttribute('data-var'), measure: el.value, nonce: Math.random() });
  });

  function markActive(id) {
    document.querySelectorAll('.cm-result').forEach(function (r) {
      r.classList.toggle('is-active', r.getAttribute('data-id') === id);
    });
  }

  var activeId = null;

  document.addEventListener('DOMContentLoaded', function () {
    Shiny.addCustomMessageHandler('comet-active', function (msg) {
      activeId = msg.id;
      markActive(activeId);
      var r = activeId && document.querySelector('.cm-result[data-id="' + activeId + '"]');
      if (r && !r.dataset.seen) { r.dataset.seen = '1'; r.scrollIntoView({ block: 'nearest', behavior: 'smooth' }); }
    });
    // Al volver a dibujar la lista de resultados, se conserva el marcado del
    // análisis activo.
    $(document).on('shiny:value', function (ev) {
      if (ev.name === 'results_panel') setTimeout(function () { markActive(activeId); }, 0);
    });
  });
})();
