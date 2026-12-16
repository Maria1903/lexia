// Lexia: painéis redimensionáveis | Prof.ª Dr.ª Maria do Carmo Soares de Lima
(function () {
  "use strict";

  function debounce(fn, ms) {
    var t;
    return function () { clearTimeout(t); t = setTimeout(fn, ms); };
  }

  // Avisa o Shiny que os tamanhos mudaram, para redesenhar gráficos e tabelas
  var avisar = debounce(function () {
    window.dispatchEvent(new Event("resize"));
    if (window.jQuery && jQuery.fn.dataTable) {
      jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    }
  }, 150);

  function arrastar(alca, aoMover) {
    alca.addEventListener("pointerdown", function (e) {
      e.preventDefault();
      alca.setPointerCapture(e.pointerId);
      alca.classList.add("ativo");
      document.body.style.userSelect = "none";
      function mover(ev) { aoMover(ev); avisar(); }
      function soltar() {
        alca.classList.remove("ativo");
        document.body.style.userSelect = "";
        alca.removeEventListener("pointermove", mover);
        alca.removeEventListener("pointerup", soltar);
        alca.removeEventListener("pointercancel", soltar);
      }
      alca.addEventListener("pointermove", mover);
      alca.addEventListener("pointerup", soltar);
      alca.addEventListener("pointercancel", soltar);
    });
  }

  function definirProporcao(a, b, p) {
    a.style.flex = "0 0 calc(" + p + "% - 6px)";
    b.style.flex = "0 0 calc(" + (100 - p) + "% - 6px)";
  }

  // Divisória entre dois painéis
  function montarSplit(c) {
    if (c.dataset.lexiaPronto) return;
    var paineis = c.querySelectorAll(":scope > .lexia-pane");
    if (paineis.length !== 2) return;
    c.dataset.lexiaPronto = "1";
    var a = paineis[0], b = paineis[1];
    var g = document.createElement("div");
    g.className = "lexia-gutter";
    g.title = "Arraste para redimensionar (duplo clique para restaurar)";
    c.insertBefore(g, b);
    arrastar(g, function (ev) {
      var r = c.getBoundingClientRect();
      var p = Math.max(15, Math.min(85, (ev.clientX - r.left) / r.width * 100));
      definirProporcao(a, b, p.toFixed(1));
    });
    g.addEventListener("dblclick", function () {
      definirProporcao(a, b, Number(c.dataset.inicial) || 50);
      avisar();
    });
  }

  // Alça na borda da barra lateral
  function montarSidebar(layout) {
    if (layout.dataset.lexiaPronto) return;
    var sb = layout.querySelector(":scope > .sidebar");
    if (!sb) return;
    layout.dataset.lexiaPronto = "1";
    var h = document.createElement("div");
    h.className = "lexia-sb-handle";
    h.title = "Arraste para ajustar a largura do painel";
    layout.appendChild(h);
    arrastar(h, function (ev) {
      var r = layout.getBoundingClientRect();
      var w = Math.max(200, Math.min(r.width * 0.6, ev.clientX - r.left));
      layout.style.setProperty("--_sidebar-width", w + "px");
      layout.style.setProperty("--bslib-sidebar-width", w + "px");
    });
  }

  // Gráficos: quando a altura muda (arrastando o canto), o Shiny redesenha
  var observador = ("ResizeObserver" in window) ? new ResizeObserver(avisar) : null;

  function varrer() {
    document.querySelectorAll(".lexia-split").forEach(montarSplit);
    document.querySelectorAll(".bslib-sidebar-layout").forEach(montarSidebar);
    if (observador) {
      document.querySelectorAll(".shiny-plot-output").forEach(function (el) {
        if (!el.dataset.lexiaObs) { el.dataset.lexiaObs = "1"; observador.observe(el); }
      });
    }
  }

  var varrerDepois = debounce(varrer, 100);
  document.addEventListener("DOMContentLoaded", function () {
    varrer();
    new MutationObserver(varrerDepois).observe(document.body, { childList: true, subtree: true });
  });
})();
