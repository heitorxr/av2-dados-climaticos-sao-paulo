(function () {
  "use strict";

  // Baixa os mesmos bytes do PNG desenhado pelo R, sem refazer a análise.
  document.addEventListener("click", function (evento) {
    const botao = evento.target.closest("a.exportar-png");
    if (!botao) return;
    const grafico = document.getElementById(botao.dataset.grafico);
    const imagem = grafico && grafico.querySelector("img");
    if (!imagem || !imagem.complete || !imagem.naturalWidth ||
        grafico.matches(".recalculating, .shiny-output-error")) {
      evento.preventDefault();
      return;
    }
    botao.href = imagem.currentSrc || imagem.src;
  });

  // O conteúdo do tooltip só entra no DOM quando ele é aberto.
  document.addEventListener("shown.bs.tooltip", function (evento) {
    const id = evento.target.getAttribute("aria-describedby");
    const tooltip = id && document.getElementById(id);
    if (tooltip && window.MathJax && window.MathJax.Hub) {
      window.MathJax.Hub.Queue(["Typeset", window.MathJax.Hub, tooltip]);
    }
  });
})();
