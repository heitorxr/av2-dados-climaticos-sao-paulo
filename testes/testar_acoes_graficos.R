arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_sidebar_metricas.R"), encoding = "UTF-8")

# Cada cartão reúne título, ajuda discreta e exportação da imagem exibida.
notas <- c(
  serie = "No horário, trechos mais transparentes ligam leituras que delimitam lacunas.",
  comparacao = "Pontos transparentes: observações externas com margem visual.",
  associacao = "Células de 1 °C × 5 pontos percentuais: azul mais escuro = maior frequência (escala log). Branco = nenhuma.",
  turnos = "Cada linha representa uma cidade; os pontos são médias das horas disponíveis da variável, independentemente do filtro de horas comuns."
)
for (id in names(notas)) {
  painel <- localizar(ui, paste0("painel-", id))
  if (length(painel) != 1L) stop("RED: falta cartão identificado com ações para ", id)
  html_painel <- as.character(painel[[1]])
  if (!grepl('class="cabecalho-grafico"', html_painel, fixed = TRUE)) stop("RED: falta cabeçalho compacto com tooltip e PNG para ", id)
  stopifnot(!grepl('class="nota"', html_painel, fixed = TRUE))
  ajuda <- localizar(painel[[1]], paste0("ajuda-", id))
  stopifnot(length(ajuda) == 1L, identical(ajuda[[1]]$name, "bslib-tooltip"),
    grepl(notas[[id]], as.character(ajuda[[1]]), fixed = TRUE))
  png <- localizar(painel[[1]], paste0("png_", id))
  stopifnot(length(png) == 1L, identical(png[[1]]$name, "a"),
    identical(png[[1]]$attribs[["data-grafico"]], id),
    identical(png[[1]]$attribs$download, paste0("metar_", id, ".png")),
    identical(png[[1]]$attribs[["aria-label"]], "Exportar PNG"))
  # As caixas de detalhe interativo não foram escondidas nem removidas.
  stopifnot(length(localizar(painel[[1]], paste0("detalhe_", id))) == 1L)
}
stopifnot(file.exists(file.path(raiz, "www", "acoes-graficos.js")))
script <- paste(readLines(file.path(raiz, "www", "acoes-graficos.js"), encoding = "UTF-8"), collapse = "\n")
html <- htmltools::renderTags(ui)
stopifnot(grepl(script, paste(html$head, html$html), fixed = TRUE))
cat("Quatro cartões: tooltips com notas preservadas, PNG independente e detalhes interativos mantidos.\n")
