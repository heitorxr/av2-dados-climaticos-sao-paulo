arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")
ui <- criar_ui_global(inicial, cadastro)
# Percorre tags reais, sem depender de indentação do HTML.
localizar <- function(no, id) {
  if (inherits(no, "shiny.tag") && identical(no$attribs$id, id)) return(list(no))
  filhos <- if (inherits(no, "shiny.tag")) no$children else if (is.list(no)) no else list()
  purrr::flatten(purrr::map(filhos, localizar, id = id))
}
barra <- localizar(ui, "controles-laterais")
if (length(barra) != 1L) stop("RED: filtros ainda não estão em uma barra lateral única.")
stopifnot(identical(barra[[1]]$name, "aside"))
for (id in c("cidades", "variavel", "janela", "comuns", "automatico", "atualizar", "baixar")) {
  stopifnot(length(localizar(ui, id)) == 1L, length(localizar(barra[[1]], id)) == 1L)
}
if (length(localizar(barra[[1]], "diaria"))) stop("RED: o resumo diário ainda está na sidebar, não abaixo do título da série.")
painel_serie <- localizar(ui, "painel-serie")
stopifnot(length(painel_serie) == 1L, length(localizar(ui, "diaria")) == 1L,
  length(localizar(painel_serie[[1]], "diaria")) == 1L)
html_serie <- as.character(painel_serie[[1]])
stopifnot(regexpr('id="titulo_serie"', html_serie, fixed = TRUE)[1] < regexpr('id="diaria"', html_serie, fixed = TRUE)[1],
  regexpr('id="diaria"', html_serie, fixed = TRUE)[1] < regexpr('id="serie"', html_serie, fixed = TRUE)[1])
html <- as.character(ui)
stopifnot(grepl("Pontos transparentes: observações externas com margem visual.", html, fixed = TRUE),
  !grepl("Pontos cinza", html, fixed = TRUE))
shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c", janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  h <- output$metricas$html
  stopifnot(grepl("Boletins no recorte", h, fixed = TRUE),
    grepl("Observações comparáveis", h, fixed = TRUE),
    grepl('class="metrica-rotulo"', h, fixed = TRUE),
    grepl(paste0('class="metrica-valor">', formatC(nrow(serie()), format = "d", big.mark = ".", decimal.mark = ",")), h, fixed = TRUE),
    grepl(paste0(formatC(length(unique(analise()$comparaveis$instante)), format = "d", big.mark = ".", decimal.mark = ","), " horas de referência"), h, fixed = TRUE))
})
stopifnot(identical(contagem_global(3679), "3.679"), identical(contagem_global(0), "0"))
cat("Filtros globais na sidebar, resumo diário abaixo do título da série e indicadores hierarquizados; contagens preservadas.\n")
