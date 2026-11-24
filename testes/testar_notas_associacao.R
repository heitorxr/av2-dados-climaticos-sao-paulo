arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")
html <- as.character(criar_ui_global(inicial, cadastro))
removidos <- c("dias parciais não representam 24 horas", "não são medições",
  "Tabela e CSV mantêm somente os registros disponíveis.", "não é intervalo de confiança",
  "Números aparecem quando cabem.", "Desmarque para ver os pontos originais, sem deslocamento.",
  "Correlação descreve associação, não causalidade.",
  "A umidade deriva de temperatura e ponto de orvalho; há dependência matemática entre as variáveis.",
  "Turno sem observações fica sem ponto e interrompe a linha; não usamos zero para ausência.",
  "Vento zero é uma leitura válida.", "No diário, o hover informa",
  "Toque/clique ou passe o mouse")
for (texto in removidos) {
  if (grepl(texto, html, fixed = TRUE)) stop("RED: trecho ainda presente: ", texto)
}
stopifnot(!grepl('id="frequencias"', html, fixed = TRUE),
          grepl('id="titulo_associacao"', html, fixed = TRUE))
p <- plotar_associacao(inicial$dados)
stopifnot(inherits(p, "ggplot"), sum(p$data$n) == nrow(inicial$dados),
          any(vapply(p$layers, function(l) inherits(l$geom, "GeomRect"), logical(1))),
          !any(vapply(p$layers, function(l) inherits(l$geom, "GeomText") ||
            inherits(l$geom, "GeomPoint"), logical(1))))
for (largura in c(320, 1100, 2000)) {
  caminho <- tempfile(fileext = ".png")
  grDevices::png(caminho, width = largura, height = 360)
  print(p)
  grDevices::dev.off()
  stopifnot(file.info(caminho)$size > 0)
  unlink(caminho)
}
shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c",
    janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  stopifnot(!grepl("Spearman", output$metricas$html, fixed = TRUE),
            !grepl("\\rho_S", output$metricas$html, fixed = TRUE),
            sum(gregexpr('class="metrica"', output$metricas$html, fixed = TRUE)[[1]] > 0) == 2L,
            grepl("toque/clique ou passe o mouse", output$detalhe_turnos$html, fixed = TRUE))
  conferir <- function() {
    z <- analise()$comparaveis
    esperado <- numero_global(correlacao_segura(z$temperatura_c, z$umidade_pct), 3)
    stopifnot(grepl("\\rho_S", output$titulo_associacao$html, fixed = TRUE),
              grepl(esperado, output$titulo_associacao$html, fixed = TRUE),
              grepl("Spearman", output$titulo_associacao$html, fixed = TRUE),
              grepl("MathJax.Hub.Queue", output$titulo_associacao$html, fixed = TRUE))
  }
  conferir()
  session$setInputs(cidades = "São Paulo", comuns = FALSE)
  conferir()
  session$setInputs(janela = rep(as.numeric(max(t)), 2))
  conferir()
  stopifnot(grepl("—", output$titulo_associacao$html, fixed = TRUE),
            grepl("células ocupadas", output$detalhe_associacao$html, fixed = TRUE))
})
cat("Notas encurtadas, associação somente por células sem números e cabeçalho Spearman reativo verificados.\n")
