script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")
html <- as.character(criar_ui_global(inicial, cadastro))
if (grepl("O que significa próximo do tempo real?", html, fixed = TRUE)) stop("RED: bloco de ajuda removido pelo usuário ainda aparece")
stopifnot(!grepl("O painel consulta a NOAA a cada cinco minutos enquanto estiver aberto.", html, fixed = TRUE),
          grepl("Fontes e transformações", html, fixed = TRUE),
          grepl("Consultar atualizações a cada 5 minutos", html, fixed = TRUE))
cat("Interface: bloco solicitado removido; atualização e demais métodos preservados.\n")
renderizado <- htmltools::renderTags(criar_ui_global(inicial, cadastro))
if (!grepl("MathJax.js", paste(renderizado$head, renderizado$html), fixed = TRUE)) stop("RED: renderização matemática MathJax ainda não integrada")
stopifnot(grepl('id="notacao-variaveis"', html, fixed = TRUE),
          grepl('id="formula-umidade"', html, fixed = TRUE),
          grepl("\\(T_d\\)", html, fixed = TRUE), grepl("\\frac", html, fixed = TRUE),
          grepl("\\(Q_1\\)", html, fixed = TRUE))
shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c", janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  session$flushReact()
  stopifnot(grepl("\\rho_S", output$titulo_associacao$html, fixed = TRUE),
            !grepl("\\rho_S", output$metricas$html, fixed = TRUE))
})
cat("Matemática: variáveis, frações, quartis e símbolo de correlação disponíveis em LaTeX.\n")

# A legenda do PNG usa plotmath, pois MathJax atua apenas no HTML.
plotar_teste <- plotar_associacao(inicial$dados)
stopifnot(inherits(plotar_teste, "ggplot"))
escala <- ggplot2::ggplot_build(plotar_teste)$plot$scales$get_scales("fill")
# ggplot2 normaliza expressões para uma lista de chamadas no build da escala.
rotulos_construidos <- escala$get_labels(escala$get_breaks())
stopifnot(length(rotulos_construidos) > 0L,
  all(vapply(as.list(rotulos_construidos), is.language, logical(1))))
legenda_capturada <- as.expression(rotulos_construidos)
arquivo_legenda <- tempfile(fileext = ".png")
png(arquivo_legenda, width = 900, height = 500)
print(plotar_teste)
dev.off()
stopifnot(file.info(arquivo_legenda)$size > 0)
unlink(arquivo_legenda)
if (!is.expression(legenda_capturada)) stop("RED: n da legenda ainda não usa notação matemática")
stopifnot(all(vapply(as.list(legenda_capturada), function(x) identical(x[[2]], quote(italic(n))), logical(1))))

shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c", janela = as.numeric(range(t)),
    comuns = TRUE, automatico = FALSE, diaria = TRUE)
  session$setInputs(click_associacao = list(x = 20.5, y = 82.5))
  stopifnot(grepl("\\(n = 1 \\)", output$detalhe_associacao$html, fixed = TRUE),
            grepl("MathJax.Hub.Queue", output$detalhe_associacao$html, fixed = TRUE),
            grepl("\\(n\\)", output$detalhe_turnos$html, fixed = TRUE),
            is.character(output$detalhe_serie$html), is.character(output$detalhe_comparacao$html))
})
cat("n: legenda plotmath, notas e detalhes interativos em notação matemática.\n")
