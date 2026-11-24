arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")

html <- as.character(criar_ui_global(inicial, cadastro))
if (grepl('id="curva_', html, fixed = TRUE) || grepl('id="legenda"', html, fixed = TRUE)) {
  stop("RED: o seletor e a legenda ainda se repetem fora do cabeçalho.")
}
stopifnot(length(gregexpr('id="cidades"', html, fixed = TRUE)[[1]]) == 1L)
for (cidade in cadastro$estacao) {
  stopifnot(grepl(paste0('color:', cores_av2[[cidade]]), html, fixed = TRUE),
            grepl(simbolos_av2[[cidade]], html, fixed = TRUE))
}
shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c",
                   janela = as.numeric(range(t)), comuns = TRUE,
                   automatico = FALSE, diaria = TRUE)
  original <- serie_visual()
  session$setInputs(cidades = "Guarulhos")
  stopifnot(identical(unique(serie_visual()$estacao), "Guarulhos"),
            identical(unique(serie()$estacao), "Guarulhos"),
            identical(unique(analise()$comparaveis$estacao), "Guarulhos"),
            identical(unique(analise()$turnos$estacao), "Guarulhos"),
            length(output$serie$src) == 1L)
  p <- plotar_serie(serie(), input$cidades, input$variavel, TRUE)
  stopifnot(identical(unique(ggplot2::ggplot_build(p)$data[[2]]$colour),
                      unname(cores_av2[["Guarulhos"]])))
  session$setInputs(cidades = character())
  mensagem <- tryCatch({ output$serie; "" }, error = conditionMessage)
  stopifnot(grepl("Selecione pelo menos uma cidade", mensagem, fixed = TRUE))
  session$setInputs(cidades = cadastro$estacao)
  stopifnot(identical(serie_visual(), original))
  session$setInputs(diaria = FALSE, cidades = "São Paulo")
  stopifnot(identical(unique(serie_visual()$estacao), "São Paulo"),
            identical(serie_visual()$.y, serie()$temperatura_c))
})
cat("Cidades: seletor único no cabeçalho, legenda canônica, filtros compartilhados e retorno verificados.\n")
