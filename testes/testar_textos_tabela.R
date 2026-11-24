arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")

removidos <- c("não são dados SIMEPAR", "não uma terceira leitura independente",
  "não o clima nem a média espacial das cidades", "Horas sucessivas não são independentes",
  "cálculos e código disponíveis para revisão e compreensão do autor", "não há imputação",
  "Essas leituras não entram nos cálculos nem no CSV; os registros originais permanecem na auditoria.",
  "A data da consulta não substitui a data da observação.",
  "Uma estação pode deixar de emitir boletins à noite.")
html <- as.character(criar_ui_global(inicial, cadastro))
frase_correlacao <- "Correlação de Spearman entre temperatura e umidade relativa derivada, no recorte selecionado."
if (!grepl(frase_correlacao, html, fixed = TRUE)) stop("RED: falta a explicação aprovada da correlação.")
stopifnot(regexpr("Correlação global e por estação", html, fixed = TRUE)[1] <
  regexpr(frase_correlacao, html, fixed = TRUE)[1],
  regexpr(frase_correlacao, html, fixed = TRUE)[1] < regexpr('id="correlacoes"', html, fixed = TRUE)[1],
  !grepl("— para o conjunto das cidades e para cada estação.", html, fixed = TRUE))
for (trecho in removidos) {
  if (grepl(trecho, html, fixed = TRUE)) stop(paste("RED: ressalva ainda presente:", trecho))
}
stopifnot(grepl('id="titulo-boletins"', html, fixed = TRUE),
  grepl('class="dados-tabela tabela-boletins"', html, fixed = TRUE),
  grepl('aria-labelledby="titulo-boletins"', html, fixed = TRUE),
  grepl('tabindex="0"', html, fixed = TRUE))

shiny::testServer(servidor, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c",
    janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  dados_antes <- serie()
  resumo_antes <- analise()$resumo
  tabela <- output$tabela
  stopifnot(grepl("table-hover", tabela, fixed = TRUE),
    grepl("Cidade", tabela, fixed = TRUE), grepl("ICAO", tabela, fixed = TRUE),
    grepl("Hora de referência", tabela, fixed = TRUE),
    grepl("Boletim observado", tabela, fixed = TRUE),
    grepl("Umidade derivada %", tabela, fixed = TRUE),
    grepl(numero_global(dados_antes$temperatura_c[1]), tabela, fixed = TRUE))
  linhas <- regmatches(tabela, gregexpr("<tr>", tabela, fixed = TRUE))[[1]]
  stopifnot(length(linhas) == nrow(dados_antes) + 1L)
  for (codigo in unique(dados_antes$estacao_id)) stopifnot(grepl(codigo, tabela, fixed = TRUE))
  for (instante in unique(format(dados_antes$observado_em, "%d/%m %H:%M", tz = "America/Sao_Paulo"))) {
    stopifnot(grepl(instante, tabela, fixed = TRUE))
  }
  b <- base()
  attr(b, "conflitos_observacoes") <- data.frame(estacao_id = "SBGR", observado_em = t[1])
  base(b)
  for (trecho in removidos) stopifnot(!grepl(trecho, paste(output$qualidade, output$divergencias$html), fixed = TRUE))
  stopifnot(grepl("por divergência entre fontes.", output$divergencias$html, fixed = TRUE),
    identical(dados_antes, serie()), identical(resumo_antes, analise()$resumo))
  session$setInputs(cidades = cadastro$estacao[1])
  stopifnot(!grepl(cadastro$estacao[2], output$tabela, fixed = TRUE))
})
css <- paste(readLines(file.path(raiz, "www", "estilo.css"), encoding = "UTF-8"), collapse = "\n")
stopifnot(grepl(".tabela-boletins", css, fixed = TRUE),
  grepl("#tabela thead th", css, fixed = TRUE), grepl("font-variant-numeric: tabular-nums", css, fixed = TRUE))
cat("Textos solicitados removidos; tabela acessível, formatada e reativa; leituras e resumos preservados.\n")
