script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")
if (!exists("avisos_atualizacao_global")) stop("RED: falta aviso explícito para dados e consultas desatualizados")
agora_teste <- Sys.time()
ok <- inicial
ok$dados$observado_em <- rep(agora_teste - 1800, nrow(ok$dados))
ok$coletado_em <- ok$tentativa_em <- ok$historico_em <- agora_teste - 60
stopifnot(length(avisos_atualizacao_global(ok, cadastro$estacao, agora_teste)) == 0L)
falha <- ok; falha$erro <- "NOAA: timeout (fixture)"
stopifnot(any(grepl("Falha", avisos_atualizacao_global(falha, cadastro$estacao, agora_teste), fixed = TRUE)))
conflito <- ok
attr(conflito, "conflitos_observacoes") <- data.frame(estacao_id = "SBGR", observado_em = agora_teste - 3600)
stopifnot(length(avisos_atualizacao_global(conflito, cadastro$estacao, agora_teste)) == 0L)
velho <- ok; velho$dados$observado_em <- velho$dados$observado_em - 10800
stopifnot(any(grepl("2 horas", avisos_atualizacao_global(velho, cadastro$estacao, agora_teste), fixed = TRUE)))
sem_coleta <- ok; sem_coleta$coletado_em <- agora_teste - 601
stopifnot(any(grepl("10 minutos", avisos_atualizacao_global(sem_coleta, cadastro$estacao, agora_teste), fixed = TRUE)))
sem_historico <- ok; sem_historico$historico_em <- as.POSIXct(NA)
stopifnot(any(grepl("Histórico IEM", avisos_atualizacao_global(sem_historico, cadastro$estacao, agora_teste), fixed = TRUE)))
incompleto <- ok; incompleto$dados$temperatura_c <- NA_real_
stopifnot(any(grepl("medições ausentes", avisos_atualizacao_global(incompleto, cadastro$estacao, agora_teste), fixed = TRUE)))
cat("Avisos: divergência sem alerta no topo; falhas, boletins antigos, coleta parada, histórico não confirmado e medidas ausentes continuam sinalizados.\n")

srv_falha <- criar_servidor_global(raiz, falha, function(...) stop("interrupção simulada"), identity, cadastro)
shiny::testServer(srv_falha, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c", janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  if (!grepl('role="alert"', output$situacao$html, fixed = TRUE)) stop("RED: falha ainda não tem aviso explícito no topo")
  stopifnot(grepl("Falha na atualização", output$situacao$html, fixed = TRUE))
  antes <- base()$dados
  session$setInputs(atualizar = 1)
  stopifnot(identical(base()$dados, antes), grepl("interrupção simulada", base()$erro, fixed = TRUE),
            length(output$serie$src) == 1L)
})
relogio <- agora_teste
consultas <- 0L
buscar_teste <- function(...) {
  consultas <<- consultas + 1L
  novo <- ok
  novo$coletado_em <- novo$tentativa_em <- novo$historico_em <- relogio
  novo
}
srv_relogio <- criar_servidor_global(raiz, ok, buscar_teste, identity, cadastro, agora = function() relogio)
shiny::testServer(srv_relogio, {
  session$setInputs(cidades = cadastro$estacao, variavel = "temperatura_c", janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  stopifnot(grepl('role="status"', output$situacao$html, fixed = TRUE))
  relogio <<- relogio + 601
  session$elapse(600001)
  stopifnot(grepl("10 minutos", output$situacao$html, fixed = TRUE), consultas == 0L)
  session$setInputs(atualizar = 1)
  stopifnot(consultas == 1L, grepl('role="status"', output$situacao$html, fixed = TRUE))
  stopifnot(!grepl("Boletim antigo", output$ultimos, fixed = TRUE))
  relogio <<- relogio + 7201
  session$elapse(60001)
  if (!grepl("Boletim antigo", output$ultimos, fixed = TRUE)) stop("RED: tabela de estações ainda não acompanha o envelhecimento dos boletins")
  stopifnot(consultas == 1L)
})
cat("Interface: aviso visível, relógio independente da coleta, falha inesperada sem perda da base e recuperação verificados.\n")
