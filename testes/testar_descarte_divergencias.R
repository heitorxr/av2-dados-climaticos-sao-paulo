script <- sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(script), '..'), winslash = '/')
.libPaths(c(file.path(raiz, '.biblioteca'), .libPaths()))
source(file.path(raiz, 'R', 'coleta.R'), encoding = 'UTF-8')
instante <- Sys.time() - 1800
antigo <- .global_normalizar('SBGR', instante, 22, 18, 7, 'NOAA teste', 'TESTE A')
recebido <- dplyr::bind_rows(
  .global_normalizar('SBGR', instante, 21, 18, 6, 'IEM teste', 'TESTE B'),
  .global_normalizar('SBSP', instante, 20, 15, 0, 'IEM teste', 'TESTE C'))
estado <- .global_integrar(.global_estado(antigo), recebido)
if ('SBGR' %in% estado$dados$estacao_id) stop('RED: observação divergente ainda entra na base analisável')
stopifnot(nrow(estado$dados) == 1L, estado$dados$estacao_id == 'SBSP',
          nrow(attr(estado, 'conflitos_observacoes')) == 2L)
repetido <- .global_integrar(estado, recebido)
stopifnot(identical(estado$dados, repetido$dados), nrow(attr(repetido, 'conflitos_observacoes')) == 2L)
somente_bloqueado <- .global_integrar(estado, recebido[1, , drop = FALSE])
stopifnot(identical(estado$dados, somente_bloqueado$dados))

# Migra um cache antigo sem apagar os originais nem ressuscitar o registro excluído.
legado <- estado
legado$dados <- dplyr::bind_rows(antigo, estado$dados) |> as.data.frame()
legado$erro <- 'Conflito ambiental: 1 observações divergentes preservadas para revisão; demais boletins integrados.'
tmp <- tempfile('descarte-'); dir.create(file.path(tmp, 'cache'), recursive = TRUE)
saveRDS(legado, file.path(tmp, 'cache', 'historico.rds'))
limpo <- carregar_global(tmp)
stopifnot(identical(limpo$dados, estado$dados), is.null(limpo$erro))
legado$erro <- paste('NOAA: timeout;', legado$erro, '; IEM: rede indisponível')
saveRDS(legado, file.path(tmp, 'cache', 'historico.rds'))
falha_real <- carregar_global(tmp)
stopifnot(grepl('NOAA: timeout', falha_real$erro, fixed = TRUE),
          grepl('IEM: rede indisponível', falha_real$erro, fixed = TRUE),
          !grepl('Conflito ambiental', falha_real$erro, fixed = TRUE))
unlink(tmp, recursive = TRUE)

source(file.path(raiz, 'testes', 'testar_servidor.R'), encoding = 'UTF-8')
fresco <- inicial
fresco$dados$observado_em <- rep(Sys.time() - 60, nrow(fresco$dados))
fresco$coletado_em <- fresco$tentativa_em <- fresco$historico_em <- Sys.time()
attr(fresco, 'conflitos_observacoes') <- attr(estado, 'conflitos_observacoes')
srv <- criar_servidor_global(raiz, fresco, function(...) fresco, identity, cadastro)
shiny::testServer(srv, {
  session$setInputs(cidades = cadastro$estacao, variavel = 'temperatura_c', janela = as.numeric(range(t)), comuns = TRUE, automatico = FALSE)
  stopifnot(grepl('role="status"', output$situacao$html, fixed = TRUE),
    !grepl('Divergência', output$situacao$html, fixed = TRUE),
    grepl('excluída', output$divergencias$html, fixed = TRUE),
    grepl('class="nota"', output$divergencias$html, fixed = TRUE))
})
cat('Descarte: leitura removida, bloqueio persistente, cache legado migrado e nota discreta na aba de dados.\n')
