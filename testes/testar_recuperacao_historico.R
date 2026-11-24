arquivo <- sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), '..'), winslash = '/')
.libPaths(c(file.path(raiz, '.biblioteca'), .libPaths()))
source(file.path(raiz, 'R', 'coleta.R'), encoding = 'UTF-8')
if (!'conflitos' %in% names(formals(combinar_observacoes))) stop('RED: um conflito ainda impede integrar as outras observações do lote')
tempo <- Sys.time() - 3600
antigos <- .global_normalizar('SBGR', tempo, 22, 18, 7, 'NOAA teste', 'METAR EXCLUSIVO DE TESTE A')
novos <- dplyr::bind_rows(
  .global_normalizar('SBGR', tempo, 21, 18, 6, 'IEM teste', 'METAR EXCLUSIVO DE TESTE B'),
  .global_normalizar('SBSP', tempo + 60, 20, 15, 0, 'IEM teste', 'METAR EXCLUSIVO DE TESTE C'))
stopifnot(inherits(try(combinar_observacoes(antigos, novos), silent = TRUE), 'try-error'))
uniao <- combinar_observacoes(antigos, novos, conflitos = 'preservar')
stopifnot(nrow(uniao) == 2L, uniao$temperatura_c[uniao$estacao_id == 'SBGR'] == 22,
          uniao$vento_kmh[uniao$estacao_id == 'SBSP'] == 0,
          nrow(attr(uniao, 'conflitos')) == 2L)
repetir <- combinar_observacoes(uniao, novos, conflitos = 'preservar')
stopifnot(identical(uniao, repetir))
cat('Conflitos: registro anterior preservado, demais boletins aceitos e repetição idempotente.\n')

if (!exists('.global_inicio_historico')) stop('RED: recuperação ainda depende do último boletim, não da cobertura histórica')
estado <- .global_estado(antigos)
estado$historico_em <- Sys.time() - 3 * 86400
estado$dados$observado_em <- Sys.time() - 60
attr(estado, 'historico_por_estacao') <- tibble::tibble(
  estacao_id = estacoes_globais()$estacao_id, observado_ate = estado$historico_em)
esperado <- estado$historico_em - 86400
stopifnot(as.numeric(.global_inicio_historico(estado)) == as.numeric(esperado))
estado$historico_em <- as.POSIXct(NA)
stopifnot(.global_inicio_historico(estado) == as.POSIXct('2026-10-14 22:00:00', tz = 'UTC'))
cat('Recuperação: janela ancorada na sincronização IEM, não avança com boletins NOAA e recobre falhas prolongadas.\n')

# O fluxo completo usa cache e transporte isolados, nunca os dados de produção.
env <- new.env(parent = globalenv())
sys.source(file.path(raiz, 'R', 'coleta.R'), envir = env)
tmp <- tempfile('recuperacao-met ar-'); dir.create(file.path(tmp, 'cache'), recursive = TRUE)
tempo_fluxo <- lubridate::floor_date(Sys.time(), 'second') - 3600
antes <- env$.global_estado(env$.global_normalizar('SBGR', tempo_fluxo, 22, 18, 7, 'NOAA teste', 'TESTE A'))
antes$historico_em <- tempo_fluxo - 3 * 86400
attr(antes, 'historico_por_estacao') <- tibble::tibble(
  estacao_id = env$estacoes_globais()$estacao_id, observado_ate = antes$historico_em)
saveRDS(antes, file.path(tmp, 'cache', 'historico.rds'))
urls <- character()
transporte <- function(url, arquivo, timeout) {
  urls <<- c(urls, url)
  if (grepl('aviationweather', url)) {
    jsonlite::write_json(list(list(icaoId = 'SBGR', obsTime = as.numeric(tempo_fluxo),
      temp = 22, dewp = 18, wspd = 7, rawOb = 'TESTE A')), arquivo, auto_unbox = TRUE, digits = NA)
  } else {
    tibble::tibble(station = c('SBGR', 'SBSP'),
      valid = format(c(tempo_fluxo, tempo_fluxo - 2 * 86400), '%Y-%m-%d %H:%M:%S', tz = 'UTC'),
      tmpf = c(69.8, 68), dwpf = c(64.4, 59), sknt = c(6, 0), metar = c('TESTE B', 'TESTE C')) |>
      readr::write_csv(arquivo)
  }
}
env$.global_baixar <- transporte
resultado <- env$atualizar_global(tmp, forcar = TRUE, recuperar_historico = TRUE)
inicio_url <- utils::URLencode(format(antes$historico_em - 86400, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'), reserved = TRUE)
stopifnot(grepl(paste0('sts=', inicio_url), urls[2], fixed = TRUE), nrow(resultado$dados) == 1L,
  !'SBGR' %in% resultado$dados$estacao_id,
  !is.null(attr(resultado, 'historico_coberto_ate')), nrow(attr(resultado, 'conflitos_observacoes')) == 2L,
  is.null(attr(resultado, 'historico_erro')), is.null(resultado$erro),
  file.exists(file.path(tmp, 'cache', 'conflitos_observacoes.csv')),
  identical(env$carregar_global(tmp), resultado))
repetido <- env$atualizar_global(tmp, forcar = TRUE, recuperar_historico = TRUE)
stopifnot(identical(resultado$dados, repetido$dados), nrow(attr(repetido, 'conflitos_observacoes')) == 2L)
env$.global_baixar <- function(...) stop('SEM REDE: fixture')
falhou <- env$atualizar_global(tmp, forcar = TRUE, recuperar_historico = TRUE)
stopifnot(identical(falhou$dados, repetido$dados),
  identical(attr(falhou, 'historico_coberto_ate'), attr(repetido, 'historico_coberto_ate')),
  grepl('SEM REDE', falhou$erro, fixed = TRUE))
unlink(tmp, recursive = TRUE)
cat('Integração: lacuna de vários dias recuperada apesar de NOAA recente e conflito; falhas não avançam a cobertura nem removem dados.\n')

# Uma estação atrasada no IEM não pode ser escondida pelas outras estações recentes.
parcial <- .global_estado(antigos)
parcial$historico_em <- Sys.time()
attr(parcial, 'historico_coberto_ate') <- parcial$historico_em
atrasado <- parcial$historico_em - 3 * 86400
attr(parcial, 'historico_por_estacao') <- tibble::tibble(
  estacao_id = estacoes_globais()$estacao_id,
  observado_ate = dplyr::if_else(estacao_id == 'SBSP', atrasado, parcial$historico_em))
if (as.numeric(.global_inicio_historico(parcial)) != as.numeric(atrasado - 86400))
  stop('RED: uma estação com histórico atrasado ainda pode ficar fora da próxima recuperação')
cat('Recuperação parcial: a estação mais atrasada mantém a janela histórica aberta.\n')

# IEM pode omitir uma estação inteira e disponibilizar seus boletins antigos depois.
local({
  env <- new.env(parent = globalenv())
  sys.source(file.path(raiz, 'R', 'coleta.R'), envir = env)
  tmp <- tempfile('historico-estacao-ausente-')
  dir.create(file.path(tmp, 'cache'), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  inicio <- as.POSIXct('2026-10-14 22:00:00', tz = 'UTC')
  recente <- lubridate::floor_date(Sys.time(), 'second') - 3600
  antigo <- inicio + 86400
  lote <- tibble::tibble(station = c('SBSP', 'SBGR', 'SBKP'),
    valid = format(recente, '%Y-%m-%d %H:%M:%S', tz = 'UTC'),
    tmpf = 68, dwpf = 59, sknt = 0, metar = 'TESTE RECENTE')
  urls <- character()
  chamadas_iem <- 0L
  env$.global_baixar <- function(url, arquivo, timeout) {
    urls <<- c(urls, url)
    if (grepl('aviationweather', url)) {
      jsonlite::write_json(list(list(icaoId = 'SBSP', obsTime = as.numeric(recente),
        temp = 20, dewp = 15, wspd = 0, rawOb = 'TESTE RECENTE')),
        arquivo, auto_unbox = TRUE, digits = NA)
    } else {
      chamadas_iem <<- chamadas_iem + 1L
      resposta <- lote
      if (chamadas_iem > 1L) resposta <- dplyr::bind_rows(resposta,
        tibble::tibble(station = 'SBSJ',
          valid = format(antigo, '%Y-%m-%d %H:%M:%S', tz = 'UTC'),
          tmpf = 68, dwpf = 59, sknt = 0, metar = 'TESTE TARDIO SBSJ'))
      # O transporte respeita a janela pedida: não entrega boletins fora dela.
      sts <- utils::URLdecode(sub('.*[?&]sts=([^&]+).*', '\\1', url))
      resposta |>
        dplyr::filter(as.POSIXct(valid, tz = 'UTC') >= as.POSIXct(sts, format = '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')) |>
        readr::write_csv(arquivo)
    }
  }
  primeiro <- env$atualizar_global(tmp, forcar = TRUE, recuperar_historico = TRUE)
  marcadores <- attr(primeiro, 'historico_por_estacao')
  stopifnot(nrow(primeiro$dados) == 3L, !'SBSJ' %in% primeiro$dados$estacao_id,
    is.data.frame(marcadores), nrow(marcadores) == 3L,
    !'SBSJ' %in% marcadores$estacao_id, is.null(primeiro$erro),
    attr(primeiro, 'historico_coberto_ate') > antigo + 86400,
    is.null(attr(primeiro, 'conflitos_observacoes')))
  # Cache existente com metadados parciais deve manter os atributos e a pendência.
  carregado <- env$carregar_global(tmp)
  stopifnot(identical(carregado, primeiro))
  if (env$.global_inicio_historico(carregado) != inicio)
    stop('RED: marcador SBSJ ausente no cache parcial avança a janela e perde boletins históricos tardios')
  segundo <- env$atualizar_global(tmp, forcar = TRUE, recuperar_historico = TRUE)
  inicio_url <- utils::URLencode(format(inicio, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC'), reserved = TRUE)
  stopifnot(chamadas_iem == 2L,
    grepl(paste0('sts=', inicio_url), urls[4], fixed = TRUE),
    nrow(segundo$dados) == 4L,
    sum(segundo$dados$estacao_id == 'SBSJ' & segundo$dados$observado_em == antigo) == 1L,
    setequal(attr(segundo, 'historico_por_estacao')$estacao_id, env$estacoes_globais()$estacao_id),
    is.null(segundo$erro), is.null(attr(segundo, 'conflitos_observacoes')),
    identical(env$carregar_global(tmp), segundo),
    env$.global_inicio_historico(segundo) == inicio)
  cat('Estação ausente: cache parcial mantém a janela inicial e recupera SBSJ tardia sem inventar medições ou conflitos.\n')
})
