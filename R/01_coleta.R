# Observacoes reais METAR. Umidade e derivada (Magnus), nunca imputada.
estacoes_globais <- function() {
  tibble::tribble(
    ~estacao_id, ~estacao, ~aeroporto,
    "SBSP", "São Paulo", "Congonhas",
    "SBGR", "Guarulhos", "Guarulhos",
    "SBKP", "Campinas", "Viracopos",
    "SBSJ", "São José dos Campos", "Professor Urbano Ernesto Stumpf") |>
    as.data.frame()
}
.global_vazio <- function() {
  tibble::tibble(estacao_id = character(), estacao = character(),
    observado_em = as.POSIXct(character(), tz = "UTC"),
    instante = as.POSIXct(character(), tz = "America/Sao_Paulo"), datahora = character(),
    temperatura_c = double(), ponto_orvalho_c = double(), umidade_pct = double(),
    vento_kmh = double(), fonte = character(), metar = character()) |>
    as.data.frame()
}
.global_num <- function(x) {
  texto <- as.character(x)
  vazio <- is.na(texto) | texto %in% c("", "M", "NA", "null")
  y <- suppressWarnings(as.numeric(texto)); y[vazio] <- NA_real_
  if (any(!vazio & (!is.finite(y) | is.na(y)))) stop("Numero invalido na resposta")
  y
}
calcular_umidade_relativa <- function(temperatura_c, ponto_orvalho_c) {
  100 * exp(
    17.625 * ponto_orvalho_c / (243.04 + ponto_orvalho_c) -
      17.625 * temperatura_c / (243.04 + temperatura_c)
  )
}

.global_normalizar <- function(ids, tempos, temp, dew, vento, fonte, metar) {
  if (anyNA(tempos)) stop("Data de observacao invalida")
  tibble::tibble(estacao_id = ids, observado_em = lubridate::with_tz(tempos, "UTC"),
    temperatura_c = temp, ponto_orvalho_c = dew, vento_kmh = vento * 1.852,
    fonte = fonte, metar = metar) |>
    dplyr::filter(estacao_id %in% estacoes_globais()$estacao_id, observado_em <= Sys.time() + 300) |>
    dplyr::left_join(estacoes_globais(), by = "estacao_id") |>
    dplyr::select(-aeroporto) |>
    dplyr::mutate(instante = lubridate::with_tz(observado_em, "America/Sao_Paulo"),
      datahora = format(instante, "%d/%m/%Y %H:%M"),
      umidade_pct = calcular_umidade_relativa(temperatura_c, ponto_orvalho_c)) |>
    dplyr::select(dplyr::all_of(names(.global_vazio()))) |>
    as.data.frame()
}
.global_validar <- function(d) {
  if (!is.data.frame(d) || !all(names(.global_vazio()) %in% names(d)) || anyDuplicated(names(d))) stop("Esquema de observacoes invalido")
  if (!inherits(d$observado_em, "POSIXct") || !inherits(d$instante, "POSIXct") || anyNA(d$observado_em) || anyNA(d$instante)) stop("Instantes invalidos")
  if (anyNA(d$estacao_id) || any(!d$estacao_id %in% estacoes_globais()$estacao_id) || any(d$observado_em > Sys.time() + 300)) stop("Estacao ou data fora do escopo")
  if (anyNA(d$estacao) || any(d$estacao != estacoes_globais()$estacao[match(d$estacao_id, estacoes_globais()$estacao_id)])) stop("Nome de estacao invalido")
  for (nome in c("temperatura_c", "ponto_orvalho_c", "umidade_pct", "vento_kmh")) {
    if (!is.numeric(d[[nome]]) || any(!is.na(d[[nome]]) & !is.finite(d[[nome]]))) stop("Medida invalida")
  }
  invisible(d)
}
.global_amplitude <- function(x) {
  conhecidos <- x[!is.na(x)]
  if (length(conhecidos) < 2L) 0 else diff(range(conhecidos))
}

combinar_observacoes <- function(antigos, novos, conflitos = c("erro", "preservar")) {
  .global_validar(antigos); .global_validar(novos)
  conflitos <- match.arg(conflitos)
  dados <- dplyr::bind_rows(antigos, novos) |>
    dplyr::mutate(.ordem = dplyr::row_number())
  if (!nrow(dados)) return(.global_vazio())
  medidas <- c("temperatura_c", "ponto_orvalho_c", "vento_kmh")
  leituras <- dados |>
    dplyr::select(estacao_id, observado_em, .ordem, fonte, metar, dplyr::all_of(medidas)) |>
    tidyr::pivot_longer(dplyr::all_of(medidas), names_to = "campo", values_to = "valor_recebido")
  divergencias <- leituras |>
    dplyr::group_by(estacao_id, observado_em, campo) |>
    dplyr::summarise(amplitude = .global_amplitude(valor_recebido), .groups = "drop") |>
    dplyr::filter(amplitude > 1e-6)
  if (nrow(divergencias) && conflitos == "erro") stop(paste("Conflito ambiental:",
    divergencias$estacao_id[1], as.numeric(divergencias$observado_em[1]), divergencias$campo[1]))
  chaves_divergentes <- divergencias |>
    dplyr::distinct(estacao_id, observado_em)

  # Uma leitura divergente não impede a entrada dos outros horários e estações.
  seguros <- dados |>
    dplyr::anti_join(chaves_divergentes, by = c("estacao_id", "observado_em")) |>
    dplyr::select(-.ordem) |>
    dplyr::group_by(estacao_id, observado_em) |>
    dplyr::summarise(dplyr::across(dplyr::everything(),
      ~ dplyr::first(.x[!is.na(.x)], default = .x[NA_integer_][1])), .groups = "drop")
  preservados <- dados |>
    dplyr::semi_join(chaves_divergentes, by = c("estacao_id", "observado_em")) |>
    dplyr::group_by(estacao_id, observado_em) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup() |>
    dplyr::select(-.ordem)
  resultado <- dplyr::bind_rows(seguros, preservados) |>
    dplyr::mutate(umidade_pct = dplyr::if_else(
      is.na(umidade_pct) & !is.na(temperatura_c) & !is.na(ponto_orvalho_c),
      calcular_umidade_relativa(temperatura_c, ponto_orvalho_c),
      umidade_pct)) |>
    dplyr::arrange(observado_em, estacao_id) |>
    dplyr::select(dplyr::all_of(names(.global_vazio()))) |>
    as.data.frame()
  if (nrow(divergencias)) {
    referencias <- leituras |>
      dplyr::group_by(estacao_id, observado_em, campo) |>
      dplyr::slice_head(n = 1) |>
      dplyr::ungroup() |>
      dplyr::rename(valor_preservado = valor_recebido, fonte_preservada = fonte, metar_preservado = metar, .primeira = .ordem)
    attr(resultado, "conflitos") <- leituras |>
      dplyr::inner_join(divergencias, by = c("estacao_id", "observado_em", "campo")) |>
      dplyr::left_join(referencias, by = c("estacao_id", "observado_em", "campo")) |>
      dplyr::filter(.ordem != .primeira, !is.na(valor_recebido)) |>
      dplyr::select(estacao_id, observado_em, campo, valor_preservado, valor_recebido,
        fonte_preservada, fonte_recebida = fonte, metar_preservado, metar_recebido = metar) |>
      dplyr::distinct() |>
      dplyr::arrange(estacao_id, observado_em, campo, valor_recebido, metar_recebido) |>
      as.data.frame()
  }
  resultado
}
agregar_horas_globais <- function(dados) {
  if (!nrow(dados)) return(dados)
  dados |>
    dplyr::mutate(instante = lubridate::with_tz(lubridate::floor_date(observado_em, "hour"), "America/Sao_Paulo")) |>
    dplyr::arrange(observado_em, estacao_id) |>
    dplyr::group_by(estacao_id, instante) |>
    dplyr::slice_tail(n = 1) |>
    dplyr::ungroup() |>
    dplyr::mutate(datahora = format(instante, "%d/%m/%Y %H:%M")) |>
    dplyr::arrange(instante, estacao_id) |>
    as.data.frame()
}
normalizar_iem <- function(arquivo) {
  x <- readr::read_csv(arquivo, col_types = readr::cols(.default = readr::col_character()),
    na = c("", "M", "NA"), name_repair = "minimal", show_col_types = FALSE, progress = FALSE)
  if (!nrow(x) || anyDuplicated(names(x)) || !all(c("station", "valid") %in% names(x))) stop("Resposta IEM vazia ou esquema invalido")
  campo <- function(nome, numero = TRUE) {
    valor <- if (nome %in% names(x)) x[[nome]] else rep(NA, nrow(x))
    if (numero) .global_num(valor) else as.character(valor)
  }
  if (any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}(:[0-9]{2})?$", x$valid))) stop("Data IEM invalida")
  .global_normalizar(x$station, as.POSIXct(x$valid, tz = "UTC"),
    (campo("tmpf") - 32) * 5/9, (campo("dwpf") - 32) * 5/9,
    campo("sknt"), "IEM ASOS/METAR", campo("metar", FALSE))
}
.global_estado <- function(dados = .global_vazio(), origem = "sem dados", erro = NULL) {
  ausente <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
  list(dados = dados, origem = origem, coletado_em = ausente, tentativa_em = ausente,
       historico_em = ausente, erro = erro)
}
.global_restringir_escopo <- function(estado) {
  # Caches anteriores podem ter estações fora do cadastro atual. Os brutos não mudam.
  ids <- estacoes_globais()$estacao_id
  estado$dados <- estado$dados |>
    dplyr::filter(.data$estacao_id %in% ids) |>
    as.data.frame()
  for (nome in c("historico_por_estacao", "conflitos_observacoes")) {
    registros <- attr(estado, nome)
    if (!is.null(registros)) attr(estado, nome) <- registros |>
      dplyr::filter(.data$estacao_id %in% ids) |>
      as.data.frame()
  }
  estado
}
carregar_global <- function(raiz) {
  cache <- file.path(raiz, "cache", "historico.rds")
  erro <- NULL
  if (file.exists(cache)) {
    estado <- tryCatch(suppressWarnings({
      e <- readRDS(cache)
      if (!is.list(e) || !identical(names(e), names(.global_estado()))) stop("Estado de cache invalido")
      e <- .global_restringir_escopo(e)
      .global_validar(e$dados)
      for (nome in c("coletado_em", "tentativa_em", "historico_em")) {
        if (!inherits(e[[nome]], "POSIXct") || length(e[[nome]]) != 1L) stop("Data de cache invalida")
      }
      e
    }), error = function(e) { erro <<- paste("Cache rejeitado:", conditionMessage(e)); NULL })
    if (!is.null(estado)) return(.global_descartar_conflitos(estado))
  }
  arquivo <- file.path(raiz, "dados", "entrada", "observacoes_iniciais.csv")
  if (!file.exists(arquivo)) return(.global_estado(erro = erro))
  tryCatch({
    d <- readr::read_csv(arquivo, col_types = readr::cols(.default = readr::col_character()),
      na = c("", "NA"), name_repair = "minimal", show_col_types = FALSE, progress = FALSE)
    for (nome in c("observado_em", "instante")) {
      if (!nome %in% names(d) || any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$", d[[nome]]))) stop("Timestamp inicial requer ISO UTC Z")
      d[[nome]] <- as.POSIXct(d[[nome]], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      if (nome == "instante") attr(d[[nome]], "tzone") <- "America/Sao_Paulo"
    }
    d <- d |>
      dplyr::filter(.data$estacao_id %in% estacoes_globais()$estacao_id) |>
      dplyr::mutate(dplyr::across(dplyr::all_of(c("temperatura_c", "ponto_orvalho_c", "umidade_pct", "vento_kmh")), .global_num)) |>
      as.data.frame()
    d <- combinar_observacoes(.global_vazio(), d)
    .global_estado(d, "snapshot inicial", erro)
  }, error = function(e) .global_estado(erro = paste(c(erro, paste("Entrada rejeitada:", conditionMessage(e))), collapse = "; ")))
}
# Transporte isolado para testes locais; a producao usa somente libcurl do R.
.global_baixar <- function(url, arquivo, timeout) {
  op <- options(timeout = timeout, HTTPUserAgent = "AV2-meteorologia-academica/1.0")
  on.exit(options(op), add = TRUE)
  resultado <- utils::download.file(url, arquivo, method = "libcurl", mode = "wb", quiet = TRUE)
  if (resultado != 0L || !file.exists(arquivo) || file.info(arquivo)$size == 0) stop("Download vazio ou incompleto")
  invisible(arquivo)
}
.global_salvar <- function(estado, arquivo) {
  temporario <- tempfile("historico-", tmpdir = dirname(arquivo))
  on.exit(unlink(temporario), add = TRUE)
  saveRDS(estado, temporario)
  if (!file.rename(temporario, arquivo)) stop("Nao foi possivel substituir cache atomicamente; cache anterior preservado")
  invisible(estado)
}
.global_adquirir <- function(raiz, url, provedor, normalizar, timeout) {
  pasta <- file.path(raiz, "dados", "coletas")
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  arquivo <- tempfile(paste0(provedor, "-", format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC"), "-"),
    tmpdir = pasta, fileext = if (provedor == "NOAA") ".json" else ".csv")
  inicio <- Sys.time()
  erro <- NULL
  dados <- tryCatch({
    .global_baixar(url, arquivo, timeout)
    normalizar(arquivo)
  }, error = function(e) { erro <<- conditionMessage(e); NULL })
  saveRDS(list(url = url, provedor = provedor, tentativa_em = inicio, concluido_em = Sys.time(),
               arquivo = basename(arquivo), erro = erro), paste0(arquivo, ".metadados.rds"))
  if (!is.null(erro)) stop(erro)
  if (!nrow(dados)) stop("Resposta sem observacoes das estacoes solicitadas")
  attr(dados, "arquivo_origem") <- arquivo
  dados
}
.global_inicio_historico <- function(estado) {
  inicio_projeto <- as.POSIXct("2026-10-14 22:00:00", tz = "UTC")
  cobertura <- attr(estado, "historico_coberto_ate")
  if (is.null(cobertura)) cobertura <- estado$historico_em
  if (length(cobertura) != 1L || is.na(cobertura)) return(inicio_projeto)
  por_estacao <- attr(estado, "historico_por_estacao")
  # Sem marcador histórico, a estação continua pendente desde o início do projeto.
  if (is.null(por_estacao) || !all(estacoes_globais()$estacao_id %in%
      por_estacao$estacao_id[!is.na(por_estacao$observado_ate)])) return(inicio_projeto)
  if (!is.null(por_estacao) && nrow(por_estacao)) {
    cobertura <- min(cobertura, por_estacao$observado_ate)
  }
  # A sobreposição recupera boletins tardios sem saltar os dias em que o app ficou desligado.
  max(inicio_projeto, cobertura - 86400)
}

.global_descartar_conflitos <- function(estado) {
  conflitos <- attr(estado, "conflitos_observacoes")
  if (is.null(conflitos) || !nrow(conflitos)) return(estado)
  # A chave inteira fica fora da análise; nenhuma das versões é escolhida como correta.
  excluidas <- dplyr::distinct(conflitos, estacao_id, observado_em)
  estado$dados <- estado$dados |>
    tibble::as_tibble() |>
    dplyr::anti_join(excluidas, by = c("estacao_id", "observado_em")) |>
    as.data.frame()
  if (length(estado$erro)) {
    # Migra apenas o aviso antigo conhecido, sem esconder falhas de atualização reais.
    erro <- stringr::str_remove_all(estado$erro,
      "(^|; )Conflito ambiental: [0-9]+ observações divergentes preservadas para revisão; demais boletins integrados[.]") |>
      stringr::str_remove("^;\\s*") |>
      stringr::str_trim()
    estado["erro"] <- list(if (nzchar(erro)) erro else NULL)
  }
  estado
}

.global_integrar <- function(estado, novos) {
  uniao <- combinar_observacoes(estado$dados, novos, conflitos = "preservar")
  divergencias <- attr(uniao, "conflitos")
  attr(uniao, "conflitos") <- NULL
  estado$dados <- uniao
  if (!is.null(divergencias) && nrow(divergencias)) {
    arquivo <- attr(novos, "arquivo_origem")
    divergencias$arquivo_recebido <- if (is.null(arquivo)) "" else basename(arquivo)
    attr(estado, "conflitos_observacoes") <- dplyr::bind_rows(attr(estado, "conflitos_observacoes"), divergencias) |>
      dplyr::distinct(estacao_id, observado_em, campo, valor_preservado, valor_recebido,
        metar_preservado, metar_recebido, .keep_all = TRUE) |>
      as.data.frame()
  }
  .global_descartar_conflitos(estado)
}

atualizar_global <- function(raiz, forcar = FALSE, recuperar_historico = FALSE) {
  estado <- carregar_global(raiz)
  recente <- function(t, limite) length(t) == 1L && !is.na(t) && as.numeric(difftime(Sys.time(), t, units = "secs")) < limite
  if (!forcar && !recuperar_historico && recente(estado$tentativa_em, 300)) return(estado)
  pasta <- file.path(raiz, "cache")
  if (!dir.exists(pasta) && !dir.create(pasta, recursive = TRUE, showWarnings = FALSE)) {
    estado$erro <- "Diretorio de cache indisponivel"; return(estado)
  }
  trava <- file.path(pasta, "coleta.lock")
  if (dir.exists(trava) && as.numeric(difftime(Sys.time(), file.info(trava)$mtime, units = "secs")) > 180) unlink(trava, recursive = TRUE)
  if (!dir.create(trava, showWarnings = FALSE)) return(estado)
  on.exit(unlink(trava, recursive = TRUE), add = TRUE)
  estado <- carregar_global(raiz)
  if (!forcar && !recuperar_historico && recente(estado$tentativa_em, 300)) return(estado)
  agora <- as.POSIXct(as.numeric(Sys.time()), origin = "1970-01-01", tz = "UTC")
  estado$tentativa_em <- agora
  erros <- character(); sucesso <- FALSE
  ids <- paste(estacoes_globais()$estacao_id, collapse = ",")
  url <- paste0("https://aviationweather.gov/api/data/metar?ids=", ids, "&format=json")
  tryCatch({
    novos <- .global_adquirir(raiz, url, "NOAA", normalizar_noaa, 15)
    estado <- .global_integrar(estado, novos)
    sucesso <- TRUE
  }, error = function(e) erros <<- c(erros, paste("NOAA:", conditionMessage(e))))
  tentativa_historico <- attr(estado, "historico_tentativa_em")
  if (recuperar_historico || (!recente(estado$historico_em, 3600) && !recente(tentativa_historico, 3600))) {
    attr(estado, "historico_tentativa_em") <- agora
    inicio <- .global_inicio_historico(estado)
    fmt <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    parametros <- c(station = ids, data = "tmpf,dwpf,relh,sknt,metar", sts = fmt(inicio), ets = fmt(agora),
                    tz = "UTC", format = "onlycomma", report_type = "3,4", latlon = "yes")
    query <- paste(paste(names(parametros), purrr::map_chr(parametros, utils::URLencode, reserved = TRUE), sep = "="), collapse = "&")
    url <- paste0("https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?", query)
    tryCatch({
      novos <- .global_adquirir(raiz, url, "IEM", normalizar_iem, 60)
      estado <- .global_integrar(estado, novos)
      estado$historico_em <- agora
      attr(estado, "historico_coberto_ate") <- agora
      attr(estado, "historico_por_estacao") <- dplyr::bind_rows(
        attr(estado, "historico_por_estacao"),
        novos |> dplyr::group_by(estacao_id) |>
          dplyr::summarise(observado_ate = max(observado_em), .groups = "drop")) |>
        dplyr::group_by(estacao_id) |>
        dplyr::summarise(observado_ate = max(observado_ate), .groups = "drop") |>
        as.data.frame()
      attr(estado, "historico_erro") <- NULL
      sucesso <- TRUE
    }, error = function(e) attr(estado, "historico_erro") <<- paste("IEM:", conditionMessage(e)))
  }
  erro_historico <- attr(estado, "historico_erro")
  if (length(erro_historico)) erros <- c(erros, erro_historico)
  pendencias <- attr(estado, "conflitos_observacoes")
  if (!is.null(pendencias) && nrow(pendencias)) {
    tryCatch(readr::write_csv(pendencias, file.path(pasta, "conflitos_observacoes.csv"), na = "NA"),
      error = function(e) erros <<- c(erros, paste("Registro de conflitos:", conditionMessage(e))))
  }
  if (sucesso) { estado$coletado_em <- agora; estado$origem <- "cache NOAA/IEM" }
  estado["erro"] <- list(if (length(erros)) paste(erros, collapse = "; ") else NULL)
  tryCatch(.global_salvar(estado, file.path(pasta, "historico.rds")),
    error = function(e) estado$erro <<- paste(c(estado$erro, conditionMessage(e)), collapse = "; "))
  estado
}
normalizar_noaa <- function(arquivo) {
  x <- jsonlite::fromJSON(arquivo, simplifyDataFrame = TRUE)
  if (!is.data.frame(x) || !nrow(x) || !all(c("icaoId", "obsTime") %in% names(x))) stop("Resposta NOAA vazia ou esquema invalido")
  campo <- function(nome, numero = TRUE) {
    valor <- if (nome %in% names(x)) x[[nome]] else rep(NA, nrow(x))
    if (numero) .global_num(valor) else as.character(valor)
  }
  .global_normalizar(as.character(x$icaoId), as.POSIXct(.global_num(x$obsTime), origin = "1970-01-01", tz = "UTC"),
    campo("temp"), campo("dewp"), campo("wspd"), "NOAA/AWC METAR", campo("rawOb", FALSE))
}
