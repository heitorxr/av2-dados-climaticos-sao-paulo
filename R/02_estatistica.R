# Os filtros retornam novas tabelas; a coleta original não é modificada.
recortar_dados <- function(dados, cidades, inicio, fim) {
  manter <- dados$estacao %in% cidades & dados$instante >= inicio & dados$instante <= fim
  # Índices desconhecidos mantêm as linhas NA do contrato anterior.
  if (anyNA(manter)) return(vctrs::vec_slice(dados, which(manter | is.na(manter)) |>
    purrr::map_int(function(i) if (is.na(manter[i])) NA_integer_ else i)))
  dados |>
    tibble::rownames_to_column(".linha_analise") |>
    dplyr::filter(.data$estacao %in% cidades, .data$instante >= inicio, .data$instante <= fim) |>
    tibble::column_to_rownames(".linha_analise") |>
    restaurar_linhas(dados)
}

# Preserva também o tipo dos identificadores de linha da entrada.
restaurar_linhas <- function(resultado, dados) {
  attr(resultado, "row.names") <- attr(dados, "row.names")[match(rownames(resultado), rownames(dados))]
  resultado
}

# Conserva a ordem dos grupos, inclusive os níveis de fatores.
separar_grupos <- function(dados, chaves) {
  grupos <- if (is.factor(chaves)) chaves else factor(chaves)
  partes <- dados |>
    dplyr::mutate(.grupo_analise = grupos) |>
    dplyr::filter(!is.na(.data$.grupo_analise)) |>
    dplyr::group_by(.data$.grupo_analise, .drop = FALSE) |>
    dplyr::group_split(.keep = FALSE)
  stats::setNames(partes, levels(grupos))
}

selecionar_horarios_comuns <- function(dados, cidades) {
  variaveis <- c("temperatura_c", "umidade_pct", "vento_kmh")
  completos <- dados |>
    tibble::rownames_to_column(".linha_analise") |>
    tidyr::drop_na(dplyr::all_of(variaveis)) |>
    dplyr::filter(.data$estacao %in% cidades) |>
    tibble::column_to_rownames(".linha_analise") |>
    restaurar_linhas(dados)
  if (!length(cidades) || !nrow(completos)) return(as.data.frame(dplyr::slice_head(completos, n = 0L)))
  horarios <- completos |>
    dplyr::count(.data$datahora) |>
    dplyr::filter(!is.na(.data$datahora), .data$n == length(cidades)) |>
    dplyr::pull(.data$datahora)
  completos |>
    tibble::rownames_to_column(".linha_analise") |>
    dplyr::filter(.data$datahora %in% horarios) |>
    tibble::column_to_rownames(".linha_analise") |>
    restaurar_linhas(dados)
}

montar_grade <- function(dados, cidades, variavel) {
  if (!nrow(dados)) return(data.frame(estacao = character(), instante = as.POSIXct(character()), valor = numeric()))
  grade <- tidyr::expand_grid(instante = seq(min(dados$instante), max(dados$instante), by = "hour"), estacao = cidades) |>
    dplyr::select(dplyr::all_of(c("estacao", "instante")))
  valores <- dados |>
    dplyr::select(dplyr::all_of(c("estacao", "instante")), valor = dplyr::all_of(variavel))
  # Horas sem medida continuam NA.
  resultado <- dplyr::left_join(grade, valores, by = c("estacao", "instante"), relationship = "many-to-many")
  resultado |>
    dplyr::slice(order(resultado$estacao, resultado$instante)) |>
    as.data.frame()
}

correlacao_segura <- function(x, y) {
  validos <- is.finite(x) & is.finite(y)
  x <- x[validos]
  y <- y[validos]
  if (length(x) < 3L || length(unique(x)) < 2L || length(unique(y)) < 2L) return(NA_real_)
  cor(x, y, method = "spearman")
}

resumir_estacoes <- function(dados, variavel) {
  vazio <- data.frame(estacao = character(), n = integer(), minimo = numeric(), q1 = numeric(), mediana = numeric(), media = numeric(), q3 = numeric(), maximo = numeric())
  if (!nrow(dados)) return(vazio)
  linhas <- purrr::map(separar_grupos(dados, dados$estacao), function(grupo) {
    x <- grupo[[variavel]][is.finite(grupo[[variavel]])]
    if (!length(x)) return(NULL)
    q <- quantile(x, c(0.25, 0.5, 0.75), names = FALSE, type = 7)
    data.frame(estacao = grupo$estacao[[1]], n = length(x), minimo = min(x), q1 = q[[1]], mediana = q[[2]], media = mean(x), q3 = q[[3]], maximo = max(x))
  })
  linhas <- purrr::compact(linhas)
  if (!length(linhas)) return(vazio)
  as.data.frame(dplyr::bind_rows(linhas))
}

resumir_turnos <- function(dados, variavel) {
  if (!nrow(dados)) return(data.frame(estacao = character(), turno = character(), n = integer(), media = numeric()))
  # Turno é uma categoria derivada da hora local, não uma medida da estação.
  turnos <- c("Madrugada", "Manhã", "Tarde", "Noite")
  dados <- dados |>
    dplyr::mutate(turno = turnos[lubridate::hour(lubridate::with_tz(.data$instante, "America/Sao_Paulo")) %/% 6L + 1L])
  grupos <- separar_grupos(dados, interaction(dados$estacao, dados$turno, drop = TRUE))
  resultado <- purrr::map_dfr(grupos, function(grupo) {
    x <- grupo[[variavel]][is.finite(grupo[[variavel]])]
    data.frame(estacao = grupo$estacao[[1]], turno = grupo$turno[[1]], n = length(x), media = if (length(x)) mean(x) else NA_real_)
  }) |>
    dplyr::mutate(turno = factor(.data$turno, levels = turnos, ordered = TRUE)) |>
    as.data.frame()
  ordem <- order(resultado$estacao, resultado$turno)
  resultado <- as.data.frame(dplyr::slice(resultado, ordem))
  attr(resultado, "row.names") <- ordem
  resultado
}
