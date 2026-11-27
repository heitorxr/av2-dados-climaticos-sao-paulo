pasta_modulo <- if (exists("raiz_global")) file.path(raiz_global, "R") else {
  arquivos_fonte <- purrr::compact(purrr::map(as.list(sys.frames()), "ofile", .default = NULL))
  dirname(normalizePath(tail(arquivos_fonte, 1)[[1]], winslash = "/"))
}
raiz_projeto <- dirname(dirname(pasta_modulo))
# Mantém os mesmos cálculos testados em módulos próprios, sem depender da versão SIMEPAR.
source(file.path(pasta_modulo, "02_estatistica.R"), local = TRUE, encoding = "UTF-8")
source(file.path(pasta_modulo, "03_graficos.R"), local = TRUE, encoding = "UTF-8")

rotulos_av2[["umidade_pct"]] <- "Umidade relativa derivada (%)"

preparar_analise_global <- function(dados, cidades, inicio, fim, comuns = TRUE, variavel = "temperatura_c") {
  # Compara instantes absolutos; mudar o fuso de exibição não muda o recorte.
  serie <- recortar_dados(dados, cidades, inicio, fim)
  comparaveis <- if (comuns) selecionar_horarios_comuns(serie, cidades) else {
    serie |>
      tibble::rownames_to_column(".linha_analise") |>
      tidyr::drop_na(dplyr::all_of(c("temperatura_c", "umidade_pct", "vento_kmh"))) |>
      tibble::column_to_rownames(".linha_analise") |>
      restaurar_linhas(serie)
  }
  grupos <- c(list("Conjunto selecionado" = comparaveis), separar_grupos(comparaveis, comparaveis$estacao))
  correlacoes <- purrr::imap_dfr(grupos, function(g, nome) {
    data.frame(Estação = nome, Pares = nrow(g), Spearman = correlacao_segura(g$temperatura_c, g$umidade_pct), check.names = FALSE)
  }) |> as.data.frame()
  list(serie = serie, comparaveis = comparaveis,
       resumo = preparar_comparacao(comparaveis, variavel),
       turnos = preparar_turnos_visuais(serie, cidades, variavel), correlacoes = correlacoes)
}

preparar_turnos_visuais <- function(dados, cidades, variavel) {
  turnos <- c("Madrugada", "Manhã", "Tarde", "Noite")
  grade <- tidyr::expand_grid(turno = turnos, estacao = cidades) |>
    dplyr::select(dplyr::all_of(c("estacao", "turno")))
  resumo <- resumir_turnos(dados, variavel)
  resumo <- dplyr::mutate(resumo, turno = as.character(.data$turno))
  # Usa as horas disponíveis da variável, não a interseção entre cidades.
  z <- dplyr::left_join(grade, resumo, by = c("estacao", "turno"), relationship = "many-to-many") |>
    dplyr::arrange(is.na(.data$n)) |>
    dplyr::mutate(n = tidyr::replace_na(.data$n, 0L),
      turno = factor(.data$turno, levels = turnos, ordered = TRUE),
      .x = as.numeric(.data$turno), .y = .data$media) |>
    as.data.frame()
  ordem <- order(match(z$estacao, cidades), z$.x)
  z <- as.data.frame(dplyr::slice(z, ordem))
  attr(z, "row.names") <- ordem
  z
}

preparar_serie_visual <- function(dados, variavel, diaria = TRUE) {
  if (!diaria) {
    return(dados |>
      dplyr::mutate(.x = as.numeric(.data$instante), .y = .data[[variavel]],
        n = as.integer(is.finite(.data$.y)), maximo = .data$.y, minimo = .data$.y) |>
      as.data.frame())
  }
  dias <- as.character(lubridate::as_date(dados$instante, tz = "America/Sao_Paulo"))
  grupos <- separar_grupos(dplyr::mutate(dados, .dia_analise = dias), paste(dados$estacao, dias, sep = "|"))
  linhas <- purrr::map(grupos, function(grupo) {
    x <- grupo[[variavel]]
    x <- x[is.finite(x)]
    data.frame(estacao = grupo$estacao[1], instante = as.POSIXct(paste(grupo$.dia_analise[1], "00:00:00"), tz = "America/Sao_Paulo"),
      n = length(x), .y = if (length(x)) mean(x) else NA_real_,
      minimo = if (length(x)) min(x) else NA_real_, maximo = if (length(x)) max(x) else NA_real_)
  })
  # Mantém o erro anterior para a série diária sem linhas.
  if (!length(linhas)) stop("argument 1 is not a vector")
  z <- dplyr::bind_rows(linhas) |>
    dplyr::mutate(.x = as.numeric(.data$instante)) |>
    as.data.frame()
  ordem <- order(z$instante, z$estacao)
  z <- as.data.frame(dplyr::slice(z, ordem))
  attr(z, "row.names") <- ordem
  z
}

# Células de 1 °C × 5 pontos percentuais; n conserva a amostra, sem jitter.
preparar_frequencias <- function(dados) {
  vazio <- data.frame(n = integer(), t_min = numeric(), t_max = numeric(),
    u_min = numeric(), u_max = numeric(), cidades = character(), .x = numeric(), .y = numeric())
  z <- dados |>
    dplyr::filter(is.finite(.data$temperatura_c), is.finite(.data$umidade_pct),
      .data$umidade_pct >= 0, .data$umidade_pct <= 100)
  if (!nrow(z)) return(vazio)
  z <- dplyr::mutate(z, t = floor(.data$temperatura_c), u = pmin(95, floor(.data$umidade_pct / 5) * 5))
  grupos <- separar_grupos(z, paste(z$t, z$u, sep = "|"))
  resultado <- purrr::map_dfr(grupos, function(g) data.frame(n = nrow(g),
    t_min = g$t[1], t_max = g$t[1] + 1, u_min = g$u[1], u_max = g$u[1] + 5,
    cidades = paste(sort(unique(g$estacao)), collapse = ", "), .x = g$t[1] + 0.5, .y = g$u[1] + 2.5)) |>
    as.data.frame()
  rownames(resultado) <- names(grupos)
  resultado
}

situacao_estacoes <- function(dados, cidades, agora = Sys.time()) {
  if (!length(cidades)) return(NULL)
  purrr::map_dfr(cidades, function(cidade) {
    z <- dados |>
      dplyr::filter(.data$estacao == cidade | is.na(.data$estacao)) |>
      dplyr::mutate(observado_em = replace(.data$observado_em, is.na(.data$estacao), NA))
    observado <- if (nrow(z)) max(z$observado_em) else as.POSIXct(NA, tz = "UTC")
    idade <- as.numeric(difftime(agora, observado, units = "mins"))
    status <- if (is.na(idade)) "Sem boletim" else if (idade < -5) "Horário futuro" else if (idade <= 120) "Recente" else "Boletim antigo"
    data.frame(estacao = cidade, observado_em = observado, atraso_min = idade, status = status)
  }) |> as.data.frame()
}
