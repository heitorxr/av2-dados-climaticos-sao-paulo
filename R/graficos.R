cores_av2 <- c("São Paulo" = "#1465C0", "Guarulhos" = "#C25708", "Campinas" = "#00835B", "São José dos Campos" = "#7950B3")
# Cada estação também tem um símbolo: a leitura não depende apenas da cor.
pontos_av2 <- setNames(c(16, 17, 15, 18), names(cores_av2))
simbolos_av2 <- setNames(c("●", "▲", "■", "◆"), names(cores_av2))
rotulos_av2 <- c(temperatura_c = "Temperatura (°C)", umidade_pct = "Umidade relativa (%)", vento_kmh = "Vento (km/h)")

limites_av2 <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(c(0, 1))
  limites <- range(x)
  margem <- max(diff(limites) * 0.08, 0.5)
  limites + c(-margem, margem)
}

preparar_comparacao <- function(dados, variavel) {
  resumir_estacoes(dados, variavel) |>
    dplyr::arrange(.data$mediana, .data$estacao) |>
    dplyr::mutate(.x = .data$mediana, .y = dplyr::row_number()) |>
    as.data.frame()
}

plotar_serie <- function(dados, cidades, variavel, diaria = FALSE, cidades_visiveis = cidades) {
  visual <- preparar_serie_visual(dados, variavel, diaria)
  # Completa somente o desenho. Dados originais, contagens e médias não mudam.
  # .x segue numérico (segundos UTC), como os callbacks de nearPoints.
  horarios <- if (nrow(visual)) {
    seq(min(visual$instante), max(visual$instante), by = if (diaria) "day" else "hour")
  } else visual$instante
  # Inclui leituras fora da hora cheia sem arredondar seu instante real.
  horarios <- sort(unique(c(horarios, visual$instante)))
  grade <- tidyr::expand_grid(estacao = cidades, instante = horarios) |>
    dplyr::left_join(visual, by = c("estacao", "instante")) |>
    dplyr::mutate(.x = as.numeric(.data$instante)) |>
    dplyr::arrange(.data$estacao, .data$.x)
  posicoes <- unique(round(seq(1, length(horarios), length.out = min(4, length(horarios)))))
  marcas <- as.numeric(horarios[posicoes])
  # Esconde somente as curvas; preserva a escala calculada com o recorte completo.
  visiveis <- dplyr::filter(grade, .data$estacao %in% cidades_visiveis)
  grafico <- ggplot2::ggplot(visiveis, ggplot2::aes(x = .x, y = .y,
      colour = .data$estacao, shape = .data$estacao, group = .data$estacao)) +
    ggplot2::geom_line(linewidth = 0.7, na.rm = TRUE)
  if (diaria) {
    grafico <- grafico + ggplot2::geom_point(size = 2.1, na.rm = TRUE)
  } else {
    # Liga somente os extremos reais de lacunas internas; não preenche a base.
    lacunas <- visiveis |>
      dplyr::group_by(.data$estacao) |>
      dplyr::arrange(.data$.x, .by_group = TRUE) |>
      dplyr::mutate(.posicao = dplyr::row_number()) |>
      dplyr::filter(is.finite(.data$.y)) |>
      dplyr::mutate(xend = dplyr::lead(.data$.x), yend = dplyr::lead(.data$.y),
        .fim = dplyr::lead(.data$.posicao)) |>
      dplyr::filter(.data$.fim > .data$.posicao + 1L) |>
      dplyr::ungroup()
    grafico <- grafico + ggplot2::geom_segment(data = lacunas,
      ggplot2::aes(xend = .data$xend, yend = .data$yend),
      linetype = "solid", alpha = 0.25, linewidth = 0.7, na.rm = TRUE)
  }
  grafico +
    ggplot2::scale_x_continuous(breaks = marcas,
      labels = format(as.POSIXct(marcas, origin = "1970-01-01", tz = "America/Sao_Paulo"), "%d/%m\n%H:%M")) +
    ggplot2::coord_cartesian(xlim = limites_av2(grade$.x), ylim = limites_av2(grade$.y), expand = FALSE) +
    ggplot2::labs(x = "Horário local · Brasília", y = rotulos_av2[[variavel]]) +
    escalas_cidades_av2() + tema_av2()
}

plotar_associacao <- function(dados) {
  z <- preparar_frequencias(dados)
  maior <- if (nrow(z)) max(z$n) else 1L
  chave <- unique(c(1L, round(sqrt(maior)), maior))
  ggplot2::ggplot(z, ggplot2::aes(x = .x, y = .y)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = .data$t_min, xmax = .data$t_max,
      ymin = .data$u_min, ymax = .data$u_max, fill = .data$n),
      colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_gradient(low = "#edf3fa", high = "#1465C0", transform = "log1p",
      limits = c(0, maior), breaks = chave,
      labels = function(x) as.expression(lapply(x, function(valor) bquote(italic(n) == .(valor)))),
      name = NULL, guide = ggplot2::guide_colourbar(barwidth = grid::unit(38, "mm"),
        barheight = grid::unit(3, "mm"))) +
    ggplot2::coord_cartesian(xlim = limites_av2(c(z$t_min, z$t_max)), ylim = c(0, 100), expand = FALSE) +
    ggplot2::labs(x = "Temperatura (°C)", y = "Umidade relativa (%)") +
    tema_av2() + ggplot2::theme(legend.position = "bottom", legend.text = ggplot2::element_text(size = 9))
}

plotar_comparacao <- function(resumo, variavel, dados, margem_visual = 0.025) {
  limites_x <- limites_av2(c(resumo$minimo, resumo$maximo))
  margem <- diff(limites_x) * margem_visual
  # A tolerância esconde apenas pontos próximos da faixa; não muda a análise.
  externos <- dados |>
    dplyr::transmute(estacao = .data$estacao, .x = .data[[variavel]]) |>
    dplyr::inner_join(dplyr::select(resumo, dplyr::all_of(c("estacao", "q1", "q3", ".y"))),
      by = "estacao") |>
    dplyr::filter(is.finite(.data$.x), .data$.x < .data$q1 - margem | .data$.x > .data$q3 + margem)
  ggplot2::ggplot(resumo, ggplot2::aes(x = .x, y = .y)) +
    # Espalha apenas no eixo categórico; o valor horizontal não muda.
    ggplot2::geom_point(data = externos, ggplot2::aes(colour = .data$estacao), alpha = 0.15,
      size = 1.4, position = ggplot2::position_jitter(width = 0, height = 0.12, seed = 42),
      na.rm = TRUE) +
    ggplot2::geom_segment(ggplot2::aes(x = .data$q1, xend = .data$q3, yend = .data$.y, colour = .data$estacao),
      linewidth = 2, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$estacao, shape = .data$estacao), size = 3, na.rm = TRUE) +
    ggplot2::scale_y_continuous(breaks = resumo$.y,
      labels = stringr::str_wrap(resumo$estacao, width = 16)) +
    ggplot2::coord_cartesian(xlim = limites_x,
      ylim = c(0.5, nrow(resumo) + 0.5), expand = FALSE) +
    ggplot2::labs(x = rotulos_av2[[variavel]], y = NULL) +
    escalas_cidades_av2() + tema_av2()
}

plotar_turnos <- function(resumo, variavel) {
  z <- resumo
  # NA permanece no geom_line: interrompe a linha, sem interpolar turnos ausentes.
  ggplot2::ggplot(z, ggplot2::aes(x = .x, y = .y,
      colour = .data$estacao, shape = .data$estacao, group = .data$estacao)) +
    ggplot2::geom_line(linewidth = 0.7, na.rm = TRUE) +
    ggplot2::geom_point(size = 2.5, na.rm = TRUE) +
    ggplot2::scale_x_continuous(breaks = 1:4,
      labels = c("Madr.\n00–05h", "Manhã\n06–11h", "Tarde\n12–17h", "Noite\n18–23h")) +
    ggplot2::coord_cartesian(xlim = c(0.7, 4.3), ylim = limites_av2(z$.y), expand = FALSE) +
    ggplot2::labs(x = "Turno · Brasília", y = rotulos_av2[[variavel]]) +
    escalas_cidades_av2() + tema_av2()
}

# A legenda das cidades já é compartilhada pelos cartões da interface.
escalas_cidades_av2 <- function() {
  list(ggplot2::scale_colour_manual(values = cores_av2, guide = "none"),
       ggplot2::scale_shape_manual(values = pontos_av2, guide = "none"))
}

tema_av2 <- function() {
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#edf0f3", linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = "#43556c", size = 9),
      axis.title = ggplot2::element_text(colour = "#182b43"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(6, 8, 6, 6))
}
