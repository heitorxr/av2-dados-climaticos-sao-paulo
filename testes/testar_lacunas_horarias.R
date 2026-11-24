arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
source(file.path(raiz, "R", "analise.R"), encoding = "UTF-8")
options(device = function(...) grDevices::pdf(file = NULL))
# Fixtures exclusivas: uma hora explicitamente NA e outras horas sem registros.
inicio <- as.POSIXct("2026-11-20 00:00:00", tz = "UTC")
dados <- data.frame(estacao = c(rep("São Paulo", 6), rep("Campinas", 4)),
  instante = inicio + c(0, 1, 2, 3, 5, 6, 0, 1, 7, 10) * 3600,
  temperatura_c = c(20, NA, 22, 23, 25, 26, 28, 27, NA, 24),
  vento_kmh = c(0, 1, 2, 3, 5, 6, 0, 1, 7, 10))
original <- dados
cidades <- unique(dados$estacao)
p <- plotar_serie(dados, cidades, "temperatura_c", diaria = FALSE)
if (any(vapply(p$layers, function(camada) inherits(camada$geom, "GeomPoint"), logical(1)))) {
  stop("RED: a série horária ainda tem marcadores ponto a ponto.")
}
indices <- which(vapply(p$layers, function(camada) inherits(camada$geom, "GeomSegment"), logical(1)))
if (length(indices) != 1L) stop("RED: faltam segmentos específicos para as lacunas.")
ponte <- p$layers[[indices]]
stopifnot(identical(ponte$aes_params$linetype, "solid"),
          identical(ponte$aes_params$alpha, 0.25),
          all(c("estacao", ".x", ".y", "xend", "yend") %in% names(ponte$data)))
construido <- ggplot2::ggplot_build(p)$data
stopifnot(all(is.na(construido[[1]]$alpha) | construido[[1]]$alpha == 1),
          all(construido[[indices]]$alpha == 0.25))
real <- ponte$data |>
  dplyr::select(dplyr::all_of(c("estacao", ".x", ".y", "xend", "yend"))) |>
  dplyr::arrange(.data$estacao, .data$.x) |>
  as.data.frame()
esperado <- data.frame(estacao = c("Campinas", "São Paulo", "São Paulo"),
  .x = as.numeric(inicio) + c(1, 0, 3) * 3600, .y = c(27, 20, 23),
  xend = as.numeric(inicio) + c(10, 2, 5) * 3600, yend = c(24, 22, 25))
rownames(real) <- NULL
stopifnot(identical(real, esperado), identical(dados, original))
# Não há preenchimento de medições e nem extrapolação antes/depois das leituras.
stopifnot(sum(is.finite(p$data$.y)) == sum(is.finite(dados$temperatura_c)),
          all(real$.x >= as.numeric(min(dados$instante))),
          all(real$xend <= as.numeric(max(dados$instante))),
          all(is.na(p$data$.y[p$data$estacao == "São Paulo" & p$data$.x == as.numeric(inicio) + 3600])))
# O desenho também remove as ligações da cidade desligada.
uma <- plotar_serie(dados, cidades, "temperatura_c", FALSE, cidades_visiveis = "Campinas")
stopifnot(identical(unique(uma$layers[[indices]]$data$estacao), "Campinas"),
          identical(p$coordinates$limits, uma$coordinates$limits))
# O resumo diário conserva seus marcadores e interrupções; vento zero é válido.
diario <- plotar_serie(dados, cidades, "temperatura_c", TRUE)
stopifnot(any(vapply(diario$layers, function(camada) inherits(camada$geom, "GeomPoint"), logical(1))))
vento <- plotar_serie(dados, cidades, "vento_kmh", FALSE)
stopifnot(any(vento$data$.y == 0, na.rm = TRUE),
          !any(vento$layers[[indices]]$data$.x == as.numeric(inicio)))
for (largura in c(390, 1100)) {
  caminho <- tempfile(fileext = ".png")
  grDevices::png(caminho, width = largura, height = 360)
  print(p)
  grDevices::dev.off()
  stopifnot(file.info(caminho)$size > 0)
  unlink(caminho)
}
cat("Horária: sem marcadores; lacunas com 25% de opacidade, sem imputação, extrapolação ou mudança dos dados.\n")
