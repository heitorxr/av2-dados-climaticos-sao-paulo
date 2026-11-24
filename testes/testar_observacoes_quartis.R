arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
source(file.path(raiz, "R", "analise.R"), encoding = "UTF-8")
options(device = function(...) grDevices::pdf(file = NULL))
# Fixtures com empates nos quartis, repetição nas caudas, zero e não finitos.
z <- data.frame(estacao = c(rep("São Paulo", 9), rep("Guarulhos", 7), rep("Campinas", 4)),
  temperatura_c = c(0, 1, 1, 2, 3, 3, 4, NA, Inf, 0, 0, 1, 2, 3, 4, 4, 5, 5, 5, 5))
z$vento_kmh <- z$temperatura_c
z$umidade_pct <- z$temperatura_c * 10
original <- z
if (!"margem_visual" %in% names(formals(plotar_comparacao))) {
  stop("RED: falta margem visual entre os quartis e os pontos externos.")
}
for (variavel in c("temperatura_c", "umidade_pct", "vento_kmh")) {
  resumo <- preparar_comparacao(z, variavel)
  p <- plotar_comparacao(resumo, variavel, z, margem_visual = 0)
  stopifnot(inherits(p$layers[[1]]$geom, "GeomPoint"),
    identical(p$layers[[1]]$aes_params$alpha, 0.15),
    inherits(p$layers[[2]]$geom, "GeomSegment"),
    inherits(p$layers[[3]]$geom, "GeomPoint"))
  pontos <- p$layers[[1]]$data
  stopifnot(nrow(pontos) == 6L,
    !any(pontos$estacao == "Campinas"),
    all(is.finite(pontos$.x)),
    all(pontos$.x < pontos$q1 | pontos$.x > pontos$q3),
    sum(pontos$estacao == "Guarulhos" & pontos$.x == 0) == 2L,
    identical(z, original))
  construido <- ggplot2::ggplot_build(p)$data
  stopifnot(identical(construido[[1]]$colour, unname(cores_av2[pontos$estacao])))
  stopifnot(identical(construido[[1]]$x, pontos$.x),
    all(abs(construido[[1]]$y - pontos$.y) <= 0.12),
    identical(construido[[2]]$x, resumo$q1),
    identical(construido[[2]]$xend, resumo$q3),
    identical(construido[[3]]$x, resumo$mediana),
    identical(ggplot2::ggplot_build(p)$data[[1]]$y, construido[[1]]$y))
  constante <- z[z$estacao == "Campinas", ]
  sem_caudas <- plotar_comparacao(preparar_comparacao(constante, variavel), variavel, constante)
  stopifnot(nrow(sem_caudas$layers[[1]]$data) == 0L)
  for (largura in c(390, 1100)) {
    caminho <- tempfile(fileext = ".png")
    grDevices::png(caminho, width = largura, height = 360)
    print(p)
    grDevices::dev.off()
    stopifnot(file.info(caminho)$size > 0)
    unlink(caminho)
  }
}
# Uma leitura pouco além de Q3 fica oculta só no desenho, sem deslocar x.
proximos <- data.frame(estacao = "São Paulo", temperatura_c = c(0, 1, 2, 3, 4, 4.01, 5))
for (variavel in c("temperatura_c", "umidade_pct", "vento_kmh")) {
  proximos[[variavel]] <- proximos$temperatura_c
  resumo <- preparar_comparacao(proximos, variavel)
  antes <- proximos
  p <- plotar_comparacao(resumo, variavel, proximos)
  margem <- diff(limites_av2(c(resumo$minimo, resumo$maximo))) * 0.025
  pontos <- p$layers[[1]]$data
  esperado <- proximos[[variavel]]
  esperado <- esperado[esperado < resumo$q1 - margem | esperado > resumo$q3 + margem]
  stopifnot(nrow(pontos) > 0L, length(esperado) < 4L,
    identical(pontos$.x, esperado), identical(proximos, antes),
    identical(p$data, resumo),
    all(pontos$.x < pontos$q1 - margem | pontos$.x > pontos$q3 + margem),
    identical(ggplot2::ggplot_build(p)$data[[1]]$x, pontos$.x))
}
cat("Quartis: margem visual, cores canônicas, opacidade, valores exatos e estatísticas preservadas.\n")
