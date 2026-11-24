script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
source(file.path(raiz, "R", "analise.R"), encoding = "UTF-8")
t <- as.POSIXct("2026-11-16 00:00:00", tz = "America/Sao_Paulo") + c(0, 7200, 172800)
z <- data.frame(estacao = rep(c("São Paulo", "Campinas"), each = 3), instante = rep(t, 2),
  temperatura_c = c(20, 20, 25, 23, 24, 25), umidade_pct = c(100, 100, 75, 70, 65, 60),
  vento_kmh = c(0, 2, 4, 0, 3, 5))
original <- z
cidades <- unique(z$estacao)
s <- plotar_serie(z, cidades, "vento_kmh", diaria = FALSE)
stopifnot(inherits(s, "ggplot"))
stopifnot(all(c(".x", ".y", "instante", "estacao") %in% names(s$data)),
  is.numeric(s$data$.x), any(is.na(s$data$.y)), any(s$data$.y == 0, na.rm = TRUE))
stopifnot(all(as.numeric(t) %in% s$data$.x))
# A hora 01h continua sem medição; só os extremos reais recebem ligação transparente.
stopifnot(all(is.na(s$data$.y[s$data$.x == as.numeric(t[1]) + 3600])))
d <- plotar_serie(z, cidades, "vento_kmh", diaria = TRUE)
stopifnot(inherits(d, "ggplot"), sum(d$data$n, na.rm = TRUE) == nrow(z),
  all(is.na(d$data$.y[format(d$data$instante, "%d", tz = "America/Sao_Paulo") == "17"])))
for (cidade in cidades) {
  esperado <- preparar_serie_visual(z, "vento_kmh", TRUE)
  esperado <- esperado[esperado$estacao == cidade, ]
  real <- d$data[d$data$estacao == cidade & !is.na(d$data$.y), ]
  stopifnot(identical(real$.x, esperado$.x), identical(real$.y, esperado$.y))
}
r <- preparar_comparacao(z, "vento_kmh")
c <- plotar_comparacao(r, "vento_kmh", z)
stopifnot(inherits(c, "ggplot"), identical(c$data$.x, r$.x), identical(c$data$.y, r$.y))
b <- ggplot2::ggplot_build(c)$data
stopifnot(inherits(c$layers[[1]]$geom, "GeomPoint"),
  identical(b[[2]]$x, r$q1), identical(b[[2]]$xend, r$q3), identical(b[[3]]$x, r$mediana))
f <- plotar_associacao(z)
stopifnot(inherits(f, "ggplot"), sum(f$data$n) == nrow(z),
  all(f$data$t_max - f$data$t_min == 1), all(f$data$u_max - f$data$u_min == 5),
  identical(z, original))
# Não há rótulos numéricos nem modo de pontos; hover continua disponível.
stopifnot(!any(vapply(f$layers, function(l) inherits(l$geom, "GeomText") ||
  inherits(l$geom, "GeomPoint"), logical(1))))
# Escalas mantêm cidades/cores/símbolos; desenho real em largura mínima e desktop.
for (p in list(s, d, c, f)) {
  for (largura in c(320, 390, 1100)) {
    arquivo <- tempfile(fileext = ".png")
    png(arquivo, width = largura, height = 360)
    print(p)
    dev.off()
    stopifnot(file.info(arquivo)$size > 0)
    unlink(arquivo)
  }
}
# renderPlot deve receber o próprio ggplot, não o retorno de print().
shiny::testServer(function(input, output, session) {
  output$g <- shiny::renderPlot(s)
}, {
  mapa <- output$g$coordmap
  stopifnot(length(mapa$panels) == 1L,
    identical(mapa$panels[[1]]$mapping$x, ".x"),
    identical(mapa$panels[[1]]$mapping$y, ".y"),
    mapa$panels[[1]]$domain$left < min(as.numeric(t)),
    mapa$panels[[1]]$domain$right > max(as.numeric(t)))
  alvo <- s$data[which(is.finite(s$data$.y))[1], ]
  painel <- mapa$panels[[1]]
  # Evento nas coordenadas originais com o mapa real do renderPlot.
  pixel <- list(
    x = painel$range$left + (alvo$.x - painel$domain$left) /
      (painel$domain$right - painel$domain$left) * (painel$range$right - painel$range$left),
    y = painel$range$bottom + (alvo$.y - painel$domain$bottom) /
      (painel$domain$top - painel$domain$bottom) * (painel$range$top - painel$range$bottom))
  evento <- list(x = alvo$.x, y = alvo$.y, mapping = painel$mapping,
    domain = painel$domain, range = painel$range, log = painel$log,
    coords_img = pixel, img_css_ratio = list(x = 1, y = 1))
  ponto <- shiny::nearPoints(s$data, evento, xvar = ".x", yvar = ".y", maxpoints = 1)
  stopifnot(nrow(ponto) == 1L, ponto$.x == alvo$.x, ponto$.y == alvo$.y)
})
cat("ggplot: séries com lacunas, estatísticas, frequências sem jitter e coordmap/nearPoints preservados.\n")
