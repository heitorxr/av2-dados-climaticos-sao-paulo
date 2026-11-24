script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
source(file.path(raiz, "R", "analise.R"), encoding = "UTF-8")
# Fixture somente em memória: quatro turnos reais e lacunas em uma cidade.
horas <- as.POSIXct(paste("2026-11-16", c("01:00:00", "07:00:00", "13:00:00", "19:00:00", "07:00:00", "13:00:00")), tz = "America/Sao_Paulo")
dados <- data.frame(estacao = c(rep("São Paulo", 4), rep("Campinas", 2)), instante = horas,
  temperatura_c = c(20, 22, 25, 18, 24, 26), umidade_pct = rep(70, 6), vento_kmh = c(0, 2, 3, 4, 5, 6))
resumo <- preparar_turnos_visuais(dados, c("São Paulo", "Campinas"), "temperatura_c")
# Testa o objeto retornado ao renderPlot e as coordenadas após as escalas.
p <- plotar_turnos(resumo, "temperatura_c")
stopifnot(inherits(p, "ggplot"))
geometrias <- vapply(p$layers, function(camada) class(camada$geom)[1], character(1))
stopifnot("GeomLine" %in% geometrias, "GeomPoint" %in% geometrias,
  !any(geometrias %in% c("GeomRect", "GeomTile")))
z <- p$data
stopifnot(identical(levels(z$turno), c("Madrugada", "Manhã", "Tarde", "Noite")), nrow(z) == 8L,
  is.numeric(z$.y), length(z$.y) == nrow(z), identical(z$.y, z$media))
linha <- ggplot2::ggplot_build(p)$data[[which(geometrias == "GeomLine")]]
stopifnot(length(unique(linha$group)) == 2L)
for (g in split(linha, linha$group)) stopifnot(identical(g$x, as.numeric(1:4)))
stopifnot(any(vapply(split(linha$y, linha$group), function(y) identical(y, c(20, 22, 25, 18)), logical(1))),
  any(vapply(split(linha$y, linha$group), function(y) identical(y, c(NA_real_, 24, 26, NA_real_)), logical(1))))
arquivo <- tempfile(fileext = ".png")
png(arquivo, width = 360, height = 280)
print(p)
dev.off()
v <- preparar_turnos_visuais(dados, c("São Paulo", "Campinas"), "vento_kmh")
stopifnot(v$media[v$estacao == "São Paulo" & v$turno == "Madrugada"] == 0,
  all(is.na(v$media[v$n == 0L])), file.info(arquivo)$size > 0)
unlink(arquivo)
cat("Turnos em linhas: quatro turnos, coordenadas reais, lacunas NA e vento zero preservados.\n")
