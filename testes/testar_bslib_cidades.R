arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
.libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
options(device = function(...) grDevices::pdf(file = NULL))
source(file.path(raiz, "testes", "testar_servidor.R"), encoding = "UTF-8")
ui <- criar_ui_global(inicial, cadastro)
renderizado <- htmltools::renderTags(ui)
bootstrap <- Filter(function(d) identical(d$name, "bootstrap"), renderizado$dependencies)
if (length(bootstrap) != 1L || !startsWith(bootstrap[[1]]$version, "5.")) {
  stop("RED: a página ainda não aplica o tema bslib com Bootstrap 5.")
}
stopifnot(grepl("bslib", read.dcf(file.path(raiz, "DESCRIPTION"))[, "Imports"], fixed = TRUE),
  grepl("Dados Climaticos em Cidades de São Paulo", renderizado$head, fixed = TRUE),
  length(gregexpr('class="cidade-nome"', renderizado$html, fixed = TRUE)[[1]]) == nrow(cadastro))
# Valores e símbolos continuam os mesmos: muda somente a apresentação.
for (cidade in cadastro$estacao) {
  stopifnot(grepl(paste0('value="', cidade, '"'), renderizado$html, fixed = TRUE),
    grepl(paste0('color:', cores_av2[[cidade]]), renderizado$html, fixed = TRUE),
    grepl(simbolos_av2[[cidade]], renderizado$html, fixed = TRUE))
}
stopifnot(!grepl("fonts.googleapis.com", renderizado$head, fixed = TRUE),
  !grepl("fonts.gstatic.com", renderizado$head, fixed = TRUE))
cat("bslib: Bootstrap 5 aplicado à página, dependência declarada, cidades preservadas e sem fontes externas.\n")
