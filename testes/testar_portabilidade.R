local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  raiz <- normalizePath(file.path(dirname(script), ".."), winslash = "/")
  .libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
  copia <- tempfile("global-portavel-")
  dir.create(copia)
  on.exit(unlink(copia, recursive = TRUE), add = TRUE)
  entradas <- setdiff(list.files(raiz, all.files = TRUE, no.. = TRUE),
    c(".git", ".biblioteca", ".Rproj.user", "cache", "qa", "CHECKPOINT_LEGIBILIDADE.md", "painel_hermes.html"))
  arquivos <- unlist(lapply(entradas, function(nome) {
    if (!dir.exists(file.path(raiz, nome))) return(nome)
    file.path(nome, list.files(file.path(raiz, nome), recursive = TRUE,
      all.files = TRUE, full.names = FALSE, no.. = TRUE))
  }), use.names = FALSE)
  arquivos <- arquivos[!grepl("^dados/coletas/", arquivos)]
  for (nome in arquivos) {
    destino <- file.path(copia, nome)
    dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy(file.path(raiz, nome), destino))
  }
  anterior <- getwd()
  on.exit(setwd(anterior), add = TRUE)
  setwd(copia)
  env <- new.env(parent = globalenv())
  app <- source(file.path(copia, "app.R"), local = env, encoding = "UTF-8")$value
  stopifnot(inherits(app, "shiny.appobj"), file.exists(file.path(copia, "www", "estilo.css")),
    file.exists(file.path(copia, "www", "acoes-graficos.js")),
    !dir.exists(file.path(copia, "qa")), !file.exists(file.path(copia, "painel_hermes.html")),
    !dir.exists(file.path(copia, ".git")), !dir.exists(file.path(copia, ".biblioteca")),
    nrow(env$inicial_global$dados) > 0)
  cat("Portabilidade: aplicativo isolado sem metadados Git, biblioteca ou auxiliares locais.\n")
})
