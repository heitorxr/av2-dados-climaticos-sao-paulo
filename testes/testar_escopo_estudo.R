local({
  arquivo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  raiz <- normalizePath(file.path(dirname(arquivo), ".."), winslash = "/")
  .libPaths(c(file.path(raiz, ".biblioteca"), .libPaths()))
  library(shiny)
  source(file.path(raiz, "R", "coleta.R"), encoding = "UTF-8")
  source(file.path(raiz, "R", "analise.R"), encoding = "UTF-8")
  source(file.path(raiz, "R", "interface.R"), encoding = "UTF-8")
  ids <- c("SBSP", "SBGR", "SBKP", "SBSJ")
  cidades <- c("São Paulo", "Guarulhos", "Campinas", "São José dos Campos")
  if (!identical(estacoes_globais()$estacao_id, ids)) stop("RED: o cadastro ainda não corresponde às quatro estações do estudo.")
  stopifnot(identical(estacoes_globais()$estacao, cidades),
            identical(names(cores_av2), cidades),
            identical(names(pontos_av2), cidades),
            identical(names(simbolos_av2), cidades))
  agora <- Sys.time()
  d <- .global_normalizar(c("SBSP", "SBSP"), agora - c(7200, 3600),
    c(20, 21), c(15, 16), c(0, 1), "Fixture exclusiva de teste", "TEST ONLY")
  fora <- d[1, ]; fora$estacao_id <- "ZZZZ"; fora$estacao <- "Estação fora do recorte"
  estado <- .global_estado(rbind(d, fora), "cache de teste")
  attr(estado, "historico_por_estacao") <- data.frame(estacao_id = c("SBSP", "ZZZZ"), observado_ate = rep(agora, 2))
  attr(estado, "conflitos_observacoes") <- data.frame(estacao_id = "ZZZZ", observado_em = fora$observado_em)
  pasta <- tempfile("escopo-estudo-")
  dir.create(file.path(pasta, "cache"), recursive = TRUE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  cache <- file.path(pasta, "cache", "historico.rds")
  saveRDS(estado, cache)
  hash <- tools::md5sum(cache)
  carregado <- carregar_global(pasta)
  stopifnot(identical(carregado$dados, d),
    all(attr(carregado, "historico_por_estacao")$estacao_id %in% ids),
    nrow(attr(carregado, "conflitos_observacoes")) == 0L,
    identical(tools::md5sum(cache), hash))
  # A cópia inicial também pode pertencer a um recorte anterior; a migração é de leitura.
  dir.create(file.path(pasta, "dados", "entrada"), recursive = TRUE)
  entrada <- estado$dados
  for (nome in c("observado_em", "instante")) entrada[[nome]] <- format(entrada[[nome]], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  readr::write_csv(entrada, file.path(pasta, "dados", "entrada", "observacoes_iniciais.csv"), na = "NA")
  unlink(cache)
  inicial <- carregar_global(pasta)
  stopifnot(nrow(inicial$dados) == nrow(d), all(inicial$dados$estacao_id %in% ids))
  html <- as.character(criar_ui_global(inicial, estacoes_globais()))
  stopifnot(grepl("Quatro cidades próximas", html, fixed = TRUE),
    !grepl("serviço MET das", html, fixed = TRUE),
    !grepl('id="curva_ZZZZ"', html, fixed = TRUE))
  cat("Escopo: quatro estações, migração de cache/snapshot sem alterar os originais e interface sem ressalva fixa.\n")
})
