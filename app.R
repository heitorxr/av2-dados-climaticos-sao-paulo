raiz_global <- if (file.exists("R/05_interface.R") && file.exists("R/01_coleta.R")) {
  normalizePath(getwd(), winslash = "/")
} else {
  arquivo_app <- sys.frame(1)$ofile
  if (is.null(arquivo_app)) stop("Execute 07_iniciar.R a partir do projeto.")
  dirname(normalizePath(arquivo_app, winslash = "/"))
}
.libPaths(c(file.path(raiz_global, ".biblioteca"), .libPaths()))
library(shiny)
source(file.path(raiz_global, "R", "01_coleta.R"), local = TRUE, encoding = "UTF-8")
source(file.path(raiz_global, "R", "04_analise.R"), local = TRUE, encoding = "UTF-8")
source(file.path(raiz_global, "R", "05_interface.R"), local = TRUE, encoding = "UTF-8")
inicial_global <- carregar_global(raiz_global)
if (!nrow(inicial_global$dados)) inicial_global <- atualizar_global(raiz_global, forcar = TRUE)
if (!nrow(inicial_global$dados)) stop("Sem observações disponíveis. Confira a fonte ou restaure o snapshot real em dados/entrada.")
cadastro_global <- estacoes_globais()
ui_global <- criar_ui_global(inicial_global, cadastro_global)
servidor_global <- criar_servidor_global(raiz_global, inicial_global, atualizar_global, agregar_horas_globais, cadastro_global)
shinyApp(ui_global, servidor_global)
