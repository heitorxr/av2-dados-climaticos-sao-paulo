arquivo <- grep("^--file=", commandArgs(FALSE), value = TRUE)
raiz_global <- if (length(arquivo)) {
  dirname(normalizePath(sub("^--file=", "", arquivo[1]), winslash = "/"))
} else normalizePath(getwd(), winslash = "/")
.libPaths(c(file.path(raiz_global, ".biblioteca"), .libPaths()))
if (!requireNamespace("shiny", quietly = TRUE)) stop("Instale shiny na biblioteca .biblioteca do projeto.")
porta <- as.integer(Sys.getenv("AV2_GLOBAL_PORTA", "7446"))
shiny::runApp(raiz_global, host = "127.0.0.1", port = porta, launch.browser = FALSE)
