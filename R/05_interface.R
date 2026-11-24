pasta_interface <- if (exists("raiz_global")) file.path(raiz_global, "R") else {
  arquivos_fonte <- Filter(Negate(is.null), lapply(sys.frames(), function(quadro) quadro$ofile))
  dirname(normalizePath(tail(arquivos_fonte, 1)[[1]], winslash = "/"))
}
css_global <- file.path(dirname(pasta_interface), "www", "estilo.css")

`%||%` <- function(x, y) if (is.null(x)) y else x

hora_global <- function(x) {
  if (!length(x) || all(is.na(x))) return("não disponível")
  format(x, "%d/%m/%Y %H:%M", tz = "America/Sao_Paulo")
}
numero_global <- function(x, casas = 1) {
  if (!length(x) || !is.finite(x[1])) return("—")
  formatC(x[1], format = "f", digits = casas, decimal.mark = ",")
}

contagem_global <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")

# Recompõe a notação também quando o clique ou o hover troca o texto.
texto_matematico_global <- function(...) shiny::withMathJax(tags$span(paste(...)))

cabecalho_grafico_global <- function(id, titulo, nota) {
  div(class = "cabecalho-grafico", h3(titulo),
    div(class = "acoes-grafico",
      bslib::tooltip(
        tags$button(type = "button", class = "acao-grafico ajuda-grafico",
          `aria-label` = "Informações do gráfico", icon("circle-info")),
        tags$span(class = "legenda-grafico", nota), id = paste0("ajuda-", id),
        placement = "auto", options = list(customClass = "tooltip-grafico")),
      tags$a(id = paste0("png_", id), class = "acao-grafico exportar-png", href = "#",
        download = paste0("metar_", id, ".png"), `data-grafico` = id,
        title = "Exportar PNG", `aria-label` = "Exportar PNG", icon("download"))))
}

avisos_atualizacao_global <- function(estado, cidades, agora = Sys.time()) {
  avisos <- character()
  if (length(estado$erro) && nzchar(estado$erro)) {
    avisos <- c(avisos,
      "Falha na atualização de uma ou mais fontes; exibindo os dados válidos disponíveis, sem garantir atualização completa.")
  }
  situacao <- situacao_estacoes(estado$dados, cidades, agora)
  atrasadas <- sum(situacao$status != "Recente")
  if (atrasadas > 0L) avisos <- c(avisos, paste(atrasadas, "de", length(cidades),
    "estações sem boletim recente ou com horário inconsistente. O limite de referência é 2 horas; pode haver atraso ou estação sem emissão."))
  minutos <- function(instante) {
    if (length(instante) != 1L || is.na(instante)) return(Inf)
    as.numeric(difftime(agora, instante, units = "mins"))
  }
  idade_coleta <- minutos(estado$coletado_em)
  if (idade_coleta > 10 || idade_coleta < -5) avisos <- c(avisos,
    "Sem confirmação válida de download nos últimos 10 minutos; os gráficos podem estar desatualizados.")
  idade_historico <- minutos(estado$historico_em)
  if (idade_historico > 120 || idade_historico < -5) avisos <- c(avisos,
    "Histórico IEM sem confirmação válida de atualização nas últimas 2 horas; pode haver lacunas no histórico recente.")
  incompletas <- estado$dados |>
    dplyr::filter(estacao %in% cidades) |>
    dplyr::group_by(estacao) |>
    dplyr::slice_max(observado_em, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::filter(dplyr::if_any(dplyr::all_of(c("temperatura_c", "umidade_pct", "vento_kmh")), is.na)) |>
    dplyr::pull(estacao)
  if (length(incompletas)) avisos <- c(avisos, paste("Últimos boletins com medições ausentes:", paste(incompletas, collapse = ", ")))
  avisos
}

criar_ui_global <- function(inicial, cadastro) {
  horas <- as.POSIXct(floor(as.numeric(inicial$dados$observado_em) / 3600) * 3600, origin = "1970-01-01", tz = "America/Sao_Paulo")
  limites <- range(horas)
  bslib::page_fluid(
    title = "Dados Climaticos em Cidades de São Paulo", lang = "pt",
    theme = bslib::bs_theme(version = 5, preset = "bootstrap", brand = FALSE,
      bg = "#edf2f7", fg = "#182b43", primary = "#1858a8", base_font = "Arial, sans-serif"),
    tags$head(includeCSS(css_global), includeScript(file.path(dirname(pasta_interface), "www", "acoes-graficos.js"))),
    shiny::withMathJax(),
    div(id = "aviso-conexao", role = "alert", div(strong("Conexão com o painel interrompida"), p("Recarregue para reconectar ao servidor.")),
        tags$button(type = "button", class = "btn btn-primary", onclick = "window.location.reload()", "Recarregar painel")),
    h1("Dados Climaticos em Cidades de São Paulo"),
    p(class = "subtitulo", "Quatro cidades próximas · observações METAR em aeroportos · NOAA/AWC e arquivo IEM · R + Shiny"),
    uiOutput("situacao"),
    div(class = "layout-painel",
      tags$aside(id = "controles-laterais", class = "barra-filtros", `aria-labelledby` = "titulo-controles",
      tags$h2(id = "titulo-controles", "Controles"),
      div(class = "controles",
        div(checkboxGroupInput("cidades", "Cidades / estações", selected = cadastro$estacao, inline = FALSE,
          choiceNames = lapply(cadastro$estacao, function(cidade)
            tags$span(class = "cidade-legenda", tags$span(class = "simbolo",
              style = paste0("color:", cores_av2[[cidade]]), `aria-hidden` = "true", simbolos_av2[[cidade]]),
              tags$span(class = "cidade-nome", cidade))),
          choiceValues = cadastro$estacao)),
        div(selectInput("variavel", "Variável para comparar", choices = setNames(names(rotulos_av2), unname(rotulos_av2)))),
        div(sliderInput("janela", "Período das horas de referência · Brasília", min = limites[1], max = limites[2], value = limites,
                        step = 3600, ticks = FALSE, timeFormat = "%d/%m %H:%M", timezone = "-0300"))),
      div(class = "acoes",
        checkboxInput("comuns", "Comparar somente horas completas comuns", TRUE),
        checkboxInput("automatico", "Consultar atualizações a cada 5 minutos", TRUE),
        actionButton("atualizar", "Atualizar agora", class = "btn-primary"), downloadButton("baixar", "Baixar recorte CSV"))),
    div(class = "conteudo", uiOutput("metricas"),
      tabsetPanel(
        tabPanel("Explorar", div(class = "grade-graficos",
          div(id = "painel-serie", class = "painel",
              cabecalho_grafico_global("serie", textOutput("titulo_serie"), "No horário, trechos mais transparentes ligam leituras que delimitam lacunas."),
              div(class = "controle-serie", checkboxInput("diaria", "Resumir por dia (média das horas disponíveis)", TRUE)),
              plotOutput("serie", height = "300px", click = "click_serie", hover = hoverOpts("hover_serie", delay = 80)),
              div(class = "detalhe", uiOutput("detalhe_serie"))),
          div(id = "painel-comparacao", class = "painel",
              cabecalho_grafico_global("comparacao", "Medianas e dispersão", "Ponto maior: mediana. Faixa grossa: \\(Q_1\\)–\\(Q_3\\). Pontos transparentes: observações externas com margem visual."),
              plotOutput("comparacao", height = "300px", hover = hoverOpts("hover_comparacao", delay = 80)),
              div(class = "detalhe", uiOutput("detalhe_comparacao"))),
          div(id = "painel-associacao", class = "painel",
              cabecalho_grafico_global("associacao", uiOutput("titulo_associacao", inline = TRUE), "Células de 1 °C × 5 pontos percentuais: azul mais escuro = maior frequência (escala log). Branco = nenhuma."),
              plotOutput("associacao", height = "360px", click = "click_associacao", hover = hoverOpts("hover_associacao", delay = 80)),
              div(class = "detalhe", uiOutput("detalhe_associacao"))),
          div(id = "painel-turnos", class = "painel",
              cabecalho_grafico_global("turnos", textOutput("titulo_turnos"), "Cada linha representa uma cidade; os pontos são médias das horas disponíveis da variável, independentemente do filtro de horas comuns. Madrugada 00–05h; manhã 06–11h; tarde 12–17h; noite 18–23h (Brasília)."),
              plotOutput("turnos", height = "280px", click = "click_turnos", hover = hoverOpts("hover_turnos", delay = 80)),
              div(class = "detalhe", uiOutput("detalhe_turnos"))))),
        tabPanel("Atualização e fontes", div(class = "painel", h3("Último boletim por estação · Brasília"), div(class = "dados-tabela", tableOutput("ultimos")),
            p(class = "nota", "Recente: boletim com até duas horas de idade.")),
          div(class = "painel", h3("Fontes e transformações"),
            p("Observações recentes: NOAA / National Weather Service / Aviation Weather Center. Histórico dos mesmos códigos ICAO: Iowa Environmental Mesonet, Iowa State University. Os boletins brasileiros são emitidos pela rede meteorológica aeronáutica."),
            tags$a(href = "https://aviationweather.gov/data/api/", target = "_blank", rel = "noopener", "Documentação da API NOAA/AWC"), tags$br(),
            tags$a(href = "https://mesonet.agron.iastate.edu/request/download.phtml", target = "_blank", rel = "noopener", "Arquivo histórico e limitações do IEM"),
            shiny::withMathJax(
              p(id = "notacao-variaveis", "Variáveis: \\(T\\), temperatura do ar; \\(T_d\\), ponto de orvalho; \\(\\mathrm{UR}\\), umidade relativa derivada; \\(v\\), velocidade do vento; \\(n\\), número de horas disponíveis."),
              div(id = "formula-umidade", class = "formula-matematica", "\\[\\mathrm{UR}=100\\,\\exp\\!\\left(\\frac{17{,}625\\,T_d}{243{,}04+T_d}-\\frac{17{,}625\\,T}{243{,}04+T}\\right)\\]"),
              p("Temperatura e ponto de orvalho em °C; arquivo IEM convertido de °F. Vento em km/h: nós × 1,852. A umidade relativa é uma estimativa derivada.")),
            tags$a(href = "https://qed.epa.gov/hms/meteorology/humidity/algorithms", target = "_blank", rel = "noopener", "Referência da fórmula de umidade — US EPA"),
            p("A análise escolhe o último boletim por estação e hora, mantendo o horário original no CSV. Horas comuns são janelas comparáveis, não observações necessariamente simultâneas. Selecionar somente horas comuns pode privilegiar o período diurno de estações com operação limitada."),
            p("O IEM redistribui observações com controle de qualidade limitado. Este painel descreve o período disponível."),
            p(class = "nota", "Construído em R e Shiny com assistência de IA."))),
        tabPanel("Dados e análise", div(class = "painel", h3("Cobertura do recorte"), textOutput("qualidade"), uiOutput("divergencias")),
          div(class = "painel", h3("Correlação global e por estação"),
            p(id = "nota-correlacoes", class = "nota", "Correlação de Spearman entre temperatura e umidade relativa derivada, no recorte selecionado."),
            tableOutput("correlacoes")),
          div(class = "painel", h3(id = "titulo-boletins", "Último boletim em cada hora de referência"),
            div(class = "dados-tabela tabela-boletins", tabindex = "0", role = "region",
              `aria-labelledby` = "titulo-boletins", tableOutput("tabela"))))))))
}

criar_servidor_global <- function(raiz, inicial, buscar, agrupar, cadastro, intervalo = 300000, agora = Sys.time) {
  function(input, output, session) {
    base <- reactiveVal(inicial)
    limites <- range(agrupar(inicial$dados)$instante)
    limites_anteriores <- reactiveVal(limites)
    consultar <- function(forcar = FALSE) {
      novo <- tryCatch(buscar(raiz, forcar = forcar), error = function(e) {
        anterior <- isolate(base())
        anterior$erro <- paste("Consulta interrompida:", conditionMessage(e))
        anterior$tentativa_em <- agora()
        anterior
      })
      base(novo)
    }
    observe({
      req(isTRUE(input$automatico))
      invalidateLater(intervalo, session)
      # O coletor compartilha o cache e limita a frequência mesmo com várias sessões.
      consultar(forcar = FALSE)
    })
    observeEvent(input$atualizar, {
      withProgress(message = "Consultando observações METAR", value = 0.5, consultar(forcar = TRUE))
    }, ignoreInit = TRUE)
    observeEvent(base(), {
      novos <- range(agrupar(base()$dados)$instante)
      antigos <- isolate(limites_anteriores())
      if (!identical(novos, antigos)) {
        # Se o filtro seguia o fim do histórico, acompanha a nova hora sem ampliar um recorte histórico escolhido.
        atual <- isolate(input$janela)
        valor <- if (length(atual) == 2L) as.POSIXct(atual, origin = "1970-01-01", tz = "America/Sao_Paulo") else novos
        if (length(atual) == 2L && as.numeric(valor[2]) == as.numeric(antigos[2])) valor[2] <- novos[2]
        updateSliderInput(session, "janela", min = novos[1], max = novos[2], value = valor,
                          timeFormat = "%d/%m %H:%M", timezone = "-0300")
        limites_anteriores(novos)
      }
    })
    analise <- reactive({
      validate(need(length(input$cidades) > 0, "Selecione pelo menos uma cidade."))
      req(length(input$janela) == 2L, input$variavel)
      preparar_analise_global(agrupar(base()$dados), input$cidades,
        as.POSIXct(input$janela[1], origin = "1970-01-01", tz = "America/Sao_Paulo"),
        as.POSIXct(input$janela[2], origin = "1970-01-01", tz = "America/Sao_Paulo"), isTRUE(input$comuns), input$variavel)
    })
    serie <- reactive({ z <- analise()$serie; validate(need(nrow(z) > 0, "Sem observações nesse período.")); z })
    comparaveis <- reactive({ z <- analise()$comparaveis; validate(need(nrow(z) > 0, "Sem horas comuns completas; amplie o período ou desmarque a comparação por horas comuns.")); z })
    serie_visual <- reactive({
      preparar_serie_visual(serie(), input$variavel, isTRUE(input$diaria))
    })
    frequencias <- reactive(preparar_frequencias(comparaveis()))
    por_turno <- reactive({ serie(); analise()$turnos })
    output$situacao <- renderUI({
      # A idade avança mesmo com a coleta pausada ou sem novos boletins.
      invalidateLater(60000, session)
      b <- base(); instante_atual <- agora()
      s <- situacao_estacoes(b$dados, cadastro$estacao, instante_atual)
      avisos <- avisos_atualizacao_global(b, cadastro$estacao, instante_atual)
      recentes <- sum(s$status == "Recente")
      div(class = if (!length(avisos)) "situacao recente" else "situacao",
        role = if (length(avisos)) "alert" else "status", `aria-live` = "polite",
        div(strong(if (length(avisos)) "Aviso: atualização dos dados com ressalvas" else "Dados com consulta recente confirmada"),
            lapply(avisos, p)),
        tags$details(tags$summary(if (is.null(b$erro)) "Atualização e consultas" else "Falha de atualização — detalhes"),
          p(paste(recentes, "de", nrow(cadastro), "estações com boletim recente")),
          p(paste("Último boletim:", hora_global(if (nrow(b$dados)) max(b$dados$observado_em) else as.POSIXct(NA)), "· Brasília ·", b$origem)),
          p(paste("Última coleta:", hora_global(b$coletado_em), "· tentativa:", hora_global(b$tentativa_em))),
          p(paste("Arquivo histórico consultado:", hora_global(b$historico_em))),
          if (!is.null(b$erro)) p(b$erro)))
    })
    output$metricas <- renderUI({
      z <- serie(); c <- analise()$comparaveis
      div(class = "metricas",
        div(class = "metrica", span(class = "metrica-rotulo", "Boletins no recorte"),
          strong(class = "metrica-valor", contagem_global(nrow(z))), tags$small("série horária")),
        div(class = "metrica", span(class = "metrica-rotulo", "Observações comparáveis"),
          strong(class = "metrica-valor", contagem_global(nrow(c))),
          tags$small(paste(contagem_global(length(unique(c$instante))), "horas de referência"))))
    })

    output$titulo_serie <- renderText(paste(rotulos_av2[[input$variavel]], if (isTRUE(input$diaria)) "· médias diárias" else "· último boletim por hora"))
    output$titulo_turnos <- renderText(paste("Médias por turno ·", rotulos_av2[[input$variavel]]))
    output$titulo_associacao <- renderUI({
      z <- analise()$comparaveis
      texto_matematico_global("Temperatura × umidade derivada · Spearman",
        "\\(\\rho_S =", numero_global(correlacao_segura(z$temperatura_c, z$umidade_pct), 3), "\\)")
    })
    largura <- function(id) max(320, session$clientData[[paste0("output_", id, "_width")]], na.rm = TRUE)
    output$serie <- renderPlot({
      plotar_serie(serie(), input$cidades, input$variavel, isTRUE(input$diaria))
    }, width = function() largura("serie"), res = 100, execOnResize = TRUE)
    output$comparacao <- renderPlot({ plotar_comparacao(analise()$resumo, input$variavel, comparaveis()) }, width = function() largura("comparacao"), res = 100, execOnResize = TRUE)
    output$associacao <- renderPlot(plotar_associacao(comparaveis()), width = function() largura("associacao"), res = 100, execOnResize = TRUE)
    output$turnos <- renderPlot(plotar_turnos(por_turno(), input$variavel), width = function() largura("turnos"), res = 100, execOnResize = TRUE)
    leitura <- function(z) {
      if (!nrow(z)) return("Passe o mouse perto de um ponto.")
      paste(z$estacao[1], "· boletim", hora_global(z$observado_em[1]), "·",
        numero_global(z$temperatura_c), "°C ·", numero_global(z$umidade_pct), "% (derivada) ·", numero_global(z$vento_kmh), "km/h")
    }
    output$detalhe_serie <- renderUI({

      z <- nearPoints(serie_visual(), input$hover_serie %||% input$click_serie, xvar = ".x", yvar = ".y", threshold = 15, maxpoints = 1)
      if (!isTRUE(input$diaria)) return(texto_matematico_global(leitura(z)))
      if (!nrow(z)) return(texto_matematico_global("Médias diárias · passe o mouse perto de um ponto; horas originais na tabela e no CSV."))
      texto_matematico_global(z$estacao[1], "·", format(z$instante[1], "%d/%m/%Y", tz = "America/Sao_Paulo"),
        "· média", numero_global(z$.y), "· \\(n =", z$n[1], "\\)", "· mín–máx", numero_global(z$minimo), "a", numero_global(z$maximo))
    })
    output$detalhe_associacao <- renderUI({

      z <- frequencias(); h <- input$hover_associacao %||% input$click_associacao
      if (is.null(h)) return(texto_matematico_global(sum(z$n), "observações em", nrow(z), "células ocupadas · toque/clique ou passe o mouse sobre uma célula."))
      z <- z |>
        dplyr::filter(h$x >= t_min, h$x < t_max, h$y >= u_min,
          h$y < u_max | (h$y == 100 & u_max == 100))
      if (!nrow(z)) return(texto_matematico_global("Nenhuma observação nesta faixa."))
      texto_matematico_global("\\(n =", z$n[1], "\\)", "· temperatura [", z$t_min[1], ",", z$t_max[1], ") °C · umidade [", z$u_min[1], ",", z$u_max[1], if (z$u_max[1] == 100) "] % ·" else ") % ·", z$cidades[1])
    })
    output$detalhe_comparacao <- renderUI({
      comparaveis(); z <- nearPoints(analise()$resumo, input$hover_comparacao, xvar = ".x", yvar = ".y", threshold = 18, maxpoints = 1)
      if (!nrow(z)) return(texto_matematico_global("Passe o mouse perto de uma mediana."))
      texto_matematico_global(z$estacao[1], "· mediana", numero_global(z$mediana), "· \\(Q_1\\)", numero_global(z$q1), "· \\(Q_3\\)", numero_global(z$q3), "· \\(n =", z$n[1], "\\)")
    })
    output$detalhe_turnos <- renderUI({
      z <- nearPoints(por_turno(), input$hover_turnos %||% input$click_turnos, xvar = ".x", yvar = ".y", threshold = 18, maxpoints = 1)
      if (!nrow(z)) return(texto_matematico_global("Uma linha por cidade · toque/clique ou passe o mouse em um ponto para ver turno, média e \\(n\\)."))
      texto_matematico_global(z$estacao[1], "·", z$turno[1], "· média", if (z$n[1] == 0) "NA (sem observações)" else numero_global(z$media), "· \\(n =", z$n[1], "\\)")
    })
    output$divergencias <- renderUI({
      conflitos <- attr(base(), "conflitos_observacoes")
      if (is.null(conflitos) || !nrow(conflitos)) return(NULL)
      quantidade <- nrow(dplyr::distinct(conflitos, estacao_id, observado_em))
      p(class = "nota", paste("Na base completa,", quantidade,
        if (quantidade == 1L) "observação foi excluída" else "observações foram excluídas",
        "por divergência entre fontes."))
    })
    output$qualidade <- renderText({
      z <- serie()
      esperados <- length(seq(input$janela[1], input$janela[2], by = 3600)) * length(input$cidades)
      paste(nrow(z), "registros em", esperados, "posições estação-hora;", esperados - nrow(z), "posições sem boletim;",
        sum(!complete.cases(z[c("temperatura_c", "umidade_pct", "vento_kmh")])), "boletins incompletos. Horas comuns podem concentrar a comparação no período diurno.")
    })
    output$correlacoes <- renderTable({ comparaveis(); analise()$correlacoes }, digits = 3, striped = TRUE, rownames = FALSE)
    output$tabela <- renderTable({
      z <- serie()
      z |>
        dplyr::transmute(Cidade = estacao, ICAO = estacao_id,
          `Hora de referência` = format(instante, "%d/%m %H:%M", tz = "America/Sao_Paulo"),
          `Boletim observado` = format(observado_em, "%d/%m %H:%M", tz = "America/Sao_Paulo"),
          `Temperatura °C` = temperatura_c, `Umidade derivada %` = umidade_pct, `Vento km/h` = vento_kmh)
    }, striped = TRUE, hover = TRUE, rownames = FALSE, digits = 1,
      spacing = "m", width = "100%", align = "lcccrrr", na = "—",
      format.args = list(decimal.mark = ","))
    output$ultimos <- renderTable({
      invalidateLater(60000, session)
      d <- base()$dados; s <- situacao_estacoes(d, cadastro$estacao, agora())
      s |>
        dplyr::left_join(cadastro, by = "estacao") |>
        dplyr::transmute(Cidade = estacao, ICAO = estacao_id, Aeroporto = aeroporto,
          `Último boletim` = format(observado_em, "%d/%m/%Y %H:%M", tz = "America/Sao_Paulo"),
          `Idade (min)` = round(atraso_min), Estado = status)
    }, striped = TRUE, rownames = FALSE)
    output$baixar <- downloadHandler(filename = function() "metar_quatro_cidades_recorte.csv", content = function(arquivo) {
      serie() |>
        dplyr::mutate(instante = format(instante, "%Y-%m-%dT%H:%M:%S%z", tz = "America/Sao_Paulo"),
          observado_em = format(observado_em, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")) |>
        readr::write_csv(arquivo, na = "NA")
    })
  }
}
