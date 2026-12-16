# =============================================================
# Lexia: módulo 8, análise de redes
# =============================================================

mod_redes_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      selectInput(ns("tipo"), "Tipo de rede", stats::setNames(names(TIPOS_REDE), TIPOS_REDE)),

      conditionalPanel("input.tipo == 'palavras'", ns = ns,
        helpText("Liga termos que aparecem juntos. Mostra os campos semânticos do corpus."),
        radioButtons(ns("contexto"), "Aparecer juntos em…",
                     c("Um mesmo documento" = "documento", "Uma janela de palavras" = "janela")),
        conditionalPanel("input.contexto == 'janela'", ns = ns,
          sliderInput(ns("janela"), "Tamanho da janela (palavras para cada lado)", 1, 15, 5),
          radioButtons(ns("distancia"), "Contar a distância…",
                       c("No texto original (recomendado)" = "original",
                         "Só entre palavras de conteúdo" = "conteudo")),
          helpText("No texto original, as stopwords e os termos excluídos continuam ocupando posição, e a janela de 5 ",
                   "corresponde a 5 palavras do texto lido. Na outra opção, eles são ignorados, e a janela alcança trechos maiores. ",
                   "Pontuação não conta nas duas. Com n-gramas, só a segunda opção se aplica.")),
        sliderInput(ns("n_nos"), "Número de termos (os mais frequentes)", 10, 200, 50, step = 5),
        numericInput(ns("min_peso"), "Mínimo de co-ocorrências para ligar", 2, min = 1),
        selectInput(ns("medida_assoc"), "Peso das ligações", stats::setNames(names(MEDIDAS_ASSOCIACAO), MEDIDAS_ASSOCIACAO)),
        uiOutput(ns("nota_assoc"))),

      conditionalPanel("input.tipo == 'bigramas'", ns = ns,
        helpText("Liga cada palavra à seguinte (ex.: dano → moral). Revela expressões e fórmulas recorrentes."),
        sliderInput(ns("n_arestas"), "Número de ligações (as mais frequentes)", 20, 300, 80, step = 10),
        numericInput(ns("min_freq"), "Frequência mínima do bigrama", 2, min = 1)),

      conditionalPanel("input.tipo == 'documentos'", ns = ns,
        helpText("Liga documentos com vocabulário parecido (similaridade do cosseno)."),
        sliderInput(ns("limiar"), "Similaridade mínima para ligar", 0.05, 0.95, 0.2, step = 0.05),
        checkboxInput(ns("tfidf_doc"), "Ponderar por TF-IDF", TRUE)),

      conditionalPanel("input.tipo == 'mencoes'", ns = ns,
        helpText("Extrai @menções e #hashtags do texto original. Sem coluna de autor, liga as que aparecem juntas; com autor, mostra quem menciona quem."),
        uiOutput(ns("autor_ui")),
        sliderInput(ns("n_nos_m"), "Número de menções/hashtags (as mais frequentes)", 10, 200, 60, step = 5),
        numericInput(ns("min_peso_m"), "Mínimo de ocorrências para ligar", 1, min = 1)),

      conditionalPanel("input.tipo == 'metadado'", ns = ns,
        helpText("Liga cada grupo (partido, tribunal, ano…) aos termos que mais o caracterizam. Termos compartilhados aproximam os grupos."),
        uiOutput(ns("var_ui")),
        radioButtons(ns("medida_meta"), "Termos escolhidos por",
                     c("Frequência no grupo" = "freq", "TF-IDF (distintivos)" = "tfidf")),
        sliderInput(ns("k_meta"), "Termos por grupo", 3, 30, 10)),

      uiOutput(ns("cor_ui")),
      numericInput(ns("semente"), "Semente das comunidades (Louvain)", 123, min = 1, step = 1),
      actionButton(ns("construir"), "Construir rede", icon = icon("diagram-project"), class = "btn-primary w-100"),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Imagem (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_graphml"), "Rede para o Gephi (GraphML)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Centralidade (CSV)", class = "btn-outline-primary w-100")
    ),
    uiOutput(ns("resumo")),
    card(full_screen = TRUE, card_header("Rede"),
         visNetwork::visNetworkOutput(ns("rede"), height = "650px"),
         card_footer(class = "small text-muted",
           "Arraste os nós, use a roda do mouse para zoom e passe o mouse sobre um nó para destacar seus vizinhos. ",
           "Tamanho do nó = frequência; espessura da linha = força da ligação; cor = comunidade (Louvain).")),
    painel_duplo(proporcao = c(7, 5),
      card(full_screen = TRUE, card_header("Centralidade dos nós"), DT::DTOutput(ns("centralidade")),
           card_footer(class = "small text-muted",
             "Grau: nº de ligações. Força: soma dos pesos. Intermediação: quanto o nó serve de ponte entre partes da rede. ",
             "Autovetor: quanto o nó está ligado a outros nós importantes.")),
      card(full_screen = TRUE, card_header("Comunidades"), DT::DTOutput(ns("comunidades"))))
  )
}

mod_redes_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$autor_ui <- renderUI({
      dv <- if (!is.null(estado$prep)) names(quanteda::docvars(estado$prep$corpus)) else character()
      selectInput(ns("autor"), "Coluna de autor (opcional)", c("(sem autor: co-ocorrência)" = "", dv))
    })

    output$var_ui <- renderUI({
      selectInput(ns("var_meta"), "Metadado", vars_grupo(estado$prep$corpus))
    })

    output$nota_assoc <- renderUI({
      helpText(switch(input$medida_assoc %||% "contagem",
        contagem = "Número de vezes que os termos aparecem juntos. Simples, mas favorece as palavras mais frequentes, que tendem a se ligar a tudo.",
        jaccard  = "a / (nA + nB − a): parte dos contextos de A ou B em que os dois aparecem juntos. Vai de 0 a 1.",
        dice     = "2a / (nA + nB): parecida com Jaccard, dá um pouco mais de peso à co-ocorrência. Vai de 0 a 1.",
        ppmi     = "log2(a·N / (nA·nB)): quanto o par aparece mais do que o esperado ao acaso. Só valores positivos viram ligação. Exagera pares raros; use um mínimo de co-ocorrências de 3 a 5.",
        npmi     = "PMI dividida por −log2(a/N), de 0 a 1 (só positivas). Menos sensível a pares raros que a PMI (Bouma, 2009)."),
        " O mínimo de co-ocorrências continua valendo para a contagem bruta.")
    })

    output$cor_ui <- renderUI({
      op <- c("Comunidades (Louvain)" = "comunidade")
      if (input$tipo %in% c("mencoes", "metadado")) op <- c(op, "Tipo de nó" = "tipo")
      if (input$tipo == "documentos") op <- c(op, stats::setNames(vars_grupo(estado$prep$corpus), vars_grupo(estado$prep$corpus)))
      selectInput(ns("cor"), "Colorir nós por", op)
    })

    observeEvent(input$construir, {
      if (is.null(estado$prep)) {
        showNotification("Processe os textos na aba 2.", type = "warning")
        return()
      }
      p <- list(tipo = input$tipo, contexto = input$contexto, janela = input$janela,
                n_nos = input$n_nos, min_peso = num_ou(input$min_peso, 2),
                medida_assoc = input$medida_assoc %||% "contagem", semente = num_ou(input$semente, 123),
                distancia = input$distancia %||% "original",
                n_arestas = input$n_arestas, min_freq = num_ou(input$min_freq, 2),
                limiar = input$limiar, tfidf = input$tfidf_doc,
                autor = input$autor %||% "", n_nos_m = input$n_nos_m, min_peso_m = num_ou(input$min_peso_m, 1),
                var = input$var_meta %||% "", k = input$k_meta, medida = input$medida_meta)
      res <- tryCatch(
        withProgress(message = "Construindo a rede…", value = 0.4, {
          r <- switch(p$tipo,
            palavras   = {
              r <- rede_palavras(estado$prep, p$contexto, p$janela, p$n_nos, p$min_peso, p$medida_assoc, p$distancia)
              if (identical(p$contexto, "janela") && identical(p$distancia, "original") && identical(r$distancia, "conteudo"))
                showNotification("Com n-gramas, a janela conta só as palavras de conteúdo.", type = "warning")
              r
            },
            bigramas   = rede_bigramas(estado$prep, estado$p_prep, p$n_arestas, p$min_freq),
            documentos = rede_documentos(estado$prep, p$limiar, p$tfidf),
            mencoes    = rede_mencoes(estado$prep$corpus, p$autor, p$min_peso_m, p$n_nos_m),
            metadado   = {
              if (!nzchar(p$var)) stop("escolha o metadado (o corpus precisa de uma coluna com 2 a 30 valores).")
              rede_metadado(estado$prep, p$var, p$k, p$medida)
            })
          finalizar_rede(r, p$semente)
        }),
        error = function(e) { avisar_erro("Erro ao construir a rede", e); NULL })
      if (is.null(res)) return()
      estado$redes <- res
      if (!is.null(res$distancia)) p$distancia <- res$distancia
      estado$p_redes <- p
    })

    output$resumo <- renderUI({
      r <- estado$redes
      if (is.null(r)) {
        return(card(card_body(class = "text-muted",
          "Escolha o tipo de rede ao lado e clique em ", tags$b("Construir rede"), ".")))
      }
      tagList(
        layout_columns(
          fill = FALSE, class = "mb-2",
          caixa("Nós", format_num(nrow(r$nos)), "circle-nodes", "primary"),
          caixa("Ligações", format_num(nrow(r$arestas)), "share-nodes", "secondary"),
          caixa("Comunidades", format_num(nrow(r$comunidades)), "people-group", "info"),
          caixa("Modularidade Q", format_num(r$modularidade, 3), "object-group", "info"),
          caixa("Densidade", format_num(r$densidade, 3), "braille", "light")),
        div(class = "small text-muted mb-2",
          if (!is.null(r$distancia)) sprintf("Janela: %s. ", descrever_janela(estado$p_redes$janela, r$distancia)),
          sprintf("Louvain com semente %s: %s. ", r$semente, ler_modularidade(r$modularidade)),
          "Q mede quanto as ligações ficam dentro das comunidades além do esperado ao acaso; ",
          "valores acima de 0,3 costumam indicar comunidades reais."))
    })

    output$rede <- visNetwork::renderVisNetwork({
      req(estado$redes)
      rede_vis(estado$redes, input$cor %||% "comunidade")
    })

    output$centralidade <- DT::renderDT({
      req(estado$redes)
      d <- estado$redes$cent[, c("no", "grau", "forca", "intermediacao", "autovetor", "comunidade")]
      names(d) <- c("Nó", "Grau", "Força", "Intermediação", "Autovetor", "Comunidade")
      tabela_dt(d)
    })

    output$comunidades <- DT::renderDT({
      req(estado$redes)
      d <- estado$redes$comunidades
      names(d) <- c("Comunidade", "Nós", "Principais membros")
      tabela_dt(d)
    })

    output$baixar_png <- downloadHandler(
      filename = function() paste0("lexia_rede_", estado$p_redes$tipo, ".png"),
      content = function(file) {
        grDevices::png(file, width = 2400, height = 2000, res = 220)
        desenhar_rede(estado$redes)
        grDevices::dev.off()
      })

    output$baixar_graphml <- downloadHandler(
      filename = function() paste0("lexia_rede_", estado$p_redes$tipo, ".graphml"),
      content = function(file) igraph::write_graph(estado$redes$g, file, format = "graphml"))

    output$baixar_csv <- downloadHandler(
      filename = function() "lexia_rede_centralidade.csv",
      content = function(file) salvar_csv(estado$redes$cent, file))
  })
}
