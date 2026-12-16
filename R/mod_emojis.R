# =============================================================
# Lexia: módulo 9, emojis
# =============================================================

mod_emojis_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      helpText("Os emojis são lidos do texto original, independentemente do pré-processamento."),
      checkboxInput(ns("tons"), "Agrupar variações de tom de pele (\U0001F44D\U0001F3FB = \U0001F44D)", TRUE),
      sliderInput(ns("n"), "Emojis no ranking", 5, 50, 20, step = 5),
      tags$h6("Sentimento", class = "mt-2"),
      checkboxInput(ns("usar_sent"), "Emoji Sentiment Ranking (polaridade)", TRUE),
      helpText(class = "small", "751 emojis avaliados a partir de 1,6 milhão de tweets em 13 línguas europeias. Licença CC BY-SA 4.0."),
      conditionalPanel("input.usar_sent", ns = ns,
        sliderInput(ns("lim_palavras"), "Zona neutra das palavras (|índice| abaixo de)", 0, 0.5, 0.1, step = 0.05),
        sliderInput(ns("lim_emojis"), "Zona neutra dos emojis (|sentimento| abaixo de)", 0, 0.5, 0.1, step = 0.05),
        helpText(class = "small", "Usadas na comparação palavras × emojis. Como a maioria dos emojis tem nota positiva, ",
                 "uma zona neutra maior para os emojis reduz falsos casos de discordância.")),
      tags$h6("Emoções", class = "mt-2"),
      fileInput(ns("arquivo_emotag"), "Arquivo EmoTag1200 (opcional)", accept = c(".csv", ".tsv", ".txt", ".xlsx"),
                buttonLabel = "Procurar…", placeholder = "notas de emoção"),
      helpText(class = "small",
        "8 emoções para os 150 emojis mais usados. Baixe as notas (Download Scores) em ",
        tags$a(href = URL_EMOTAG, target = "_blank", "github.com/abushoeb/emotag"),
        " e use conforme os termos dos autores."),
      uiOutput(ns("grupo_ui")),
      actionButton(ns("analisar"), "Analisar emojis", icon = icon("face-grin-beam"), class = "btn-primary w-100"),
      tags$hr(),
      downloadButton(ns("baixar_csv"), "Ranking de emojis (CSV)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_docs"), "Resultados por documento (CSV)", class = "btn-outline-primary w-100")
    ),
    div(class = "alert alert-light border small py-2", icon("circle-info"),
        " O sentido de um emoji depende do contexto e do grupo social (\U0001F64F pode ser “obrigado” ou “por favor”; ",
        "\U0001F480 costuma significar “morri de rir”). Os dicionários refletem o uso médio no Twitter da época em que foram criados."),
    uiOutput(ns("resultados_ui"))
  )
}

mod_emojis_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    corpus_atual <- reactive({
      if (!is.null(estado$prep)) estado$prep$corpus
      else if (!is.null(estado$dados)) criar_corpus(estado$dados)
      else NULL
    })

    output$grupo_ui <- renderUI({
      selectInput(ns("grupo"), "Comparar por metadado", c("(nenhum)" = "", vars_grupo(corpus_atual())))
    })

    observeEvent(input$analisar, {
      corp <- corpus_atual()
      if (is.null(corp)) {
        showNotification("Carregue os textos na aba 1.", type = "warning")
        return()
      }
      idioma <- estado$p_prep$idioma %||% estado$idioma_detectado %||% "pt"
      res <- tryCatch(
        withProgress(message = "Analisando emojis…", value = 0.4, {
          nomes <- tryCatch(obter_nomes_emoji(idioma), error = function(e) NULL)
          sent <- if (isTRUE(input$usar_sent)) obter_sentimento_emoji() else NULL
          emotag <- if (!is.null(input$arquivo_emotag)) ler_emotag(input$arquivo_emotag) else NULL
          analisar_emojis(corp, input$tons, sent, emotag, nomes)
        }),
        error = function(e) { avisar_erro("Erro na análise de emojis", e); NULL })
      if (is.null(res)) return()
      estado$emojis <- res
      estado$p_emojis <- list(tons = input$tons, sent = isTRUE(input$usar_sent),
                              emotag = !is.null(input$arquivo_emotag), grupo = input$grupo %||% "",
                              lim_palavras = input$lim_palavras %||% 0.1, lim_emojis = input$lim_emojis %||% 0.1,
                              n = input$n, idioma = idioma)
    })

    observeEvent(input$grupo, {
      p <- estado$p_emojis
      if (!is.null(p)) { p$grupo <- input$grupo; estado$p_emojis <- p }
    })

    # v1.5.11: os limiares mudam a comparação na hora e seguem para o relatório
    observeEvent(list(input$lim_palavras, input$lim_emojis), {
      p <- estado$p_emojis
      if (!is.null(p)) { p$lim_palavras <- input$lim_palavras; p$lim_emojis <- input$lim_emojis; estado$p_emojis <- p }
    }, ignoreInit = TRUE)

    comparacao <- reactive({
      req(estado$emojis, "sent_emoji" %in% names(estado$emojis$docs))
      if (is.null(estado$sent$docs)) return(NULL)
      comparar_texto_emoji(estado$emojis$docs, estado$sent$docs,
                           limite_palavras = input$lim_palavras %||% 0.1, limite_emojis = input$lim_emojis %||% 0.1)
    })

    output$resultados_ui <- renderUI({
      r <- estado$emojis
      if (is.null(r)) {
        return(card(card_body(class = "text-muted",
          "Escolha as opções ao lado e clique em ", tags$b("Analisar emojis"), ".")))
      }
      tem_sent <- "sent_emoji" %in% names(r$docs)
      tagList(
        layout_columns(
          fill = FALSE, class = "mb-2",
          caixa("Emojis no corpus", format_num(r$total), "face-smile", "primary"),
          caixa("Emojis diferentes", format_num(nrow(r$tabela)), "icons", "secondary"),
          caixa("Textos com emoji", paste0(format_num(100 * r$com_emoji, 1), "%"), "file-lines", "info")),
        painel_duplo(proporcao = c(5, 7),
          card(full_screen = TRUE, card_header("Emojis mais usados"), uiOutput(ns("barras"))),
          card(full_screen = TRUE, card_header("Ranking completo"), DT::DTOutput(ns("tabela")))),
        if (tem_sent) card(full_screen = TRUE, card_header("Sentimento dos emojis por documento"),
                           plotOutput(ns("grafico_sent"), height = "460px")),
        if (tem_sent) uiOutput(ns("comparacao_ui")),
        if (!is.null(r$cat)) tagList(
          card(full_screen = TRUE, card_header("Emoções dos emojis (EmoTag1200)"),
               plotOutput(ns("grafico_cat"), height = "460px")),
          painel_duplo(proporcao = c(6, 6),
            card(full_screen = TRUE, card_header("Emoções por documento"), DT::DTOutput(ns("tabela_cat"))),
            card(full_screen = TRUE, card_header("Emojis que mais pesaram em cada emoção"),
                 plotOutput(ns("palavras_cat"), height = "520px")))))
    })

    output$comparacao_ui <- renderUI({
      d <- comparacao()
      if (is.null(d)) {
        return(card(card_body(class = "small text-muted",
          "Para comparar o tom dos emojis com o das palavras, calcule também o sentimento na aba Sentimento (qualquer dicionário de polaridade).")))
      }
      ex <- explicar_comparacao(d)
      tagList(
        painel_duplo(proporcao = c(7, 5),
          card(full_screen = TRUE, card_header("Palavras × emojis"), plotOutput(ns("grafico_comp"), height = "440px"),
               card_footer(class = "small text-muted",
                 "Pontos vermelhos: o texto aponta para um lado e os emojis para o outro. Faixas cinza: zonas neutras. ",
                 "Leia os documentos em vermelho: podem conter ironia ou sarcasmo.")),
          card(full_screen = TRUE, card_header("Documentos em que palavras e emojis discordam"), DT::DTOutput(ns("tabela_comp")))),
        div(class = "alert alert-light border small",
          tags$p(class = "mb-1", tags$b("Como ler: "), ex[["regra"]]),
          tags$p(class = "mb-1", ex[["resultado"]]),
          tags$p(class = "mb-1", ex[["vies"]]),
          tags$p(class = "mb-0", ex[["hipotese"]])))
    })

    output$barras <- renderUI({
      req(estado$emojis)
      barras_emoji(estado$emojis$tabela, input$n)
    })

    output$tabela <- DT::renderDT({
      req(estado$emojis)
      t <- estado$emojis$tabela
      cols <- intersect(c("emoji", "nome", "ocorrencias", "documentos", "sentimento"), names(t))
      t <- t[, cols]
      rot <- c(emoji = "Emoji", nome = "Nome", ocorrencias = "Ocorrências", documentos = "Documentos",
               sentimento = "Sentimento")
      names(t) <- unname(rot[cols])
      tabela_dt(t)
    })

    output$grafico_sent <- renderPlot({
      req(estado$emojis)
      validate(need(any(!is.na(estado$emojis$docs$sent_emoji)), "Nenhum emoji do corpus consta do Emoji Sentiment Ranking."))
      print(g_sent_emoji(estado$emojis$docs, input$grupo))
    }, res = 96)

    output$grafico_comp <- renderPlot({
      d <- comparacao()
      req(d)
      print(g_comparacao(d))
    }, res = 96)

    output$tabela_comp <- DT::renderDT({
      d <- comparacao()
      req(d)
      d <- d[d$situacao == "Discordam (possível ironia)", c("doc_id", "indice", "sent_emoji")]
      names(d) <- c("Documento", "Palavras", "Emojis")
      tabela_dt(d)
    })

    output$grafico_cat <- renderPlot({
      req(estado$emojis$cat)
      print(g_categorias(estado$emojis$cat, input$grupo))
    }, res = 96)

    output$palavras_cat <- renderPlot({
      req(estado$emojis$cat)
      g <- g_palavras_cat(estado$emojis$cat$palavras)
      validate(need(!is.null(g), "Sem dados."))
      print(g)
    }, res = 96)

    output$tabela_cat <- DT::renderDT({
      req(estado$emojis$cat)
      cc <- estado$emojis$cat
      tabela_dt(cc$docs[, c("doc_id", cc$categorias)])
    })

    output$baixar_csv <- downloadHandler(
      filename = function() "lexia_emojis_ranking.csv",
      content = function(file) salvar_csv(estado$emojis$tabela, file))

    output$baixar_docs <- downloadHandler(
      filename = function() "lexia_emojis_documentos.csv",
      content = function(file) {
        r <- estado$emojis
        d <- r$docs
        if (!is.null(r$cat)) d <- cbind(d, r$cat$docs[r$cat$categorias])
        salvar_csv(d, file)
      })
  })
}
