# =============================================================
# Lexia: módulo 4, sentimento e emoções por dicionários
# =============================================================

mod_sent_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      uiOutput(ns("lexico_ui")),
      uiOutput(ns("info_ui")),
      conditionalPanel("input.lexico == 'proprio'", ns = ns,
        fileInput(ns("arquivo_lex"), "Planilha do léxico", accept = c(".csv", ".xlsx", ".xls"),
                  buttonLabel = "Procurar…", placeholder = "nenhum arquivo"),
        helpText("Duas colunas: termo e polaridade (ex.: 1 positivo, -1 negativo; aceita pesos como 0,5).")),
      conditionalPanel("input.lexico == 'sentilex'", ns = ns, uiOutput(ns("sentilex_ui"))),
      conditionalPanel("input.lexico == 'lsd'", ns = ns,
        checkboxInput(ns("negacao_lsd"), "Tratar negações (recomendado)", TRUE),
        helpText("Usa as listas de negação do próprio LSD2015 (ex.: \"not good\", \"not bad\"): ",
                 "uma palavra positiva negada deixa de contar como positiva, e uma negativa negada deixa de contar como negativa ",
                 "(Young e Soroka, 2012). Expressões de várias palavras do dicionário também passam a ser reconhecidas.")),
      conditionalPanel("input.lexico == 'nrc_eil'", ns = ns,
        sliderInput(ns("limiar_eil"), "Intensidade mínima das palavras", min = 0, max = 0.9, value = 0, step = 0.05),
        helpText("0 = usa todas as palavras do léxico (padrão). Teodorescu e Mohammad (2023) obtiveram medidas melhores ",
                 "de raiva, medo, alegria e tristeza usando só palavras com intensidade a partir de 0,33 a 0,5.")),
      conditionalPanel("input.lexico == 'nrc_eil' || input.lexico == 'nrc_vad'", ns = ns,
        numericInput(ns("min_palavras"), "Mínimo de palavras do léxico por documento", value = 10, min = 1, step = 1),
        helpText("A média de um documento com poucas palavras do léxico é instável. Documentos abaixo desse mínimo ",
                 "em alguma dimensão são sinalizados; prefira comparar grupos (Mohammad, 2023).")),
      conditionalPanel("input.lexico == 'nrc'", ns = ns,
        fileInput(ns("arquivo_nrc"), "Opcional: arquivo do NRC já baixado", accept = c(".zip", ".txt", ".xlsx"),
                  buttonLabel = "Procurar…", placeholder = ".zip, .txt ou .xlsx"),
        helpText("Use se o download automático falhar.")),
      uiOutput(ns("grupo_ui")),
      actionButton(ns("calcular"), "Calcular", icon = icon("face-smile"), class = "btn-primary w-100"),
      helpText(class = "mt-2", "Modelos de IA (transformers): previstos para a versão 2, no modo local."),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Gráfico (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Tabela (CSV)", class = "btn-outline-primary w-100")
    ),
    div(class = "alert alert-light border small py-2",
        icon("circle-info"),
        " Dicionários medem a associação entre palavras e sentimentos ou emoções, não o que o autor sentiu. ",
        "Não use os resultados para avaliar pessoas (partes, réus, candidatos)."),
    uiOutput(ns("resultados_ui"))
  )
}

mod_sent_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    idioma_atual <- reactive(estado$p_prep$idioma %||% estado$idioma_detectado %||% "pt")

    output$lexico_ui <- renderUI({
      idioma <- idioma_atual()
      tagList(
        selectInput(ns("lexico"), "Dicionário", lexicos_disponiveis(idioma, estado$idioma_detectado)),
        if (idioma == "en" && !is.null(estado$idioma_detectado) && estado$idioma_detectado != "en")
          helpText(class = "text-warning-emphasis",
                   "O Lexicoder (LSD2015) foi ocultado: a detecção automática indica que o corpus não está em inglês."),
        if (idioma == "pt" && !tem_lexiconPT())
          helpText("Instale o pacote lexiconPT para usar OpLexicon e SentiLex."))
    })

    output$info_ui <- renderUI({
      req(input$lexico)
      lx <- CATALOGO_LEXICOS[[input$lexico]]
      div(class = "small mb-3",
        tags$p(class = "mb-1", lx$descricao),
        if (!is.null(lx$escala)) tags$p(class = "mb-1", tags$b("Tipo de léxico: "), lx$escala),
        if (input$lexico == "nrc" && idioma_atual() != "en")
          tags$p(class = "mb-1 text-warning-emphasis",
                 "As palavras deste idioma vêm de tradução automática do inglês; algumas podem estar erradas."),
        if (!is.null(lx$termos)) tagList(
          div(class = "border rounded p-2 bg-light",
            tags$b("Termos de uso: "), lx$termos,
            if (!is.null(lx$url)) tagList(" ", tags$a(href = lx$url, target = "_blank", "Ver página oficial.")),
            checkboxInput(ns("aceite"), "Li e aceito os termos (uso em pesquisa e ensino, sem fins comerciais)", FALSE)),
          helpText("No primeiro uso, o dicionário é baixado da fonte oficial e guardado neste computador.")))
    })

    lematizado <- reactive(isTRUE(estado$p_prep$lema))

    output$sentilex_ui <- renderUI({
      if (lematizado()) {
        helpText("Os textos foram lematizados: será usada a versão de lemas do SentiLex (pacote lexiconPT).")
      } else {
        tagList(
          helpText("Sem lematização, o Lexia usa a versão de formas flexionadas do SentiLex (SentiLex-flex-PT02, licença CC BY), ",
                   "que não vem no pacote lexiconPT. Envie o arquivo uma vez; ele fica guardado neste computador. ",
                   tags$a(href = URL_SENTILEX, target = "_blank", "Baixar o SentiLex-PT 02.")),
          fileInput(ns("arquivo_sentilex"), "SentiLex-flex-PT02.txt (ou o .zip)", accept = c(".txt", ".zip"),
                    buttonLabel = "Procurar…", placeholder = "só na primeira vez"))
      }
    })

    output$grupo_ui <- renderUI({
      selectInput(ns("grupo"), "Comparar por metadado", c("(nenhum)" = "", vars_grupo(estado$prep$corpus)))
    })

    observeEvent(input$calcular, {
      if (is.null(estado$prep)) {
        showNotification("Processe os textos na aba 2.", type = "warning")
        return()
      }
      id_lex <- input$lexico
      if (precisa_termos(id_lex) && !isTRUE(input$aceite)) {
        showNotification("Para usar este dicionário, marque que aceita os termos de uso.", type = "warning")
        return()
      }
      idioma <- idioma_atual()
      det <- estado$idioma_detectado
      if (id_lex %in% LEXICOS_EXIGEM_INGLES_DETECTADO && !is.null(det) && det != "en") {
        showNotification("O Lexicoder só pode ser usado quando o corpus é detectado como inglês.", type = "warning")
        return()
      }
      lem <- lematizado()
      toks_sent <- if (id_lex == "sentilex" && lem && !is.null(estado$prep$tokens_base_lema))
        estado$prep$tokens_base_lema else estado$prep$tokens_base
      res <- tryCatch(
        withProgress(message = "Calculando (no primeiro uso, o dicionário é baixado)…", value = 0.4, {
          lex <- carregar_lexico(id_lex, idioma, input$arquivo_lex, input$arquivo_nrc,
                                 lematizado = lem, arquivo_sentilex = input$arquivo_sentilex)
          nome <- nome_lexico(id_lex, idioma)
          if (id_lex == "sentilex") nome <- paste0(nome, if (lem) " (lemas, texto lematizado)" else " (formas flexionadas)")
          if (id_lex == "lsd") nome <- paste0(nome, if (!identical(input$negacao_lsd, FALSE)) " (com tratamento de negações)" else " (sem tratamento de negações)")
          out <- list(id = id_lex, nome = nome)
          if (!is.null(lex$polaridade)) {
            s <- calcular_sentimento(toks_sent, lex$polaridade, negacao = !identical(input$negacao_lsd, FALSE))
            out$docs <- s$docs
            out$palavras <- s$palavras
            out$tipo <- s$tipo
            if (id_lex == "lsd") out$negacao <- "neg_positivas" %in% names(s$docs)
          }
          if (!is.null(lex$categorias)) {
            out$cat <- calcular_categorias(estado$prep$tokens_base, lex$categorias, lex$modo %||% "contagem",
                                           limiar = if (id_lex == "nrc_eil") input$limiar_eil %||% 0 else 0,
                                           min_palavras = input$min_palavras %||% 10)
          }
          out
        }),
        error = function(e) { avisar_erro("Erro no cálculo", e); NULL })
      if (is.null(res)) return()
      estado$sent <- res
      estado$p_sent <- list(lexico = id_lex, nome_lexico = res$nome, idioma = idioma,
                            citacao = CATALOGO_LEXICOS[[id_lex]]$citacao,
                            grupo = input$grupo %||% "", lematizado = lem, tipo = res$tipo,
                            negacao = if (id_lex == "lsd") !identical(input$negacao_lsd, FALSE) else NULL,
                            limiar = res$cat$limiar, min_palavras = res$cat$min_palavras,
                            arquivo = if (!is.null(input$arquivo_lex)) input$arquivo_lex$name else NULL)
    })

    observeEvent(input$grupo, {
      p <- estado$p_sent
      if (!is.null(p)) { p$grupo <- input$grupo; estado$p_sent <- p }
    })

    output$resultados_ui <- renderUI({
      s <- estado$sent
      if (is.null(s)) {
        return(card(card_body(class = "text-muted",
          "Escolha o dicionário ao lado e clique em ", tags$b("Calcular"), ".")))
      }
      tagList(
        if (!is.null(s$docs)) tagList(
          card(full_screen = TRUE,
               card_header(paste(if (identical(s$tipo, "intensidade")) "Intensidade por documento" else "Polaridade por documento", "·", s$nome)),
               plotOutput(ns("grafico"), height = "480px"),
               card_footer(class = "small text-muted", nota_sentimento(s$tipo, s$negacao))),
          painel_duplo(proporcao = c(7, 5),
            card(full_screen = TRUE, card_header("Resultados por documento"), DT::DTOutput(ns("tabela"))),
            card(full_screen = TRUE, card_header("Palavras que mais pesaram"),
                 plotOutput(ns("palavras"), height = "440px")))),
        if (!is.null(s$cat)) tagList(
          if (length(s$cat$poucas)) div(class = "alert alert-warning small py-2",
            icon("triangle-exclamation"),
            sprintf(" %d de %d documentos têm menos de %d palavras do léxico em ao menos uma dimensão: ",
                    length(s$cat$poucas), nrow(s$cat$docs), as.integer(s$cat$min_palavras)),
            paste(utils::head(s$cat$poucas, 10), collapse = ", "), if (length(s$cat$poucas) > 10) "…",
            ". As médias desses documentos são instáveis; veja as colunas \"(n)\" na tabela e prefira comparar grupos."),
          if (isTRUE(s$cat$limiar > 0)) div(class = "small text-muted mb-2",
            sprintf("Só entraram palavras com intensidade a partir de %s.", format(s$cat$limiar, decimal.mark = ","))),
          card(full_screen = TRUE,
               card_header(paste(if (s$cat$modo == "media") "Intensidade média das palavras encontradas" else "Emoções e categorias (por 100 palavras)", "·", s$nome)),
               plotOutput(ns("grafico_cat"), height = "480px")),
          painel_duplo(proporcao = c(6, 6),
            card(full_screen = TRUE, card_header("Valores por documento"), DT::DTOutput(ns("tabela_cat"))),
            card(full_screen = TRUE, card_header("Palavras que mais pesaram em cada categoria"),
                 plotOutput(ns("palavras_cat"), height = "520px"))))
      )
    })

    output$grafico <- renderPlot({
      req(estado$sent$docs)
      print(g_sent(estado$sent$docs, input$grupo, estado$sent$tipo))
    }, res = 96)

    output$palavras <- renderPlot({
      req(estado$sent$palavras)
      g <- g_palavras_sent(estado$sent$palavras)
      validate(need(!is.null(g), "Nenhuma palavra do dicionário foi encontrada."))
      print(g)
    }, res = 96)

    output$tabela <- DT::renderDT({
      req(estado$sent$docs)
      rot <- rotulos_sentimento(estado$sent$tipo)
      cols <- c("doc_id", "palavras", intersect(names(rot), names(estado$sent$docs)))
      d <- estado$sent$docs[, cols]
      names(d) <- c("Documento", "Palavras", unname(rot[cols[-(1:2)]]))
      tabela_dt(d)
    })

    output$grafico_cat <- renderPlot({
      req(estado$sent$cat)
      print(g_categorias(estado$sent$cat, input$grupo))
    }, res = 96)

    output$palavras_cat <- renderPlot({
      req(estado$sent$cat)
      g <- g_palavras_cat(estado$sent$cat$palavras)
      validate(need(!is.null(g), "Nenhuma palavra do dicionário foi encontrada."))
      print(g)
    }, res = 96)

    output$tabela_cat <- DT::renderDT({
      req(estado$sent$cat)
      cc <- estado$sent$cat
      tabela_dt(cc$docs[, c("doc_id", cc$categorias, cc$colunas_n)])
    })

    tabela_completa <- function() {
      s <- estado$sent
      if (!is.null(s$docs) && !is.null(s$cat)) return(cbind(s$docs, s$cat$docs[c(s$cat$categorias, s$cat$colunas_n)]))
      s$docs %||% s$cat$docs
    }

    output$baixar_png <- downloadHandler(
      filename = function() "lexia_sentimento.png",
      content = function(file) {
        s <- estado$sent
        g <- if (!is.null(s$docs)) g_sent(s$docs, input$grupo, s$tipo) else g_categorias(s$cat, input$grupo)
        ggplot2::ggsave(file, g, width = 10, height = 7, dpi = 200, bg = "white")
      })

    output$baixar_csv <- downloadHandler(
      filename = function() "lexia_sentimento.csv",
      content = function(file) salvar_csv(tabela_completa(), file))
  })
}
