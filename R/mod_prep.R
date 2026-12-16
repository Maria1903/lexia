# =============================================================
# Lexia: módulo 2, pré-processamento
# =============================================================

mod_prep_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      uiOutput(ns("idioma_ui")),
      tags$h6("Limpeza", class = "mt-2"),
      checkboxInput(ns("minusculas"), "Converter para minúsculas", TRUE),
      checkboxInput(ns("rm_pont"), "Remover pontuação", TRUE),
      checkboxInput(ns("rm_num"), "Remover números", TRUE),
      checkboxInput(ns("rm_simb"), "Remover símbolos", TRUE),
      checkboxInput(ns("rm_url"), "Remover endereços web", TRUE),
      checkboxInput(ns("rm_acento"), "Remover acentos", FALSE),
      radioButtons(ns("emojis"), "Emojis", c("Remover" = "remover", "Manter como emojis" = "manter",
                                             "Converter em palavras (😂 → rosto_chorando_de_rir)" = "palavras")),
      tags$h6("Palavras", class = "mt-2"),
      checkboxInput(ns("rm_stop"), "Remover palavras vazias (stopwords)", TRUE),
      textAreaInput(ns("stop_extra"), "Remover também (separe por vírgula; * é curinga)",
                    rows = 3, placeholder = "art, inciso, réu*"),
      radioButtons(ns("reducao"), "Redução das palavras",
                   c("Nenhuma" = "nenhuma", "Radical (stemming)" = "stem", "Lematização (UDPipe)" = "lema")),
      conditionalPanel(sprintf("input['%s'] == 'lema'", ns("reducao")),
        uiOutput(ns("lema_ui"))),
      sliderInput(ns("ngram"), "Tamanho das expressões (n-gramas)", min = 1, max = 3, value = c(1, 1), step = 1),
      numericInput(ns("min_tf"), "Frequência mínima do termo", 2, min = 1),
      numericInput(ns("min_df"), "Mínimo de documentos com o termo", 1, min = 1),
      numericInput(ns("max_esp"), "Esparsidade máxima do termo (0 a 1; 1 = sem corte)", 1, min = 0.5, max = 1, step = 0.01),
      helpText("Ex.: 0,95 remove termos ausentes em mais de 95% dos documentos (como o removeSparseTerms do tm)."),
      uiOutput(ns("compostos_ui")),
      actionButton(ns("processar"), "Processar", icon = icon("gears"), class = "btn-primary w-100")
    ),
    uiOutput(ns("resumo")),
    painel_duplo(
      proporcao = c(5, 7),
      card(full_screen = TRUE, card_header("Termos mais frequentes após o processamento"),
           DT::DTOutput(ns("termos"))),
      card(full_screen = TRUE, card_header("Palavra no contexto (texto original)"),
           layout_columns(col_widths = c(8, 4),
             textInput(ns("kwic_termo"), NULL, placeholder = "Ex.: saúde, dano moral, educa*"),
             numericInput(ns("kwic_jan"), NULL, 6, min = 1, max = 30)),
           DT::DTOutput(ns("kwic")))
    )
  )
}

mod_prep_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {

    output$idioma_ui <- renderUI({
      det <- estado$idioma_detectado
      rot <- if (is.null(det)) "Automático" else paste0("Automático (", nome_idioma(det), ")")
      selectInput(session$ns("idioma"), "Idioma", c(stats::setNames("auto", rot), idiomas_suportados))
    })

    output$lema_ui <- renderUI({
      det <- estado$idioma_detectado %||% "pt"
      idi <- if (is.null(input$idioma) || input$idioma == "auto") det else input$idioma
      div(class = "border rounded p-2 mb-2 small bg-light",
        tags$p(class = "mb-1", "Reduz cada palavra ao seu lema (amou, amava → amar; bonitas → bonito). ",
               "Com lematização, o SentiLex usa a sua versão de lemas; sem ela, a de formas flexionadas."),
        tags$p(class = "mb-1", termos_lematizacao(idi)),
        if (!tem_udpipe()) tags$p(class = "mb-1 text-danger", "Instale o pacote udpipe: install.packages('udpipe')."),
        checkboxInput(session$ns("aceite_lema"), "Li e aceito a licença do modelo", FALSE))
    })

    observeEvent(input$processar, {
      if (is.null(estado$dados)) {
        showNotification("Carregue os textos na aba 1.", type = "warning")
        return()
      }
      idioma <- if (is.null(input$idioma) || input$idioma == "auto") estado$idioma_detectado %||% "pt" else input$idioma
      p <- list(idioma = idioma, minusculas = input$minusculas, rm_pont = input$rm_pont,
                rm_num = input$rm_num, rm_simb = input$rm_simb, rm_url = input$rm_url,
                rm_stop = input$rm_stop, stop_extra = separar_termos(input$stop_extra),
                rm_acento = input$rm_acento, radical = input$reducao == "stem",
                lema = identical(input$reducao, "lema"),
                ngram = as.integer(input$ngram),
                min_tf = as.integer(max(1, num_ou(input$min_tf, 1))),
                min_df = as.integer(max(1, num_ou(input$min_df, 1))),
                emojis = input$emojis %||% "remover",
                max_esp = min(1, max(0.5, num_ou(input$max_esp, 1))),
                compostos = estado$compostos %||% character())
      nomes <- NULL
      if (p$emojis == "palavras") {
        nomes <- tryCatch(obter_nomes_emoji(idioma), error = function(e) { avisar_erro("Nomes dos emojis", e); NULL })
        if (is.null(nomes)) return()
      }
      if (p$lema) {
        if (!tem_udpipe()) { showNotification("Instale o pacote udpipe para lematizar.", type = "warning"); return() }
        if (is.null(MODELOS_LEMA[[idioma]])) { showNotification("Lematização indisponível para este idioma.", type = "warning"); return() }
        if (!isTRUE(input$aceite_lema)) {
          showNotification("Para lematizar, marque que aceita a licença do modelo.", type = "warning"); return()
        }
      }
      res <- tryCatch(
        withProgress(message = "Processando os textos…", value = 0.2, {
          corp <- criar_corpus(estado$dados)
          mapa <- NULL
          if (p$lema) {
            incProgress(0.1, message = "Lematizando (na primeira vez, o modelo é baixado)…")
            mapa <- mapa_lemas(corp, idioma)
          }
          incProgress(0.3, message = "Processando os textos…")
          c(list(corpus = corp),
            do.call(preprocessar, c(list(corp = corp, nomes_emoji = nomes, mapa_lemas = mapa), p)))
        }),
        error = function(e) { avisar_erro("Erro no pré-processamento", e); NULL })
      if (is.null(res)) return()
      limpar_resultados(estado)
      estado$prep <- res
      estado$p_prep <- p
      if (quanteda::nfeat(res$dfm) == 0) {
        showNotification("Nenhum termo restou. Reduza a frequência mínima.", type = "warning")
      } else {
        showNotification("Textos processados. As análises estão liberadas.", type = "message")
      }
    })

    output$compostos_ui <- renderUI({
      cp <- estado$compostos
      if (!length(cp)) return(NULL)
      div(class = "border rounded p-2 mb-2 small",
          tags$b(sprintf("%d express\u00f5es unidas", length(cp))), " (da aba An\u00e1lise lexical): ",
          paste(utils::head(cp, 8), collapse = "; "), if (length(cp) > 8) "\u2026",
          actionLink(session$ns("limpar_compostos"), "Limpar", class = "ms-1"))
    })

    observeEvent(input$limpar_compostos, {
      estado$compostos <- character()
      showNotification("Express\u00f5es removidas. Clique em Processar para aplicar.", type = "message")
    })

    output$resumo <- renderUI({
      pr <- estado$prep
      if (is.null(pr)) {
        return(card(card_body(class = "text-muted",
          "Escolha as opções ao lado e clique em ", tags$b("Processar"), ".")))
      }
      layout_columns(
        fill = FALSE, class = "mb-2",
        caixa("Documentos", format_num(quanteda::ndoc(pr$dfm)), "file-lines", "primary"),
        caixa("Ocorrências", format_num(sum(quanteda::ntoken(pr$dfm))), "hashtag", "secondary"),
        caixa("Vocabulário", format_num(quanteda::nfeat(pr$dfm)), "book", "info"),
        caixa("Idioma", nome_idioma(estado$p_prep$idioma), "language", "light"))
    })

    output$termos <- DT::renderDT({
      req(estado$prep)
      d <- estado$prep$dfm
      validate(need(quanteda::nfeat(d) > 0, "Nenhum termo restou."))
      tf <- quanteda.textstats::textstat_frequency(d, n = 300)
      out <- data.frame(tf$feature, tf$frequency, tf$docfreq)
      names(out) <- c("Termo", "Frequência", "Documentos")
      tabela_dt(out)
    })

    output$kwic <- DT::renderDT({
      req(estado$prep)
      termo <- trimws(input$kwic_termo %||% "")
      req(nzchar(termo))
      toks <- quanteda::tokens(estado$prep$corpus)
      k <- as.data.frame(quanteda::kwic(toks, pattern = quanteda::phrase(termo),
                                        window = num_ou(input$kwic_jan, 6), case_insensitive = TRUE))
      validate(need(nrow(k) > 0, "Termo não encontrado."))
      DT::datatable(
        data.frame(Documento = k$docname, Antes = k$pre, Termo = k$keyword, Depois = k$post),
        rownames = FALSE,
        class = "compact stripe hover",
        options = c(opcoes_dt(), list(columnDefs = list(list(className = "dt-right", targets = 1)))))
    })
  })
}
