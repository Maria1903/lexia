# =============================================================
# Lexia: módulo 3, análise lexical
# =============================================================

MEDIDAS_DOC <- c(
  "Palavras" = "palavras", "Palavras distintas (tipos)" = "tipos", "Frases" = "frases",
  "Palavras por frase" = "palavras_por_frase", "Tamanho médio das palavras (letras)" = "tamanho_medio",
  "Sílabas por palavra" = "silabas_por_palavra", "Proporção de hapax no documento" = "prop_hapax")

MEDIDAS_RIQUEZA <- c(
  "MTLD (recomendada; pouco sensível ao tamanho)" = "MTLD", "MATTR (TTR em janela móvel)" = "MATTR",
  "TTR (tipos / ocorrências)" = "TTR", "Guiraud (R)" = "Guiraud", "Herdan (C)" = "Herdan", "Yule (K)" = "Yule_K")

mod_lexical_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("aviso")),
    layout_columns(col_widths = c(4, 8), fill = FALSE, uiOutput(ns("grupo_ui")),
      div(class = "small text-muted pt-4",
          "As análises usam o resultado da aba 2 (Pré-processamento). Mudou as opções? Clique em Processar de novo.")),
    navset_card_underline(
      nav_panel("Matriz e esparsidade",
        layout_columns(col_widths = c(4, 8),
          card(card_header("Matriz documento-termo"), tableOutput(ns("resumo_matriz")),
               card_footer(class = "small text-muted",
                 "Esparsidade = porcentagem de células com zero. Em textos é comum ficar acima de 90%.")),
          card(full_screen = TRUE, card_header("Curva de esparsidade"),
               plotOutput(ns("curva"), height = "360px"),
               card_footer(class = "small text-muted",
                 "Mostra quanto o vocabulário e a esparsidade caem ao exigir uma frequência mínima maior. Use para escolher o corte na aba 2."))),
        painel_duplo(proporcao = c(5, 7),
          card(full_screen = TRUE, card_header("Esparsidade máxima × termos que restam"), DT::DTOutput(ns("tab_esp")),
               card_footer(class = "small text-muted", "Equivale ao removeSparseTerms do pacote tm. Aplique o valor escolhido na aba 2.")),
          card(full_screen = TRUE, card_header("Efeito de cada etapa da limpeza"),
               plotOutput(ns("etapas"), height = "380px"), DT::DTOutput(ns("tab_etapas"))))),

      nav_panel("Documentos",
        selectInput(ns("var_doc"), "Medida", MEDIDAS_DOC, width = "360px"),
        card(full_screen = TRUE, plotOutput(ns("g_doc"), height = "400px"),
             card_footer(class = "small text-muted",
               "Todas as medidas desta aba usam a mesma base: as palavras do texto original, sem pontuação, números, símbolos e URLs, ",
               "independentemente das opções do pré-processamento. Por isso, Tipos / Palavras pode diferir do TTR da aba Riqueza lexical, ",
               "que segue as opções escolhidas na aba 2.")),
        painel_duplo(proporcao = c(7, 5),
          card(full_screen = TRUE, card_header("Estatísticas por documento"), DT::DTOutput(ns("tab_docs"))),
          card(full_screen = TRUE, card_header("Médias por grupo"), DT::DTOutput(ns("tab_grupo"))))),

      nav_panel("Riqueza lexical",
        layout_columns(col_widths = c(6, 3), fill = FALSE,
          selectInput(ns("var_riq"), "Medida", MEDIDAS_RIQUEZA, width = "100%"),
          numericInput(ns("janela_mattr"), "Janela do MATTR (palavras)", MATTR_JANELA_PADRAO,
                       min = 10, max = 500, step = 5, width = "100%")),
        uiOutput(ns("aviso_mattr")),
        card(full_screen = TRUE, plotOutput(ns("g_riq"), height = "400px"),
             card_footer(class = "small text-muted",
               "Quanto maior, mais variado o vocabulário (exceto Yule K, em que valores maiores indicam MAIS repetição). ",
               "TTR cai naturalmente em textos longos; para comparar textos de tamanhos diferentes, prefira MTLD ou MATTR. ",
               "O MATTR depende da janela: só compare valores calculados com a mesma janela (50 é o padrão).")),
        card(full_screen = TRUE, card_header("Medidas por documento"), DT::DTOutput(ns("tab_riq")))),

      nav_panel("Hapax",
        layout_columns(col_widths = c(5, 7),
          card(card_header("Palavras raras"), tableOutput(ns("tab_hapax")),
               card_footer(class = "small text-muted",
                 "Hapax legomena: palavras que aparecem uma única vez no corpus. Em língua natural costumam ser cerca de metade do vocabulário. ",
                 "Muitos hapax podem indicar erros de digitação, nomes próprios ou vocabulário técnico.")),
          card(full_screen = TRUE, card_header("Quantas palavras aparecem 1, 2, 3… vezes"),
               plotOutput(ns("g_hapax"), height = "320px"))),
        card(card_header("Exemplos de hapax"), uiOutput(ns("exemplos_hapax")))),

      nav_panel("Legibilidade",
        layout_columns(col_widths = c(8, 4), fill = FALSE,
          textInput(ns("abrev_extra"), "Abreviações extras que não encerram frase (separe por vírgula)",
                    placeholder = "ex.: rext, agint, embdecl", width = "100%"),
          div(class = "pt-4", tags$details(tags$summary(class = "small", "Ver a lista padrão"),
            tags$p(class = "small text-muted", paste(paste0(ABREVIACOES_PADRAO, "."), collapse = " "))))),
        card(full_screen = TRUE, plotOutput(ns("g_flesch"), height = "420px"),
             card_footer(class = "small text-muted",
               "Índice de Flesch adaptado ao português (Martins et al., 1996): 75–100 muito fácil; 50–75 fácil; ",
               "25–50 difícil; 0–25 muito difícil. Sílabas contadas por regras de divisão silábica do português, com hiatos ",
               "e ditongos (98% de acerto numa lista de 211 palavras; ver validacao/). Na contagem de frases, o ponto de ",
               "abreviações (Dr., Min., fls., p.) e de iniciais de nomes (Maria C. Santos) não encerra a frase. ",
               "O índice continua sendo uma aproximação.")),
        card(full_screen = TRUE, card_header("Legibilidade por documento"), DT::DTOutput(ns("tab_flesch")))),

      nav_panel("Zipf e Heaps",
        painel_duplo(proporcao = c(6, 6),
          card(full_screen = TRUE, card_header("Lei de Zipf"),
               checkboxInput(ns("zipf_mv"), "Estimar também por máxima verossimilhança (Clauset, Shalizi e Newman, 2009)", FALSE),
               plotOutput(ns("g_zipf"), height = "420px"),
               card_footer(class = "small text-muted",
                 "A frequência de uma palavra é aproximadamente inversa à sua posição no ranking. Inclinação perto de -1 é o padrão da língua natural. ",
                 "A reta contínua é a regressão (MQO) no gráfico log-log: descritiva, dominada pelas palavras raras. ",
                 "A máxima verossimilhança ajusta uma lei de potência às frequências a partir de um limiar xmin (linha pontilhada), escolhido pelo ",
                 "teste de Kolmogorov-Smirnov; α perto de 2 equivale a Zipf s perto de 1 (s = 1/(α − 1)). O ajuste vale só para as palavras acima de xmin.")),
          card(full_screen = TRUE, card_header("Lei de Heaps"), plotOutput(ns("g_heaps"), height = "420px"),
               card_footer(class = "small text-muted",
                 "Crescimento do vocabulário à medida que o corpus aumenta. Curva achatando = corpus saturando: novos textos trazem poucas palavras novas.")))),

      nav_panel("Colocações",
        layout_columns(col_widths = c(3, 3, 3, 3), fill = FALSE,
          checkboxGroupInput(ns("col_tam"), "Tamanho", c("2 palavras" = 2, "3 palavras" = 3), selected = 2:3, inline = TRUE),
          numericInput(ns("col_min"), "Ocorrências mínimas", 3, min = 2),
          div(class = "pt-4", actionButton(ns("col_calc"), "Encontrar colocações", icon = icon("link"), class = "btn-primary")),
          div(class = "pt-4", actionButton(ns("col_unir"), "Unir selecionadas", icon = icon("object-group"), class = "btn-outline-primary"))),
        card(full_screen = TRUE, card_header("Expressões que aparecem juntas mais do que o acaso explicaria"),
             DT::DTOutput(ns("tab_col")),
             card_footer(class = "small text-muted",
               "z: força estatística da associação (acima de 2 = significativa). Selecione linhas e clique em Unir selecionadas: ",
               "na próxima vez que processar, “dano moral” vira o termo único “dano_moral” em todas as análises."))),

      nav_panel("Palavras-chave",
        layout_columns(col_widths = c(3, 3, 3, 3), fill = FALSE,
          uiOutput(ns("kw_var_ui")), uiOutput(ns("kw_alvo_ui")),
          radioButtons(ns("kw_medida"), "Teste", c("Qui-quadrado" = "chi2", "Razão de verossimilhança" = "lr"), inline = TRUE),
          sliderInput(ns("kw_n"), "Termos de cada lado", 5, 40, 20)),
        card(full_screen = TRUE, plotOutput(ns("g_kw"), height = "560px"),
             card_footer(class = "small text-muted",
               "Compara a frequência de cada termo no grupo-alvo com a dos demais documentos. Barras azuis: típicos do alvo; laranja: típicos dos demais.")),
        card(full_screen = TRUE, card_header("Tabela completa"), DT::DTOutput(ns("tab_kw")))),

      nav_panel("Dispersão",
        layout_columns(col_widths = c(8, 4), fill = FALSE,
          textInput(ns("disp_termos"), "Termos (separe por vírgula; aceita expressões e *)",
                    placeholder = "dignidade, dano moral, educa*", width = "100%"),
          div(class = "pt-4", actionButton(ns("disp_calc"), "Mostrar dispersão", icon = icon("grip-lines-vertical"), class = "btn-primary"))),
        card(full_screen = TRUE, plotOutput(ns("g_disp"), height = "560px"),
             card_footer(class = "small text-muted",
               "Cada traço é uma ocorrência, na posição relativa dentro do texto (0% = início, 100% = fim). Mostra até 40 documentos, os que mais usam os termos.")))
    )
  )
}

mod_lexical_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    registrar <- function(nome, valor) {
      l <- isolate(estado$lexical) %||% list()
      l[[nome]] <- valor
      estado$lexical <- l
    }

    pr <- reactive({
      validate(need(estado$prep, "Processe os textos na aba 2 para ver a análise lexical."))
      estado$prep
    })

    output$aviso <- renderUI({
      if (is.null(estado$prep))
        card(card_body(class = "text-muted", "Processe os textos na aba 2 (Pré-processamento) para ver a análise lexical."))
    })

    output$grupo_ui <- renderUI({
      selectInput(ns("grupo"), "Comparar por metadado", c("(nenhum)" = "", vars_grupo(estado$prep$corpus)))
    })

    observeEvent(input$grupo, {
      estado$p_lexical <- list(grupo = input$grupo %||% "")
    }, ignoreNULL = FALSE)

    grupo <- reactive(input$grupo %||% "")

    # ---- Matriz e esparsidade ----
    output$resumo_matriz <- renderTable({
      t <- resumo_matriz(pr()$dfm)
      registrar("matriz", t)
      t
    }, striped = TRUE, width = "100%")

    curva <- reactive(curva_esparsidade(pr()$dfm))

    output$curva <- renderPlot({
      cv <- curva()
      registrar("curva", cv)
      print(g_curva_esparsidade(cv))
    }, res = 96)

    output$tab_esp <- DT::renderDT({
      e <- curva()$por_esp
      tabela_dt(data.frame(`Esparsidade máxima` = paste0(format_num(100 * e$limite, 1), "%"),
                           Termos = e$termos,
                           `Esparsidade resultante` = paste0(format_num(100 * e$esparsidade, 1), "%"),
                           check.names = FALSE), pagina = 12)
    })

    etapas <- reactive({
      validate(need(pr()$etapas, "Processe os textos de novo na aba 2 para ver as etapas."))
      pr()$etapas
    })

    output$etapas <- renderPlot({
      et <- etapas()
      registrar("etapas", et)
      print(g_etapas(et))
    }, res = 96)

    output$tab_etapas <- DT::renderDT({
      et <- etapas()
      et$esparsidade <- paste0(format_num(100 * et$esparsidade, 1), "%")
      names(et) <- c("Etapa", "Ocorrências", "Vocabulário", "Esparsidade")
      DT::datatable(et, rownames = FALSE, class = "compact stripe", options = list(dom = "t", ordering = FALSE))
    })

    # ---- Documentos e legibilidade ----
    abrev_extra <- debounce(reactive(separar_termos(input$abrev_extra)), 1000)
    docs <- reactive({
      withProgress(message = "Calculando estatísticas dos documentos…", value = 0.5, {
        est <- estatisticas_docs(pr()$corpus, c(ABREVIACOES_PADRAO, abrev_extra()))
      })
      d <- cbind(est, quanteda::docvars(pr()$corpus))
      registrar("docs", d)
      d
    })

    output$g_doc <- renderPlot({
      print(g_estatistica(docs(), input$var_doc, names(MEDIDAS_DOC)[MEDIDAS_DOC == input$var_doc], grupo()))
    }, res = 96)

    output$tab_docs <- DT::renderDT({
      d <- docs()[, c("doc_id", unname(MEDIDAS_DOC))]
      names(d) <- c("Documento", names(MEDIDAS_DOC))
      tabela_dt(d)
    })

    output$tab_grupo <- DT::renderDT({
      validate(need(nzchar(grupo()), "Escolha um metadado no alto da página para ver as médias por grupo."))
      d <- docs()
      g <- as.character(d[[grupo()]])
      g[is.na(g)] <- "(sem valor)"
      m <- stats::aggregate(d[, unname(MEDIDAS_DOC)], list(Grupo = g), mean, na.rm = TRUE)
      m$Documentos <- as.integer(table(g)[m$Grupo])
      names(m)[2:(1 + length(MEDIDAS_DOC))] <- names(MEDIDAS_DOC)
      tabela_dt(m, digitos = 2)
    })

    output$g_flesch <- renderPlot({
      g <- g_estatistica(docs(), "flesch", "Índice de Flesch (português)", grupo())
      faixas <- c(25, 50, 75)
      g <- if (nzchar(grupo())) g + geom_hline(yintercept = faixas, linetype = 3, colour = "grey60")
           else g + geom_vline(xintercept = faixas, linetype = 3, colour = "grey60")
      print(g)
    }, res = 96)

    output$tab_flesch <- DT::renderDT({
      d <- docs()[, c("doc_id", "palavras_por_frase", "silabas_por_palavra", "flesch", "nivel_leitura")]
      names(d) <- c("Documento", "Palavras por frase", "Sílabas por palavra", "Flesch", "Nível")
      tabela_dt(d, digitos = 1)
    })

    # ---- Riqueza lexical ----
    janela_mattr <- debounce(reactive(num_ou(input$janela_mattr, MATTR_JANELA_PADRAO)), 800)
    riqueza <- reactive({
      withProgress(message = "Calculando riqueza lexical…", value = 0.5, {
        r <- riqueza_lexical(pr()$tokens_base, janela_mattr())
      })
      d <- cbind(r, quanteda::docvars(pr()$corpus))
      attr(d, "janela_mattr") <- attr(r, "janela_mattr")
      attr(d, "mattr_sem_valor") <- attr(r, "mattr_sem_valor")
      registrar("riqueza", d)
      d
    })

    output$g_riq <- renderPlot({
      d <- riqueza()
      validate(need(any(!is.na(d[[input$var_riq]])), "Os textos são curtos demais para esta medida."))
      rot <- if (input$var_riq == "MATTR") sprintf("MATTR (janela de %d palavras)", attr(d, "janela_mattr"))
             else names(MEDIDAS_RIQUEZA)[MEDIDAS_RIQUEZA == input$var_riq]
      print(g_estatistica(d, input$var_riq, rot, grupo()))
    }, res = 96)

    output$aviso_mattr <- renderUI({
      d <- riqueza()
      n <- attr(d, "mattr_sem_valor") %||% 0
      if (n > 0)
        div(class = "alert alert-warning small py-2",
            sprintf("MATTR não calculado para %d de %d documento(s) com menos de %d palavras (contando stopwords). ",
                    n, nrow(d), attr(d, "janela_mattr")),
            "Reduza a janela para incluí-los, sabendo que valores com janelas diferentes não são comparáveis, ou use o MTLD.")
    })

    output$tab_riq <- DT::renderDT({
      d <- riqueza()[, c("doc_id", "TTR", "Guiraud", "Herdan", "Yule_K", "MATTR", "MTLD")]
      names(d)[c(1, 5, 6)] <- c("Documento", "Yule K", paste0("MATTR (janela ", attr(riqueza(), "janela_mattr"), ")"))
      tabela_dt(d)
    })

    # ---- Hapax ----
    hapax <- reactive({
      h <- resumo_hapax(pr()$tokens_base)
      registrar("hapax", h)
      h
    })

    output$tab_hapax <- renderTable(hapax()$tabela, striped = TRUE, width = "100%")

    output$g_hapax <- renderPlot({
      e <- hapax()$espectro
      e$rot <- ifelse(e$frequencia == "10", "10+", e$frequencia)
      e$rot <- factor(e$rot, levels = e$rot)
      print(ggplot(e, aes(x = rot, y = Freq)) +
        geom_col(fill = LEXIA_CORES$primaria, width = 0.75) +
        labs(x = "Vezes que a palavra aparece no corpus", y = "Número de palavras") + tema_lexia())
    }, res = 96)

    output$exemplos_hapax <- renderUI({
      ex <- hapax()$exemplos
      tags$p(class = "small", style = "column-count: 4;", paste(ex, collapse = " · "))
    })

    # ---- Zipf e Heaps ----
    output$g_zipf <- renderPlot({
      z <- withProgress(message = "Ajustando a lei de Zipf…", value = 0.5,
                        zipf(pr()$tokens_base, mv = isTRUE(input$zipf_mv)))
      if (isTRUE(input$zipf_mv) && is.null(z$mv))
        showNotification("Poucas palavras para a máxima verossimilhança (mínimo de 50 acima do limiar).", type = "warning")
      registrar("zipf", z)
      print(g_zipf(z))
    }, res = 96)

    output$g_heaps <- renderPlot({
      h <- tryCatch(heaps(pr()$tokens_base), error = function(e) validate(need(FALSE, conditionMessage(e))))
      registrar("heaps", h)
      print(g_heaps(h))
    }, res = 96)

    # ---- Colocações ----
    coloc <- reactiveVal(NULL)
    observeEvent(input$col_calc, {
      if (is.null(estado$prep)) { showNotification("Processe os textos na aba 2.", type = "warning"); return() }
      tam <- as.integer(input$col_tam %||% 2)
      if (!length(tam)) tam <- 2L
      res <- tryCatch(
        withProgress(message = "Procurando colocações…", value = 0.5,
          calcular_colocacoes(estado$prep, estado$p_prep, tam, max(2, num_ou(input$col_min, 3)))),
        error = function(e) { avisar_erro("Colocações", e); NULL })
      coloc(res)
      if (!is.null(res)) registrar("colocacoes", res)
    })

    output$tab_col <- DT::renderDT({
      d <- coloc()
      validate(need(d, "Clique em Encontrar colocações."))
      names(d) <- c("Expressão", "Palavras", "Ocorrências", "Lambda", "z")
      DT::formatRound(DT::datatable(d, rownames = FALSE, selection = "multiple", class = "compact stripe hover",
                                    options = opcoes_dt(15)), c("Lambda", "z"), digits = 2, dec.mark = ",")
    })

    observeEvent(input$col_unir, {
      sel <- input$tab_col_rows_selected
      d <- coloc()
      if (is.null(d) || !length(sel)) {
        showNotification("Selecione ao menos uma linha da tabela.", type = "warning")
        return()
      }
      estado$compostos <- unique(c(estado$compostos %||% character(), d$expressao[sel]))
      showNotification(sprintf("%d expressão(ões) serão unidas. Vá à aba 2 e clique em Processar.", length(sel)),
                       type = "message", duration = 8)
    })

    # ---- Palavras-chave ----
    output$kw_var_ui <- renderUI({
      selectInput(ns("kw_var"), "Metadado", vars_grupo(estado$prep$corpus))
    })
    output$kw_alvo_ui <- renderUI({
      req(estado$prep, input$kw_var)
      v <- sort(unique(as.character(quanteda::docvars(estado$prep$corpus, input$kw_var))))
      selectInput(ns("kw_alvo"), "Grupo-alvo", v)
    })

    keyness <- reactive({
      req(input$kw_var, input$kw_alvo)
      validate(need(input$kw_alvo %in% as.character(quanteda::docvars(pr()$dfm, input$kw_var)), ""))
      k <- tryCatch(calcular_keyness(pr()$dfm, input$kw_var, input$kw_alvo, input$kw_medida),
                    error = function(e) validate(need(FALSE, conditionMessage(e))))
      registrar("keyness", list(tabela = k, var = input$kw_var, alvo = input$kw_alvo, medida = input$kw_medida))
      k
    })

    output$g_kw <- renderPlot({
      validate(need(length(vars_grupo(estado$prep$corpus)) > 0, "O corpus precisa de um metadado com 2 a 30 valores (ex.: grupo, partido, tribunal)."))
      print(g_keyness(keyness(), input$kw_alvo, input$kw_n, input$kw_medida))
    }, res = 96)

    output$tab_kw <- DT::renderDT({
      k <- keyness()
      names(k) <- c("Termo", if (input$kw_medida == "lr") "G²" else "χ²", "p",
                    paste("Freq.", input$kw_alvo), "Freq. demais")
      tabela_dt(k)
    })

    # ---- Dispersão ----
    dispersao <- eventReactive(input$disp_calc, {
      termos <- separar_termos(input$disp_termos)
      validate(need(length(termos), "Digite ao menos um termo."))
      tryCatch(calcular_dispersao(pr()$corpus, termos), error = function(e) validate(need(FALSE, conditionMessage(e))))
    })

    output$g_disp <- renderPlot({
      d <- dispersao()
      registrar("dispersao", d)
      print(g_dispersao(d))
    }, res = 96)
  })
}
