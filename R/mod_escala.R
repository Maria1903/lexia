# =============================================================
# Lexia: módulo 7, escalonamento ideológico (Wordfish / Wordscores)
# =============================================================

mod_escala_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 330,
      radioButtons(ns("metodo"), "Método", c("Wordfish (não supervisionado)" = "wordfish",
                                                 "Wordscores (com textos de referência)" = "wordscores")),
      conditionalPanel("input.metodo == 'wordfish'", ns = ns,
        helpText("O Wordfish estima uma dimensão latente a partir da frequência das palavras. Escolha dois documentos para orientar o eixo: o primeiro ficará à esquerda."),
        uiOutput(ns("wf_docs"))),
      conditionalPanel("input.metodo == 'wordscores'", ns = ns,
        helpText("Escolha textos de referência com posição conhecida (ex.: -1 = esquerda, 1 = direita). O Lexia estima a posição dos demais."),
        uiOutput(ns("ws_refs")),
        uiOutput(ns("ws_valores")),
        radioButtons(ns("resc"), "Reescalonamento", c("Nenhum" = "none", "LBG (Laver, Benoit e Garry)" = "lbg"))),
      actionButton(ns("estimar"), "Estimar posições", icon = icon("arrows-left-right"), class = "btn-primary w-100"),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Gráfico (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Posições (CSV)", class = "btn-outline-primary w-100")
    ),
    card(full_screen = TRUE, card_header("Posição estimada dos documentos"),
         plotOutput(ns("grafico"), height = "560px"),
         card_footer(class = "small text-muted",
           "As linhas mostram o intervalo de 95%. O sentido do eixo é definido por você; a interpretação substantiva (ex.: esquerda-direita) exige validação.")),
    painel_duplo(
      proporcao = c(6, 6),
      card(full_screen = TRUE, card_header("Posições"), DT::DTOutput(ns("tabela"))),
      card(full_screen = TRUE, card_header("Palavras que definem o eixo"), uiOutput(ns("palavras_ui"))))
  )
}

mod_escala_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    docs_validos <- reactive({
      req(estado$prep)
      d <- estado$prep$dfm
      quanteda::docnames(d)[quanteda::ntoken(d) > 0]
    })

    output$wf_docs <- renderUI({
      docs <- docs_validos()
      tagList(
        selectInput(ns("wf_esq"), "Documento à esquerda", docs, selected = docs[1]),
        selectInput(ns("wf_dir"), "Documento à direita", docs, selected = docs[length(docs)]))
    })

    output$ws_refs <- renderUI({
      selectizeInput(ns("refs"), "Textos de referência", docs_validos(), multiple = TRUE,
                     options = list(placeholder = "Escolha ao menos 2"))
    })

    output$ws_valores <- renderUI({
      refs <- input$refs
      req(length(refs) > 0)
      tagList(lapply(seq_along(refs), function(i) {
        numericInput(ns(paste0("ref_", i)), paste("Posição de", refs[i]),
                     value = isolate(input[[paste0("ref_", i)]]) %||% 0, step = 0.5)
      }))
    })

    observeEvent(input$estimar, {
      if (is.null(estado$prep)) {
        showNotification("Processe os textos na aba 2.", type = "warning")
        return()
      }
      refs <- input$refs %||% character()
      vals <- vapply(seq_along(refs), function(i) as.numeric(num_ou(input[[paste0("ref_", i)]], NA_real_)), numeric(1))
      res <- tryCatch(
        withProgress(message = "Estimando posições…", value = 0.4, {
          if (input$metodo == "wordfish") {
            estimar_wordfish(estado$prep$dfm, input$wf_esq, input$wf_dir)
          } else {
            estimar_wordscores(estado$prep$dfm, refs, vals, input$resc)
          }
        }),
        error = function(e) { avisar_erro("Erro no escalonamento", e); NULL })
      if (is.null(res)) return()
      estado$escala <- res
      estado$p_escala <- list(metodo = input$metodo, esq = input$wf_esq, dir = input$wf_dir,
                              refs = refs, valores = vals, resc = input$resc)
    })

    output$grafico <- renderPlot({
      validate(need(estado$escala, "Escolha o método e clique em Estimar posições."))
      print(g_escala(estado$escala$docs, estado$escala$metodo))
    }, res = 96)

    output$tabela <- DT::renderDT({
      req(estado$escala)
      d <- estado$escala$docs[, c("doc_id", "posicao", "ep", "tipo")]
      d <- d[order(d$posicao), ]
      names(d) <- c("Documento", "Posição", "Erro-padrão", "Tipo")
      tabela_dt(d)
    })

    output$palavras_ui <- renderUI({
      req(estado$escala)
      if (estado$escala$metodo == "wordfish") plotOutput(ns("wf_palavras"), height = "460px")
      else DT::DTOutput(ns("ws_palavras"))
    })

    output$wf_palavras <- renderPlot({
      req(estado$escala, estado$escala$metodo == "wordfish")
      print(g_wordfish_palavras(estado$escala$palavras))
    }, res = 96)

    output$ws_palavras <- DT::renderDT({
      req(estado$escala, estado$escala$metodo == "wordscores")
      p <- estado$escala$palavras
      names(p) <- c("Termo", "Escore")
      tabela_dt(p)
    })

    output$baixar_png <- downloadHandler(
      filename = function() paste0("lexia_", estado$escala$metodo, ".png"),
      content = function(file) {
        ggplot2::ggsave(file, g_escala(estado$escala$docs, estado$escala$metodo), width = 10, height = 7, dpi = 200, bg = "white")
      })

    output$baixar_csv <- downloadHandler(
      filename = function() paste0("lexia_", estado$escala$metodo, ".csv"),
      content = function(file) salvar_csv(estado$escala$docs, file))
  })
}
