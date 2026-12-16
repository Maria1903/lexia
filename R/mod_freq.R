# =============================================================
# Lexia: módulo 3, frequência e n-gramas
# v1.5.5: TF-IDF somado (rótulo e nota), TF-IDF por documento e
#         TF-IDF entre grupos na comparação por metadado
# =============================================================

mod_freq_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      sliderInput(ns("n"), "Quantos termos mostrar", 5, 100, 25, step = 5),
      radioButtons(ns("medida"), "Medida", c("Contagem simples" = "contagem",
                                             "TF-IDF somado (ou entre grupos)" = "tfidf",
                                             "TF-IDF por documento (termos característicos)" = "tfidf_doc")),
      conditionalPanel(sprintf("input['%s'] != 'tfidf_doc'", ns("medida")),
        radioButtons(ns("visual"), "Visualização", c("Barras" = "barras", "Nuvem de palavras" = "nuvem")),
        uiOutput(ns("grupo_ui"))),
      conditionalPanel(sprintf("input['%s'] == 'tfidf_doc'", ns("medida")),
        uiOutput(ns("docs_ui"))),
      helpText("Para ver expressões de 2 ou 3 palavras, ajuste os n-gramas no pré-processamento."),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Gráfico (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Tabela (CSV)", class = "btn-outline-primary w-100")
    ),
    card(full_screen = TRUE, card_header("Frequência de termos"), plotOutput(ns("grafico"), height = "560px"),
         card_footer(class = "small text-muted", textOutput(ns("nota")))),
    card(full_screen = TRUE, card_header("Tabela"), DT::DTOutput(ns("tabela")))
  )
}

mod_freq_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {

    output$grupo_ui <- renderUI({
      selectInput(session$ns("grupo"), "Comparar por metadado",
                  c("(nenhum)" = "", vars_grupo(estado$prep$corpus)))
    })

    output$docs_ui <- renderUI({
      req(estado$prep)
      dn <- quanteda::docnames(estado$prep$dfm)
      selectizeInput(session$ns("docs"), "Documentos no gráfico (até 12)", dn,
                     selected = utils::head(dn, 4), multiple = TRUE, options = list(maxItems = 12))
    })

    modo <- reactive(input$medida %||% "contagem")
    grupo <- reactive(if (modo() == "tfidf_doc") "" else input$grupo %||% "")

    tabela <- reactive({
      req(estado$prep)
      d <- estado$prep$dfm
      validate(need(quanteda::nfeat(d) > 0, "Nenhum termo disponível. Ajuste o pré-processamento."))
      calcular_frequencia(d, n = input$n, grupo = grupo(), modo = modo())
    })

    observe({
      estado$freq <- tabela()
      estado$p_freq <- list(n = input$n, tfidf = modo() != "contagem", modo = modo(), grupo = grupo())
    })

    rotulo_medida <- reactive(rotulo_freq(modo(), grupo()))

    output$nota <- renderText({
      ng <- if (nzchar(grupo())) length(unique(tabela()$grupo)) else NA
      nota_freq(modo(), grupo(), ng)
    })

    dados_grafico <- reactive({
      tf <- tabela()
      if (modo() == "tfidf_doc") {
        sel <- input$docs %||% utils::head(unique(tf$grupo), 4)
        tf <- tf[tf$grupo %in% sel, , drop = FALSE]
        validate(need(nrow(tf) > 0, "Escolha ao menos um documento."))
      }
      tf
    })

    usar_nuvem <- reactive(modo() != "tfidf_doc" && identical(input$visual, "nuvem"))

    output$grafico <- renderPlot({
      if (is.null(estado$prep)) {
        validate(need(FALSE, "Processe os textos na aba 2 para ver as frequências."))
      }
      if (usar_nuvem()) {
        desenhar_nuvem(estado$prep$dfm, input$n, modo() == "tfidf")
      } else {
        print(g_freq(dados_grafico(), rotulo_medida()))
      }
    }, res = 96)

    output$tabela <- DT::renderDT({
      tf <- tabela()
      col_docs <- switch(modo(), tfidf_doc = "Documentos do corpus com o termo",
                         tfidf = if (nzchar(grupo())) "Documentos do grupo com o termo" else "Documentos",
                         "Documentos")
      names(tf) <- c("Termo", rotulo_medida(), col_docs, if (modo() == "tfidf_doc") "Documento" else "Grupo")
      tabela_dt(tf)
    })

    output$baixar_png <- downloadHandler(
      filename = function() paste0("lexia_frequencia_", if (usar_nuvem()) "nuvem" else "barras", ".png"),
      content = function(file) {
        if (usar_nuvem()) {
          grDevices::png(file, width = 2000, height = 1600, res = 220)
          desenhar_nuvem(estado$prep$dfm, input$n, modo() == "tfidf")
          grDevices::dev.off()
        } else {
          ggplot2::ggsave(file, g_freq(dados_grafico(), rotulo_medida()), width = 10, height = 7, dpi = 200, bg = "white")
        }
      })

    output$baixar_csv <- downloadHandler(
      filename = function() paste0("lexia_frequencia_", modo(), ".csv"),
      content = function(file) salvar_csv(tabela(), file))
  })
}
