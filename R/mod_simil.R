# =============================================================
# Lexia: módulo 6, similaridade do cosseno
# =============================================================

mod_simil_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      checkboxInput(ns("tfidf"), "Ponderar por TF-IDF (recomendado)", TRUE),
      helpText("O TF-IDF reduz o peso de palavras presentes em quase todos os documentos."),
      uiOutput(ns("foco_ui")),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Mapa de calor (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Matriz completa (CSV)", class = "btn-outline-primary w-100")
    ),
    card(full_screen = TRUE, card_header("Similaridade do cosseno entre documentos"),
         plotOutput(ns("grafico"), height = "600px"),
         card_footer(class = "small text-muted",
           "0 = nenhum vocabulário em comum; 1 = mesma distribuição de palavras. O mapa mostra até 40 documentos; a matriz completa está no CSV.")),
    painel_duplo(
      proporcao = c(6, 6),
      card(full_screen = TRUE, card_header("Pares mais parecidos"), DT::DTOutput(ns("pares"))),
      card(full_screen = TRUE, card_header("Documentos mais parecidos com o escolhido"), DT::DTOutput(ns("foco"))))
  )
}

mod_simil_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {

    matriz <- reactive({
      req(estado$prep)
      tryCatch(calcular_similaridade(estado$prep$dfm, tfidf = input$tfidf),
               error = function(e) validate(need(FALSE, conditionMessage(e))))
    })

    output$foco_ui <- renderUI({
      m <- matriz()
      selectInput(session$ns("foco"), "Documento de referência", rownames(m))
    })

    output$grafico <- renderPlot({
      validate(need(estado$prep, "Processe os textos na aba 2."))
      m <- matriz()
      estado$simil <- m  # registra para o relatório e o script
      estado$p_simil <- list(tfidf = input$tfidf)
      print(g_simil(m))
    }, res = 96)

    output$pares <- DT::renderDT({
      p <- utils::head(pares_similares(matriz()), 500)
      names(p) <- c("Documento A", "Documento B", "Similaridade")
      tabela_dt(p)
    })

    output$foco <- DT::renderDT({
      m <- matriz()
      req(input$foco %in% rownames(m))
      v <- sort(m[input$foco, setdiff(colnames(m), input$foco)], decreasing = TRUE)
      tabela_dt(data.frame(Documento = names(v), Similaridade = as.numeric(v)))
    })

    output$baixar_png <- downloadHandler(
      filename = function() "lexia_similaridade.png",
      content = function(file) ggplot2::ggsave(file, g_simil(matriz()), width = 10, height = 9, dpi = 200, bg = "white"))

    output$baixar_csv <- downloadHandler(
      filename = function() "lexia_similaridade.csv",
      content = function(file) salvar_csv(data.frame(documento = rownames(matriz()), matriz(), check.names = FALSE), file))
  })
}
