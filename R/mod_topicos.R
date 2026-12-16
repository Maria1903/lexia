# =============================================================
# Lexia: módulo 5, modelagem de tópicos (LDA)
# =============================================================

mod_topicos_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 300,
      numericInput(ns("k"), "Número de tópicos (k)", 5, min = 2, max = 40),
      radioButtons(ns("metodo"), "Estimador", c("LDA – VEM (mais rápido)" = "VEM",
                                                "LDA – Gibbs (mais estável)" = "Gibbs")),
      sliderInput(ns("n_termos"), "Termos por tópico", 5, 20, 10),
      numericInput(ns("semente"), "Semente (reprodutibilidade)", 1234),
      uiOutput(ns("grupo_ui")),
      actionButton(ns("estimar"), "Estimar tópicos", icon = icon("layer-group"), class = "btn-primary w-100"),
      helpText(class = "mt-2", "STM com metadados: previsto para a versão 2. Por enquanto, compare tópicos por metadado no mapa abaixo."),
      tags$hr(),
      downloadButton(ns("baixar_png"), "Gráfico (PNG)", class = "btn-outline-primary w-100 mb-2"),
      downloadButton(ns("baixar_csv"), "Proporções por documento (CSV)", class = "btn-outline-primary w-100")
    ),
    card(full_screen = TRUE, card_header("Termos mais prováveis em cada tópico"),
         plotOutput(ns("grafico"), height = "620px")),
    painel_duplo(
      proporcao = c(5, 7),
      card(full_screen = TRUE, card_header("Resumo dos tópicos"), DT::DTOutput(ns("rotulos"))),
      card(full_screen = TRUE, card_header("Proporção de cada tópico por documento"), DT::DTOutput(ns("docs")))),
    uiOutput(ns("grupo_card"))
  )
}

mod_topicos_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$grupo_ui <- renderUI({
      selectInput(ns("grupo"), "Comparar por metadado", c("(nenhum)" = "", vars_grupo(estado$prep$corpus)))
    })

    observeEvent(input$estimar, {
      if (is.null(estado$prep)) {
        showNotification("Processe os textos na aba 2.", type = "warning")
        return()
      }
      k <- as.integer(min(40, max(2, num_ou(input$k, 5))))
      res <- tryCatch(
        withProgress(message = "Estimando tópicos (pode levar alguns minutos)…", value = 0.3, {
          estimar_topicos(estado$prep$dfm, k = k, metodo = input$metodo,
                          semente = num_ou(input$semente, 1234), n_termos = input$n_termos)
        }),
        error = function(e) { avisar_erro("Erro na estimação dos tópicos", e); NULL })
      if (is.null(res)) return()
      estado$topicos <- res
      estado$p_topicos <- list(k = k, metodo = input$metodo, semente = num_ou(input$semente, 1234),
                               n_termos = input$n_termos, grupo = input$grupo %||% "")
    })

    observeEvent(input$grupo, {
      p <- estado$p_topicos
      if (!is.null(p)) { p$grupo <- input$grupo; estado$p_topicos <- p }
    })

    output$grafico <- renderPlot({
      validate(need(estado$topicos, "Defina o número de tópicos e clique em Estimar tópicos."))
      print(g_topicos(estado$topicos$termos))
    }, res = 96)

    output$rotulos <- DT::renderDT({
      req(estado$topicos)
      r <- estado$topicos$rotulos
      r$documentos_dominantes <- as.integer(table(factor(estado$topicos$docs$dominante, levels = r$topico)))
      names(r) <- c("Tópico", "Termos principais", "Docs. em que predomina")
      tabela_dt(r)
    })

    output$docs <- DT::renderDT({
      req(estado$topicos)
      tabela_dt(estado$topicos$docs)
    })

    output$grupo_card <- renderUI({
      req(estado$topicos, nzchar(input$grupo %||% ""))
      card(full_screen = TRUE, card_header(paste("Tópicos por", input$grupo)),
           plotOutput(ns("grafico_grupo"), height = "420px"))
    })

    output$grafico_grupo <- renderPlot({
      req(estado$topicos, nzchar(input$grupo %||% ""), input$grupo %in% names(estado$topicos$docvars))
      print(g_topicos_grupo(estado$topicos, input$grupo))
    }, res = 96)

    output$baixar_png <- downloadHandler(
      filename = function() "lexia_topicos.png",
      content = function(file) {
        ggplot2::ggsave(file, g_topicos(estado$topicos$termos), width = 12, height = 8, dpi = 200, bg = "white")
      })

    output$baixar_csv <- downloadHandler(
      filename = function() "lexia_topicos_documentos.csv",
      content = function(file) salvar_csv(cbind(estado$topicos$docs, estado$topicos$docvars), file))
  })
}
