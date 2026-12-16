# =============================================================
# Lexia: módulo 1, entrada de dados
# =============================================================

mod_dados_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      width = 340,
      radioButtons(ns("fonte"), "De onde vêm os textos?", choices = c(
        "Exemplo do Lexia" = "exemplo",
        "Planilha (CSV ou Excel)" = "planilha",
        "Arquivos (PDF, DOCX, ODT, TXT)" = "arquivos",
        "Colar texto" = "colar",
        "Páginas da web (URL)" = "url")),
      conditionalPanel("input.fonte == 'exemplo'", ns = ns,
        helpText("Dez discursos fictícios e curtos, com os metadados 'grupo' e 'ano', para conhecer o app.")),
      conditionalPanel("input.fonte == 'planilha'", ns = ns,
        fileInput(ns("planilha"), "Planilha", accept = c(".csv", ".txt", ".xlsx", ".xls"),
                  buttonLabel = "Procurar…", placeholder = "nenhum arquivo"),
        uiOutput(ns("colunas")),
        helpText("Cada linha é um documento. As demais colunas viram metadados (autor, ano, tribunal…).")),
      conditionalPanel("input.fonte == 'arquivos'", ns = ns,
        fileInput(ns("arquivos"), "Arquivos", multiple = TRUE, accept = c(".pdf", ".docx", ".odt", ".txt"),
                  buttonLabel = "Procurar…", placeholder = "nenhum arquivo"),
        helpText("Cada arquivo é um documento. PDFs escaneados (imagem) dependerão do OCR da versão 2.")),
      conditionalPanel("input.fonte == 'colar'", ns = ns,
        textAreaInput(ns("colado"), "Texto", rows = 10, placeholder = "Cole aqui…"),
        checkboxInput(ns("separar"), "Cada parágrafo separado por linha em branco é um documento", TRUE)),
      conditionalPanel("input.fonte == 'url'", ns = ns,
        textAreaInput(ns("urls"), "Endereços (um por linha)", rows = 6, placeholder = "https://…"),
        helpText("O Lexia extrai os parágrafos de cada página. Sites com login ou montados por JavaScript podem não funcionar.")),
      actionButton(ns("carregar"), "Carregar textos", icon = icon("upload"), class = "btn-primary w-100"),
      tags$hr(),
      tags$p(class = "small text-muted", icon("image"), " Leitura de imagens (OCR): prevista para a versão 2.")
    ),
    uiOutput(ns("resumo")),
    card(full_screen = TRUE, card_header("Prévia do corpus"), DT::DTOutput(ns("previa")))
  )
}

mod_dados_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    planilha <- reactive({
      req(input$planilha)
      tryCatch(ler_planilha(input$planilha$datapath, input$planilha$name),
               error = function(e) { avisar_erro("Não foi possível ler a planilha", e); NULL })
    })

    output$colunas <- renderUI({
      df <- planilha()
      req(df)
      cols <- names(df)
      tam <- vapply(df, function(x) mean(nchar(as.character(x)), na.rm = TRUE), numeric(1))
      tagList(
        selectInput(ns("col_texto"), "Coluna com o texto", cols, selected = cols[which.max(tam)]),
        selectInput(ns("col_id"), "Coluna identificadora (opcional)", c("(numerar automaticamente)" = "", cols)))
    })

    observeEvent(input$carregar, {
      df <- tryCatch(
        withProgress(message = "Lendo os textos…", value = 0.3, {
          switch(input$fonte,
            exemplo  = ler_exemplo(),
            planilha = {
              if (is.null(input$planilha)) stop("escolha uma planilha.")
              montar_de_planilha(planilha(), input$col_texto, input$col_id)
            },
            arquivos = {
              if (is.null(input$arquivos)) stop("escolha ao menos um arquivo.")
              ler_arquivos(input$arquivos$datapath, input$arquivos$name)
            },
            colar = ler_colado(input$colado, input$separar),
            url   = ler_urls(input$urls))
        }),
        error = function(e) { avisar_erro("Não foi possível carregar os textos", e); NULL })
      if (is.null(df)) return()

      df <- df[!is.na(df$text) & nzchar(trimws(df$text)), , drop = FALSE]
      if (!nrow(df)) {
        showNotification("Nenhum texto encontrado.", type = "warning")
        return()
      }
      df$doc_id <- make.unique(as.character(df$doc_id))
      rownames(df) <- NULL
      limpar_resultados(estado, tudo = TRUE)
      estado$dados <- df
      estado$idioma_detectado <- detectar_idioma(df$text)
      showNotification(sprintf("%d documento(s) carregado(s). Siga para o pré-processamento.", nrow(df)),
                       type = "message")
    })

    output$resumo <- renderUI({
      df <- estado$dados
      if (is.null(df)) {
        return(card(card_body(class = "text-muted",
          "Escolha a origem dos textos ao lado e clique em ", tags$b("Carregar textos"), ".")))
      }
      palavras <- sum(lengths(strsplit(df$text, "\\s+")))
      meta <- setdiff(names(df), c("doc_id", "text"))
      layout_columns(
        fill = FALSE, class = "mb-2",
        caixa("Documentos", format_num(nrow(df)), "file-lines", "primary"),
        caixa("Palavras (aprox.)", format_num(palavras), "font", "secondary"),
        caixa("Idioma detectado", nome_idioma(estado$idioma_detectado), "language", "info"),
        caixa("Metadados", if (length(meta)) paste(meta, collapse = ", ") else "nenhum", "tags", "light"))
    })

    output$previa <- DT::renderDT({
      df <- estado$dados
      req(df)
      df$text <- resumir_texto(df$text, 300)
      tabela_dt(df)
    })
  })
}
