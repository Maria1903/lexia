# =============================================================
# Lexia: módulo 8, relatório e exportação
# =============================================================

SECOES <- c(lexical = "Análise lexical", freq = "Frequência de termos", sent = "Sentimento", topicos = "Tópicos",
            simil = "Similaridade do cosseno", escala = "Escalonamento",
            redes = "Redes", emojis = "Emojis")

mod_relatorio_ui <- function(id) {
  ns <- NS(id)
  painel_duplo(
    proporcao = c(6, 6),
    card(
      card_header(icon("file-lines"), " Relatório automático"),
      textInput(ns("titulo"), "Título", "Relatório de análise textual"),
      textInput(ns("responsavel"), "Responsável pela análise", ""),
      radioButtons(ns("formato"), "Formato", c("HTML" = "html", "Word (.docx)" = "docx", "PDF" = "pdf"), inline = TRUE),
      uiOutput(ns("aviso_pdf")),
      uiOutput(ns("secoes_ui")),
      downloadButton(ns("baixar_rel"), "Gerar relatório", class = "btn-primary")
    ),
    card(
      card_header(icon("code"), " Reprodutibilidade"),
      p("Baixe o corpus e um script R que refaz, passo a passo, as análises que você executou no app."),
      downloadButton(ns("baixar_pacote"), "Pacote completo (.zip)", class = "btn-primary mb-2"),
      downloadButton(ns("baixar_script"), "Somente o script R", class = "btn-outline-primary mb-2"),
      downloadButton(ns("baixar_corpus"), "Somente o corpus (CSV)", class = "btn-outline-primary mb-2"),
      tags$hr(),
      tags$h6("Prévia do script"),
      verbatimTextOutput(ns("previa_script"))
    )
  )
}

mod_relatorio_server <- function(id, estado) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$aviso_pdf <- renderUI({
      if (input$formato == "pdf" && !tem_latex())
        div(class = "alert alert-warning small",
            "LaTeX não encontrado neste computador; o relatório sairá em HTML. Para habilitar PDF, rode no R: ",
            tags$code("install.packages('tinytex'); tinytex::install_tinytex()"))
    })

    disponiveis <- reactive({
      tem <- vapply(names(SECOES), function(s) !is.null(estado[[s]]), logical(1))
      SECOES[tem]
    })

    output$secoes_ui <- renderUI({
      d <- disponiveis()
      if (!length(d)) return(helpText("Execute ao menos uma análise para incluí-la no relatório."))
      checkboxGroupInput(ns("secoes"), "Seções", stats::setNames(names(d), d), selected = names(d))
    })

    formato_efetivo <- function() if (input$formato == "pdf" && !tem_latex()) "html" else input$formato

    output$baixar_rel <- downloadHandler(
      filename = function() paste0("relatorio_lexia_", format(Sys.Date(), "%Y%m%d"), ".", formato_efetivo()),
      content = function(file) {
        if (is.null(estado$dados)) stop("Carregue os textos antes de gerar o relatório.")
        fmt <- formato_efetivo()
        tmp <- tempfile("lexia_rel_")
        dir.create(tmp)
        file.copy("relatorio/relatorio.Rmd", tmp)
        saida <- switch(fmt,
          html = rmarkdown::html_document(toc = TRUE, toc_float = TRUE, theme = "flatly"),
          docx = rmarkdown::word_document(toc = TRUE),
          pdf  = rmarkdown::pdf_document(toc = TRUE))
        res <- isolate(reactiveValuesToList(estado))
        withProgress(message = "Gerando o relatório…", value = 0.5, {
          out <- rmarkdown::render(
            file.path(tmp, "relatorio.Rmd"), output_format = saida, output_dir = tmp, quiet = TRUE,
            params = list(titulo = input$titulo, responsavel = input$responsavel,
                          secoes = input$secoes %||% character(), res = res),
            envir = new.env(parent = globalenv()))
          file.copy(out, file, overwrite = TRUE)
        })
      })

    script <- reactive(gerar_script(reactiveValuesToList(estado)))

    output$previa_script <- renderText({
      validate(need(estado$dados, "Carregue os textos para gerar o script."))
      paste(script(), collapse = "\n")
    })

    escrever_script <- function(arquivo) writeLines(enc2utf8(script()), arquivo, useBytes = TRUE)

    output$baixar_script <- downloadHandler(
      filename = function() "analise_lexia.R",
      content = function(file) escrever_script(file))

    output$baixar_corpus <- downloadHandler(
      filename = function() "corpus_lexia.csv",
      content = function(file) salvar_csv(estado$dados, file))

    output$baixar_pacote <- downloadHandler(
      filename = function() paste0("lexia_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      content = function(file) {
        if (is.null(estado$dados)) stop("Carregue os textos primeiro.")
        tmp <- tempfile("lexia_zip_")
        dir.create(tmp)
        arqs <- c(file.path(tmp, "corpus_lexia.csv"), file.path(tmp, "analise_lexia.R"))
        salvar_csv(estado$dados, arqs[1])
        escrever_script(arqs[2])
        tabelas <- list(
          resultado_frequencia = estado$freq,
          resultado_sentimento = estado$sent$docs,
          resultado_topicos_termos = estado$topicos$termos,
          resultado_topicos_documentos = estado$topicos$docs,
          resultado_escalonamento = estado$escala$docs,
          resultado_redes_centralidade = estado$redes$cent,
          resultado_redes_ligacoes = estado$redes$arestas,
          resultado_emojis = estado$emojis$tabela,
          resultado_lexical_documentos = estado$lexical$docs,
          resultado_lexical_riqueza = estado$lexical$riqueza,
          resultado_lexical_etapas = estado$lexical$etapas,
          resultado_colocacoes = estado$lexical$colocacoes,
          resultado_palavras_chave = estado$lexical$keyness$tabela)
        if (!is.null(estado$simil))
          tabelas$resultado_similaridade <- data.frame(documento = rownames(estado$simil), estado$simil, check.names = FALSE)
        for (n in names(tabelas)) {
          if (!is.null(tabelas[[n]])) {
            a <- file.path(tmp, paste0(n, ".csv"))
            salvar_csv(tabelas[[n]], a)
            arqs <- c(arqs, a)
          }
        }
        zip::zipr(file, arqs)
      })
  })
}
