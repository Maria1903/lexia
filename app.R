# =============================================================
# Lexia: análise de texto como dado
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
#
# Para rodar:  shiny::runApp()   (com esta pasta como diretório de trabalho)
# =============================================================

library(shiny)
library(bslib)
library(ggplot2)

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

options(shiny.maxRequestSize = limite_upload_mb() * 1024^2)  # 100 MB no computador, 30 MB no servidor

tema <- bs_theme(
  version = 5,
  primary = LEXIA_CORES$primaria,
  secondary = LEXIA_CORES$secundaria,
  info = "#3C7DAA",
  base_font = font_collection("Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  "navbar-bg" = LEXIA_CORES$primaria
)

ui <- page_navbar(
  title = tags$span(tags$strong("Lexia"), tags$small(class = "ms-2 opacity-75", "texto como dado")),
  window_title = "Lexia",
  theme = tema,
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", href = "lexia.css"),
    tags$script(src = "lexia.js")),
  nav_panel("Início", icon = icon("house"), pagina_inicio()),
  nav_panel("1. Dados", icon = icon("database"), mod_dados_ui("dados")),
  nav_panel("2. Pré-processamento", icon = icon("broom"), mod_prep_ui("prep")),
  nav_menu("Análises", icon = icon("chart-column"),
    nav_panel("3. Análise lexical", mod_lexical_ui("lexical")),
    nav_panel("4. Frequência", mod_freq_ui("freq")),
    nav_panel("5. Sentimento", mod_sent_ui("sent")),
    nav_panel("6. Tópicos", mod_topicos_ui("topicos")),
    nav_panel("7. Similaridade", mod_simil_ui("simil")),
    nav_panel("8. Escalonamento", mod_escala_ui("escala")),
    nav_panel("9. Redes", mod_redes_ui("redes")),
    nav_panel("10. Emojis", mod_emojis_ui("emojis"))),
  nav_panel("11. Relatório", icon = icon("file-export"), mod_relatorio_ui("relatorio")),
  footer = tags$footer(class = "text-center text-muted small py-2 border-top",
                       paste0("Lexia v", LEXIA_VERSAO, " · ", LEXIA_AUTORIA, " · Licença GPL-3"),
                       if (nzchar(URL_CODIGO)) tagList(" · ", tags$a(href = URL_CODIGO, target = "_blank", "código-fonte")),
                       if (rodando_online()) tagList(tags$br(), aviso_privacidade_curto()))
)

server <- function(input, output, session) {
  estado <- reactiveValues(
    dados = NULL, idioma_detectado = NULL, prep = NULL, p_prep = NULL,
    freq = NULL, p_freq = NULL, sent = NULL, p_sent = NULL,
    topicos = NULL, p_topicos = NULL, simil = NULL, p_simil = NULL,
    escala = NULL, p_escala = NULL, redes = NULL, p_redes = NULL, emojis = NULL, p_emojis = NULL,
    lexical = NULL, p_lexical = NULL, compostos = character())

  mod_dados_server("dados", estado)
  mod_prep_server("prep", estado)
  mod_lexical_server("lexical", estado)
  mod_freq_server("freq", estado)
  mod_sent_server("sent", estado)
  mod_topicos_server("topicos", estado)
  mod_simil_server("simil", estado)
  mod_escala_server("escala", estado)
  mod_redes_server("redes", estado)
  mod_emojis_server("emojis", estado)
  mod_relatorio_server("relatorio", estado)
}

shinyApp(ui, server)
