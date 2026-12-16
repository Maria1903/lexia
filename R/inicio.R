# =============================================================
# Lexia: página inicial
# =============================================================

pagina_inicio <- function() {
  passo <- function(n, titulo, texto) {
    tags$li(class = "mb-2", tags$b(paste0(n, ". ", titulo, ": ")), texto)
  }
  div(
    class = "container py-4", style = "max-width: 980px;",
    h1(class = "fw-bold", style = paste0("color:", LEXIA_CORES$primaria), "Lexia"),
    p(class = "lead", "Análise de texto como dado, sem precisar programar."),
    if (rodando_online()) div(class = "alert alert-info small",
      icon("shield-halved"), tags$b(" Privacidade: "), aviso_privacidade_texto()),
    p("O Lexia transforma documentos (decisões judiciais, discursos, notícias, entrevistas, petições) ",
      "em dados que podem ser contados, comparados e modelados. Siga as abas na ordem:"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Como usar"),
           tags$ol(class = "list-unstyled",
             passo(1, "Dados", "carregue planilhas, PDFs, Word, texto colado ou páginas da web."),
             passo(2, "Pré-processamento", "escolha o que limpar: pontuação, palavras vazias, radicais, n-gramas."),
             passo("3–10", "Análises", "rode as que interessam à sua pergunta de pesquisa."),
             passo(11, "Relatório", "baixe um relatório em HTML, Word ou PDF e o script R que reproduz tudo."))),
      card(card_header("O que o Lexia faz"),
           tags$ul(
             tags$li(tags$b("Análise lexical:"), " esparsidade, efeito de cada etapa da limpeza, riqueza lexical, hapax, legibilidade, Zipf, Heaps, colocações, palavras-chave e dispersão."),
             tags$li(tags$b("Frequência e n-gramas:"), " termos e expressões mais usados, com TF-IDF."),
             tags$li(tags$b("Sentimento e emoções:"), " polaridade (OpLexicon, SentiLex, AFINN e outros), 8 emoções do NRC EmoLex ou o seu próprio léxico."),
             tags$li(tags$b("Tópicos:"), " temas latentes com LDA."),
             tags$li(tags$b("Similaridade do cosseno:"), " quais documentos se parecem."),
             tags$li(tags$b("Escalonamento:"), " posição dos textos num eixo (Wordfish e Wordscores)."),
             tags$li(tags$b("Redes:"), " co-ocorrência de palavras, bigramas, documentos semelhantes, menções e hashtags, metadado–termo."),
             tags$li(tags$b("Emojis:"), " ranking, sentimento (Emoji Sentiment Ranking), emoções (EmoTag1200) e comparação com o tom das palavras.")))),
    card(class = "mt-3", card_header("Em breve (versão 2)"),
         p(class = "mb-0", "Leitura de imagens (OCR), STM com metadados e sentimento com modelos de IA (transformers), ",
           "estes dois últimos disponíveis no modo local.")),
    p(class = "text-muted small mt-4",
      "Autoria: ", LEXIA_AUTORIA, ". Versão ", LEXIA_VERSAO, ". ",
      "Os textos enviados ficam apenas na sessão e são descartados quando ela termina.")
  )
}


# ---- v1.6.0: privacidade na versão online -----------------------
aviso_privacidade_texto <- function() {
  paste0("Nesta versão online, os textos que você envia são processados apenas durante a sua sessão. O Lexia não ",
         "os grava de forma permanente, não os compartilha e não os usa para nenhum outro fim; os arquivos temporários ",
         "são descartados pelo servidor. ",
         "Mesmo assim, não envie dados pessoais sensíveis nem documentos sigilosos: para isso, baixe o Lexia e ",
         "use-o no seu computador. Uploads de até ", limite_upload_mb(), " MB por arquivo.")
}

aviso_privacidade_curto <- function() {
  "Versão online: os textos enviados são processados só durante a sua sessão e não são guardados."
}
