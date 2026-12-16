# =============================================================
# Lexia: instalação dos pacotes necessários
# Rode este arquivo uma única vez:  source("instalar.R")
# =============================================================

pacotes <- c(
  "shiny", "bslib", "DT", "ggplot2", "rmarkdown", "knitr", "zip", "stringi",
  "quanteda", "quanteda.textstats", "quanteda.textmodels", "quanteda.textplots",
  "topicmodels", "stopwords", "cld2",
  "readtext", "readxl", "rvest", "pdftools", "textdata",
  "igraph", "visNetwork", "lexicon", "jsonlite", "udpipe"
)

faltando <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltando)) install.packages(faltando)

# Dicionários de sentimento em português (OpLexicon e SentiLex)
if (!requireNamespace("lexiconPT", quietly = TRUE)) {
  ok <- tryCatch({ install.packages("lexiconPT"); requireNamespace("lexiconPT", quietly = TRUE) },
                 error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) {
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_github("sillasgonzaga/lexiconPT")
  }
}

# Opcional: relatórios em PDF
#install.packages("tinytex"); tinytex::install_tinytex()

message("Pronto! Para abrir o Lexia: shiny::runApp()")
