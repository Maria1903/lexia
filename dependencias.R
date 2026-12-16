# =============================================================
# Lexia: lista de pacotes para a publicação online
# Este arquivo nunca é executado. Ele existe para que o
# rsconnect::writeManifest() e o renv encontrem os pacotes que o
# app carrega só quando precisa (requireNamespace).
# =============================================================
if (FALSE) {
  library(shiny); library(bslib); library(DT); library(ggplot2)
  library(rmarkdown); library(knitr); library(zip); library(stringi)
  library(quanteda); library(quanteda.textstats); library(quanteda.textmodels); library(quanteda.textplots)
  library(topicmodels); library(stopwords); library(cld2)
  library(readtext); library(readxl); library(rvest); library(pdftools); library(textdata)
  library(igraph); library(visNetwork); library(lexicon); library(jsonlite); library(udpipe)
  library(lexiconPT); library(Matrix); library(htmltools)
}
