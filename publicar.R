# =============================================================
# Lexia: preparo para publicação online (Posit Connect Cloud)
# Rode este arquivo no SEU computador, com esta pasta como
# diretório de trabalho, DEPOIS de rodar instalar.R:
#     source("publicar.R")
# Ele gera o manifest.json, que diz ao servidor quais pacotes
# (e versões) instalar. Envie o manifest.json para o GitHub
# junto com os demais arquivos.
# =============================================================

if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")

# Confere se todos os pacotes do app estão instalados
pacotes <- c("shiny", "bslib", "DT", "ggplot2", "rmarkdown", "knitr", "zip", "stringi",
             "quanteda", "quanteda.textstats", "quanteda.textmodels", "quanteda.textplots",
             "topicmodels", "stopwords", "cld2", "readtext", "readxl", "rvest", "pdftools",
             "textdata", "igraph", "visNetwork", "lexicon", "jsonlite", "udpipe", "lexiconPT")
faltando <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltando)) stop("Instale antes (rode instalar.R): ", paste(faltando, collapse = ", "))

rsconnect::writeManifest(appPrimaryDoc = "app.R")
message("Pronto: manifest.json criado em ", normalizePath("manifest.json"),
        "\nEnvie-o ao GitHub e publique pelo Connect Cloud (veja PUBLICAR.md).")
