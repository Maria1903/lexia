# =============================================================
# Lexia 1.5.2: validação da contagem de sílabas e de frases
# Rode com a pasta "lexia" como diretório de trabalho:
#   source("validacao/validar_silabas.R")
# Precisa apenas do pacote stringi (já instalado com o Lexia).
# =============================================================
source("R/lexical.R", encoding = "UTF-8")   # contar_silabas(), proteger_abreviacoes()

# ---- 1. Lista de referência (211 palavras anotadas à mão) ----------
ref <- utils::read.csv2("validacao/palavras_referencia.csv", encoding = "UTF-8", stringsAsFactors = FALSE)
ref$lexia <- contar_silabas(ref$palavra)
cat(sprintf("Lista de referência: %d palavras | acerto %.1f%% | erro médio %+.3f sílaba/palavra\n",
            nrow(ref), 100 * mean(ref$lexia == ref$silabas), mean(ref$lexia - ref$silabas)))
cat("Palavras em que o Lexia erra:\n")
print(ref[ref$lexia != ref$silabas, c("palavra", "silabas", "lexia")], row.names = FALSE)

# ---- 2. Gerar uma amostra do SEU corpus para contar à mão ----------
# arquivo: planilha CSV do corpus; coluna: nome da coluna com os textos.
gerar_amostra <- function(arquivo, coluna, n = 300, semente = 2026,
                          saida = "validacao/amostra_para_contar.csv") {
  l1 <- readLines(arquivo, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- if (lengths(regmatches(l1, gregexpr(";", l1))) > lengths(regmatches(l1, gregexpr(",", l1)))) ";" else ","
  d <- utils::read.csv(arquivo, sep = sep, encoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
  pal <- unlist(stringi::stri_extract_all_words(d[[coluna]]), use.names = FALSE)
  pal <- tolower(pal[!is.na(pal) & stringi::stri_detect_regex(pal, "^\\p{L}+$")])
  set.seed(semente)
  am <- sample(pal, min(n, length(pal)))  # sorteio de ocorrências: palavras frequentes pesam mais, como no Flesch
  utils::write.csv2(data.frame(palavra = am, silabas_manual = NA_integer_), saida,
                    row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cat("Amostra salva em", saida, "- preencha a coluna silabas_manual (Excel ou LibreOffice) e salve.\n")
}

# ---- 3. Avaliar a amostra preenchida --------------------------------
avaliar_amostra <- function(arquivo = "validacao/amostra_para_contar.csv") {
  a <- utils::read.csv2(arquivo, encoding = "UTF-8", stringsAsFactors = FALSE)
  a <- a[!is.na(a$silabas_manual), ]
  a$lexia <- contar_silabas(a$palavra)
  vies <- mean(a$lexia) - mean(a$silabas_manual)
  cat(sprintf("Amostra: %d palavras | acerto %.1f%% | viés %+.3f sílaba/palavra\n",
              nrow(a), 100 * mean(a$lexia == a$silabas_manual), vies))
  cat(sprintf("Efeito no Flesch: %+.1f pontos (positivo = texto parece mais fácil do que é)\n", -84.6 * vies))
  invisible(a[a$lexia != a$silabas_manual, ])
}

# ---- 4. Conferência rápida das abreviações --------------------------
frases <- c("O Min. Gilmar Mendes votou. O Dr. João saiu.", "Rel. Min. Luiz Fux. Ver fls. 23 e p. 10.",
            "Livros, revistas etc. Depois saímos.")
for (f in frases) cat(sprintf("%d frase(s) sem proteção | %d com proteção | %s\n",
  length(stringi::stri_split_boundaries(f, type = "sentence")[[1]]),
  length(stringi::stri_split_boundaries(proteger_abreviacoes(f), type = "sentence")[[1]]), f))

# Exemplo de uso com o seu corpus:
# gerar_amostra("dados/exemplo.csv", "text")
# ... preencha validacao/amostra_para_contar.csv ...
# avaliar_amostra()
