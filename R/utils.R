# =============================================================
# Lexia: análise de texto como dado
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
# utils.R: constantes, leitura de dados e funções de apoio
# =============================================================

LEXIA_VERSAO  <- "1.6.0"
LEXIA_AUTORIA <- "Prof.ª Dr.ª Maria do Carmo Soares de Lima"

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

num_ou <- function(x, padrao) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) padrao else x
}

# ---- Idiomas ------------------------------------------------
idiomas_suportados <- c(
  "Português" = "pt", "Inglês" = "en", "Espanhol" = "es",
  "Francês" = "fr", "Italiano" = "it", "Alemão" = "de"
)
snowball_nome <- c(pt = "portuguese", en = "english", es = "spanish",
                   fr = "french", it = "italian", de = "german")

nome_idioma <- function(cod) {
  if (is.null(cod)) return("—")
  i <- match(cod, idiomas_suportados)
  if (is.na(i)) cod else names(idiomas_suportados)[i]
}

detectar_idioma <- function(textos) {
  amostra <- substr(paste(utils::head(textos, 200), collapse = " "), 1, 50000)
  cod <- tryCatch(cld2::detect_language(amostra), error = function(e) NA_character_)
  if (is.na(cod) || !cod %in% idiomas_suportados) "pt" else cod
}

# ---- Ambiente -----------------------------------------------
# v1.6.0: modo servidor. Ativado pela variável de ambiente LEXIA_MODO=servidor
# (configure-a no Connect Cloud ou no Shiny Server) ou detectado no shinyapps.io/Connect.
rodando_online <- function() {
  identical(tolower(Sys.getenv("LEXIA_MODO")), "servidor") ||
    Sys.getenv("R_CONFIG_ACTIVE") %in% c("shinyapps", "rsconnect")
}

# Limite de upload por arquivo: 100 MB no computador; no servidor, 30 MB
# (ajustável pela variável LEXIA_UPLOAD_MB).
limite_upload_mb <- function() {
  padrao <- if (rodando_online()) 30 else 100
  v <- suppressWarnings(as.numeric(Sys.getenv("LEXIA_UPLOAD_MB", "")))
  if (is.na(v) || v <= 0) padrao else v
}

URL_CODIGO <- Sys.getenv("LEXIA_URL_CODIGO", "")   # endereço do repositório (opcional)

tem_latex <- function() {
  nzchar(Sys.which("pdflatex")) ||
    (requireNamespace("tinytex", quietly = TRUE) && tinytex::is_tinytex())
}

tem_lexiconPT <- function() requireNamespace("lexiconPT", quietly = TRUE)

# ---- Mensagens e formatação ---------------------------------
avisar_erro <- function(titulo, e) {
  msg <- conditionMessage(e)
  if (!nzchar(msg)) msg <- "verifique as opções escolhidas."
  shiny::showNotification(paste0(titulo, ": ", msg), type = "error", duration = 12)
}

format_num <- function(x, dig = 0) {
  format(round(x, dig), big.mark = ".", decimal.mark = ",", nsmall = dig, scientific = FALSE)
}

resumir_texto <- function(x, n = 300) {
  x <- gsub("\\s+", " ", x)
  ifelse(nchar(x) > n, paste0(substr(x, 1, n), "…"), x)
}

separar_termos <- function(txt) {
  x <- trimws(unlist(strsplit(txt %||% "", "[,;\n]")))
  x[nzchar(x)]
}

opcoes_dt <- function(pagina = 10) {
  list(pageLength = pagina, scrollX = TRUE, dom = "ftip",
       language = list(url = "https://cdn.datatables.net/plug-ins/1.13.6/i18n/pt-BR.json"))
}

tabela_dt <- function(df, pagina = 10, digitos = 3) {
  dt <- DT::datatable(df, rownames = FALSE, class = "compact stripe hover", options = opcoes_dt(pagina))
  num <- names(df)[vapply(df, function(x) is.numeric(x) && any(x != round(x), na.rm = TRUE), logical(1))]
  if (length(num)) dt <- DT::formatRound(dt, num, digits = digitos, mark = ".", dec.mark = ",")
  dt
}

# ---- Componentes de interface -------------------------------
# Caixa de indicador compacta (ícone à esquerda)
caixa <- function(titulo, valor, icone, tema = "primary") {
  value_box(title = titulo, value = valor, showcase = icon(icone), theme = tema,
            showcase_layout = "left center", class = "lexia-caixa")
}

# Dois painéis lado a lado com divisória arrastável (como no RStudio).
# Dê duplo clique na divisória para voltar à proporção original.
painel_duplo <- function(esquerda, direita, proporcao = c(6, 6)) {
  p <- round(100 * proporcao[1] / sum(proporcao))
  div(class = "lexia-split", `data-inicial` = p,
      div(class = "lexia-pane", style = sprintf("flex: 0 0 calc(%d%% - 6px);", p), esquerda),
      div(class = "lexia-pane", style = sprintf("flex: 0 0 calc(%d%% - 6px);", 100 - p), direita))
}

# CSV com BOM e ponto e vírgula: abre corretamente no Excel em português
salvar_csv <- function(df, arquivo) {
  con <- file(arquivo, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeChar("﻿", con, eos = NULL)
  utils::write.csv2(df, con, row.names = FALSE, na = "")
}

# Metadados que servem para agrupar (entre 2 e 30 valores distintos)
vars_grupo <- function(corp) {
  if (is.null(corp)) return(character())
  dv <- quanteda::docvars(corp)
  if (!ncol(dv)) return(character())
  ok <- vapply(dv, function(x) { u <- length(unique(x)); u >= 2 && u <= 30 }, logical(1))
  names(dv)[ok]
}

# ---- Leitura de dados ---------------------------------------
codificacao <- function(caminho) {
  linhas <- readLines(caminho, warn = FALSE, n = 5000)
  if (all(validUTF8(linhas))) "UTF-8" else "latin1"
}

ler_planilha <- function(caminho, nome) {
  ext <- tolower(tools::file_ext(nome))
  if (ext %in% c("xlsx", "xls")) return(as.data.frame(readxl::read_excel(caminho)))
  enc <- codificacao(caminho)
  primeira <- readLines(caminho, n = 1, warn = FALSE, encoding = enc)
  seps <- c(";", ",", "\t")
  cont <- vapply(seps, function(s) lengths(regmatches(primeira, gregexpr(s, primeira, fixed = TRUE))), numeric(1))
  utils::read.csv(caminho, sep = seps[which.max(cont)],
                  fileEncoding = if (enc == "UTF-8") "UTF-8-BOM" else enc,
                  check.names = FALSE, stringsAsFactors = FALSE)
}

ler_exemplo <- function() ler_planilha("dados/exemplo.csv", "exemplo.csv")

montar_de_planilha <- function(d, col_texto, col_id) {
  if (is.null(d)) stop("Escolha uma planilha.")
  if (is.null(col_texto) || !col_texto %in% names(d)) stop("Escolha a coluna com o texto.")
  col_id <- col_id %||% ""
  id <- if (nzchar(col_id)) as.character(d[[col_id]]) else sprintf("doc%03d", seq_len(nrow(d)))
  meta <- d[, setdiff(names(d), c(col_texto, col_id)), drop = FALSE]
  conflito <- names(meta) %in% c("doc_id", "text")
  names(meta)[conflito] <- paste0(names(meta)[conflito], "_original")
  cbind(data.frame(doc_id = id, text = as.character(d[[col_texto]]), stringsAsFactors = FALSE), meta)
}

ler_txt <- function(caminho) {
  paste(readLines(caminho, warn = FALSE, encoding = codificacao(caminho)), collapse = "\n")
}

ler_arquivos <- function(caminhos, nomes) {
  if (!length(caminhos)) stop("Escolha ao menos um arquivo.")
  textos <- vapply(seq_along(caminhos), function(i) {
    if (tolower(tools::file_ext(nomes[i])) == "txt") return(ler_txt(caminhos[i]))
    x <- tryCatch(readtext::readtext(caminhos[i]), error = function(e) NULL)
    if (is.null(x)) NA_character_ else paste(x$text, collapse = "\n")
  }, character(1))
  falhas <- nomes[is.na(textos)]
  if (length(falhas)) shiny::showNotification(
    paste("Não foi possível ler:", paste(falhas, collapse = ", ")), type = "warning", duration = 10)
  data.frame(doc_id = tools::file_path_sans_ext(nomes), text = textos, arquivo = nomes,
             stringsAsFactors = FALSE)
}

ler_colado <- function(txt, separar = TRUE) {
  if (is.null(txt) || !nzchar(trimws(txt))) stop("Cole algum texto.")
  partes <- if (isTRUE(separar)) unlist(strsplit(txt, "\\n\\s*\\n")) else txt
  partes <- trimws(partes)
  partes <- partes[nzchar(partes)]
  data.frame(doc_id = sprintf("texto%03d", seq_along(partes)), text = partes, stringsAsFactors = FALSE)
}

ler_url <- function(url) {
  pg <- rvest::read_html(url)
  par <- rvest::html_text2(rvest::html_elements(pg, "p"))
  par <- par[nzchar(trimws(par))]
  if (!length(par)) par <- rvest::html_text2(rvest::html_element(pg, "body"))
  paste(par, collapse = "\n\n")
}

ler_urls <- function(txt) {
  urls <- trimws(unlist(strsplit(txt %||% "", "\n")))
  urls <- urls[nzchar(urls)]
  if (!length(urls)) stop("Informe ao menos um endereço.")
  textos <- vapply(urls, function(u) tryCatch(ler_url(u), error = function(e) NA_character_),
                   character(1), USE.NAMES = FALSE)
  falhas <- urls[is.na(textos)]
  if (length(falhas)) shiny::showNotification(
    paste("Não foi possível ler:", paste(falhas, collapse = ", ")), type = "warning", duration = 10)
  data.frame(doc_id = sprintf("pagina%02d", seq_along(urls)), text = textos, url = urls,
             stringsAsFactors = FALSE)
}

# Padroniza o Unicode: acentos compostos (NFC), espaços especiais e
# caracteres invisíveis comuns em textos copiados da web
normalizar_texto <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stringi::stri_trans_nfc(x)
  # remove caracteres invisíveis, mas mantém o ZWJ que une emojis compostos
  x <- stringi::stri_replace_all_regex(x, "[\\p{Cf}&&[^\\x{200D}]]", "")
  x <- stringi::stri_replace_all_regex(x, "\\x{200D}(?!\\p{Extended_Pictographic})", "")
  stringi::stri_replace_all_regex(x, "[\\p{Zs}]", " ")
}

criar_corpus <- function(df) {
  df$doc_id <- make.unique(as.character(df$doc_id))
  df$text <- normalizar_texto(df$text)
  quanteda::corpus(df, docid_field = "doc_id", text_field = "text")
}

# Zera resultados quando os dados ou o pré-processamento mudam
limpar_resultados <- function(estado, tudo = FALSE) {
  if (tudo) { estado$prep <- NULL; estado$p_prep <- NULL; estado$compostos <- character() }
  for (n in c("freq", "sent", "topicos", "simil", "escala", "redes", "emojis", "lexical")) {
    estado[[n]] <- NULL
    estado[[paste0("p_", n)]] <- NULL
  }
}
