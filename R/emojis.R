# =============================================================
# Lexia: emojis (extração, nomes, sentimento e emoções)
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
#
# Fontes:
# - Emoji Sentiment Ranking 1.0 (Kralj Novak et al., 2015), CC BY-SA 4.0
#   (via pacote lexicon, ou baixado do repositório CLARIN.SI)
# - Nomes oficiais dos emojis: Unicode CLDR (licença Unicode)
# - EmoTag1200 (Shoeb e de Melo, 2020): o usuário envia o arquivo,
#   pois a licença não está declarada na página do repositório.
# =============================================================

PICTO <- "[\\p{Extended_Pictographic}\\p{Regional_Indicator}]"
URL_ESR_CSV <- "https://www.clarin.si/repository/xmlui/bitstream/handle/11356/1048/Emoji_Sentiment_Data_v1.0.csv"
URL_ESR_PAGINA <- "http://hdl.handle.net/11356/1048"
URL_EMOTAG <- "https://github.com/abushoeb/emotag"
url_cldr <- function(lang) {
  sprintf("https://raw.githubusercontent.com/unicode-org/cldr-json/main/cldr-json/cldr-annotations-full/annotations/%s/annotations.json", lang)
}

CITA_ESR <- "Kralj Novak, P.; Smailović, J.; Sluban, B.; Mozetič, I. (2015). Sentiment of emojis. PLoS ONE, 10(12), e0144296."
CITA_EMOTAG <- "Shoeb, A. A. M.; de Melo, G. (2020). EmoTag1200: Understanding the association between emojis and emotions. EMNLP, 8957-8967."
CITA_CLDR <- "Unicode Consortium. Common Locale Data Repository (CLDR), anotações de emojis."

# Chave para comparar emojis: sem seletores de variação e sem tons de pele
chave_emoji <- function(x) stringi::stri_replace_all_regex(x, "[\\x{FE0E}\\x{FE0F}\\x{1F3FB}-\\x{1F3FF}]", "")

codigo_emoji <- function(x) vapply(x, function(e) paste(sprintf("U+%04X", utf8ToInt(e)), collapse = " "), "", USE.NAMES = FALSE)

extrair_emojis <- function(txt) {
  lapply(stringi::stri_split_boundaries(txt, type = "character"), function(g) g[stringi::stri_detect_regex(g, PICTO)])
}

# Converte "<f0><9f><98><82>" (formato do pacote lexicon) em caractere
bytes_para_texto <- function(b) {
  vapply(b, function(x) {
    partes <- regmatches(x, gregexpr("<[0-9a-fA-F]{2}>|.", x))[[1]]
    hex <- grepl("^<[0-9a-fA-F]{2}>$", partes)
    v <- integer(length(partes))
    v[hex] <- strtoi(substr(partes[hex], 2, 3), 16L)
    v[!hex] <- vapply(partes[!hex], function(p) utf8ToInt(p)[1], 1L)
    s <- rawToChar(as.raw(v))
    Encoding(s) <- "UTF-8"
    s
  }, "", USE.NAMES = FALSE)
}

# ---- Dicionários --------------------------------------------
obter_sentimento_emoji <- function() {
  if (requireNamespace("lexicon", quietly = TRUE)) {
    x <- dados_pacote("emojis_sentiment", "lexicon")
    return(data.frame(emoji = bytes_para_texto(x$byte), nome = x$name,
                      sentimento = as.numeric(x$sentiment), ocorrencias = as.numeric(x$frequency),
                      stringsAsFactors = FALSE))
  }
  f <- file.path(pasta_cache("emoji"), "Emoji_Sentiment_Data_v1.0.csv")
  if (!file.exists(f)) {
    tryCatch(utils::download.file(URL_ESR_CSV, f, mode = "wb", quiet = TRUE), error = function(e) NULL)
    if (!file.exists(f) || file.size(f) < 10000) {
      unlink(f)
      stop("instale o pacote lexicon (install.packages('lexicon')) para usar o Emoji Sentiment Ranking.")
    }
  }
  x <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
  n <- as.numeric(x[[3]])
  neg <- as.numeric(x[[5]])
  pos <- as.numeric(x[[7]])
  data.frame(emoji = x[[1]], nome = tolower(x[[8]]),
             sentimento = (pos + 1) / (n + 3) - (neg + 1) / (n + 3), ocorrencias = n,
             stringsAsFactors = FALSE)
}

obter_nomes_emoji <- function(idioma = "pt") {
  f <- file.path(pasta_cache("emoji"), paste0("cldr_", idioma, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  nomes <- tryCatch({
    tmp <- tempfile(fileext = ".json")
    utils::download.file(url_cldr(idioma), tmp, quiet = TRUE, mode = "wb")
    a <- jsonlite::fromJSON(tmp, simplifyVector = FALSE)$annotations$annotations
    v <- vapply(a, function(x) if (length(x$tts)) as.character(x$tts[[1]]) else NA_character_, "")
    v[!is.na(v)]
  }, error = function(e) NULL)
  if (length(nomes)) {
    names(nomes) <- chave_emoji(names(nomes))
    nomes <- nomes[!duplicated(names(nomes))]
    saveRDS(nomes, f)
    return(nomes)
  }
  s <- tryCatch(obter_sentimento_emoji(), error = function(e) NULL)
  if (!is.null(s)) {
    shiny::showNotification("Nomes em português indisponíveis; usando os nomes em inglês.", type = "warning")
    v <- stats::setNames(tolower(s$nome), chave_emoji(s$emoji))
    return(v[!duplicated(names(v))])
  }
  stop("não foi possível obter os nomes dos emojis (verifique a conexão).")
}

ler_emotag <- function(arquivo) {
  x <- ler_planilha(arquivo$datapath, arquivo$name)
  nm <- tolower(trimws(names(x)))
  cols <- match(EMOCOES_NRC, nm)
  if (anyNA(cols)) stop("o arquivo precisa ter colunas com as 8 emoções em inglês (anger, anticipation, disgust, fear, joy, sadness, surprise, trust).")
  frac <- vapply(x, function(v) mean(stringi::stri_detect_regex(as.character(v), PICTO), na.rm = TRUE), 1)
  frac[is.na(frac)] <- 0
  if (max(frac) > 0.5) {
    emo <- as.character(x[[which.max(frac)]])
  } else {
    eh_cod <- vapply(x, function(v) mean(grepl("^(U\\+)?[0-9A-Fa-f]{4,6}([ _-](U\\+)?[0-9A-Fa-f]{4,6})*$", as.character(v))), 1)
    cc <- which(eh_cod > 0.5)[1]
    if (is.na(cc)) stop("não encontrei a coluna com os emojis.")
    emo <- vapply(strsplit(gsub("U\\+", "", as.character(x[[cc]])), "[ _-]"),
                  function(h) intToUtf8(strtoi(h, 16L)), "")
  }
  do.call(rbind, lapply(seq_along(EMOCOES_NRC), function(i)
    data.frame(emoji = emo, categoria = EMOCOES_NRC[i], peso = suppressWarnings(as.numeric(x[[cols[i]]])),
               stringsAsFactors = FALSE)))
}

# ---- Conversão para palavras (pré-processamento) ---------------
emojis_para_palavras <- function(txt, nomes) {
  vapply(stringi::stri_split_boundaries(txt, type = "character"), function(g) {
    e <- stringi::stri_detect_regex(g, PICTO)
    if (any(e)) {
      nm <- nomes[chave_emoji(g[e])]
      nm[is.na(nm)] <- "emoji"
      g[e] <- paste0(" ", gsub("\\s+", "_", trimws(nm)), " ")
    }
    paste(g, collapse = "")
  }, "")
}

# ---- Análise -----------------------------------------------------
media_por_doc <- function(lista, w) {
  vapply(lista, function(l) {
    v <- w[chave_emoji(l)]
    v <- v[!is.na(v)]
    if (length(v)) mean(v) else NA_real_
  }, 1)
}

analisar_emojis <- function(corp, agrupar_tons = TRUE, sent_dic = NULL, emotag = NULL, nomes = NULL) {
  lista <- extrair_emojis(as.character(corp))
  if (agrupar_tons) lista <- lapply(lista, function(x) { x <- chave_emoji(x); x[nzchar(x)] })
  n <- lengths(lista)
  if (!sum(n)) stop("nenhum emoji foi encontrado nos textos.")
  freq <- sort(table(unlist(lista)), decreasing = TRUE)
  ndoc <- table(unlist(lapply(lista, unique)))
  em <- names(freq)
  ch <- chave_emoji(em)
  tab <- data.frame(emoji = em, nome = if (length(nomes)) unname(nomes[ch]) else NA_character_,
                    codigo = codigo_emoji(em), ocorrencias = as.integer(freq),
                    documentos = as.integer(ndoc[em]), stringsAsFactors = FALSE)
  tab$nome[is.na(tab$nome)] <- tab$codigo[is.na(tab$nome)]
  docs <- data.frame(doc_id = quanteda::docnames(corp), n_emojis = n, stringsAsFactors = FALSE)

  if (!is.null(sent_dic)) {
    w <- stats::setNames(sent_dic$sentimento, chave_emoji(sent_dic$emoji))
    w <- w[!duplicated(names(w))]
    tab$sentimento <- unname(w[ch])
    docs$sent_emoji <- media_por_doc(lista, w)
    docs$emojis_com_escore <- vapply(lista, function(l) sum(!is.na(w[chave_emoji(l)])), 1)
  }

  cat_res <- NULL
  if (!is.null(emotag)) {
    emotag$chave <- chave_emoji(emotag$emoji)
    cats <- intersect(names(TRAD_CAT), unique(emotag$categoria))
    pesos <- lapply(cats, function(k) {
      sub <- emotag[emotag$categoria == k & !is.na(emotag$peso), ]
      tapply(sub$peso, sub$chave, mean)
    })
    vals <- do.call(cbind, lapply(pesos, function(w) media_por_doc(lista, w)))
    colnames(vals) <- rotulo_cat(cats)
    if (all(is.na(vals))) stop("nenhum emoji do corpus consta do arquivo EmoTag1200.")
    pal <- do.call(rbind, lapply(seq_along(cats), function(i) {
      p <- pesos[[i]][ch]
      ok <- !is.na(p)
      if (!any(ok)) return(NULL)
      d <- data.frame(categoria = rotulo_cat(cats[i]), termo = tab$nome[ok], ocorrencias = tab$ocorrencias[ok],
                      contribuicao = tab$ocorrencias[ok] * as.numeric(p[ok]), stringsAsFactors = FALSE)
      utils::head(d[order(-d$contribuicao), ], 10)
    }))
    cd <- cbind(data.frame(doc_id = docs$doc_id, stringsAsFactors = FALSE),
                as.data.frame(vals, check.names = FALSE), quanteda::docvars(corp))
    cat_res <- list(docs = cd, palavras = pal, categorias = rotulo_cat(cats), modo = "media")
  }

  list(tabela = tab, docs = cbind(docs, quanteda::docvars(corp)), cat = cat_res,
       total = sum(n), com_emoji = mean(n > 0))
}

# v1.5.11: zonas neutras ajustáveis, uma para as palavras e outra para os emojis.
# Um documento é "Neutro em um dos dois" se |índice das palavras| < limite_palavras
# ou |sentimento dos emojis| < limite_emojis; fora disso, compara os sinais.
comparar_texto_emoji <- function(emo_docs, sent_docs, limite_palavras = 0.1, limite_emojis = limite_palavras) {
  d <- merge(emo_docs[, c("doc_id", "sent_emoji")], sent_docs[, c("doc_id", "indice")], by = "doc_id")
  d <- d[!is.na(d$sent_emoji), ]
  if (!nrow(d)) return(NULL)
  d$situacao <- ifelse(abs(d$indice) < limite_palavras | abs(d$sent_emoji) < limite_emojis, "Neutro em um dos dois",
                ifelse(sign(d$indice) == sign(d$sent_emoji), "Concordam", "Discordam (possível ironia)"))
  attr(d, "limites") <- c(palavras = limite_palavras, emojis = limite_emojis)
  d
}

# Texto explicativo da comparação (app e relatório)
explicar_comparacao <- function(d) {
  lim <- attr(d, "limites") %||% c(palavras = 0.1, emojis = 0.1)
  n <- nrow(d)
  cont <- table(factor(d$situacao, levels = c("Concordam", "Discordam (possível ironia)", "Neutro em um dos dois")))
  pct <- function(x) paste0(format_num(100 * x / n, 0), "%")
  media_emoji <- mean(d$sent_emoji)
  pos_emoji <- mean(d$sent_emoji > 0)
  disc_neg <- sum(d$situacao == "Discordam (possível ironia)" & d$indice < 0)
  disc <- sum(d$situacao == "Discordam (possível ironia)")
  c(
    regra = sprintf(paste(
      "Zona neutra: índice das palavras entre -%s e %s, ou sentimento dos emojis entre -%s e %s.",
      "Um documento dentro de qualquer uma das zonas é classificado como \"Neutro em um dos dois\"; fora delas,",
      "\"Concordam\" se os sinais são iguais e \"Discordam\" se são opostos."),
      format_num(lim[["palavras"]], 2), format_num(lim[["palavras"]], 2), format_num(lim[["emojis"]], 2), format_num(lim[["emojis"]], 2)),
    resultado = sprintf("Dos %d documentos com palavras e emojis avaliados: %d concordam (%s), %d discordam (%s) e %d ficam neutros em um dos dois (%s).",
      n, cont[[1]], pct(cont[[1]]), cont[[2]], pct(cont[[2]]), cont[[3]], pct(cont[[3]])),
    vies = sprintf(paste(
      "Atenção ao viés: no Emoji Sentiment Ranking, a maioria dos emojis tem nota positiva, porque o corpus original era",
      "majoritariamente positivo. Aqui, o sentimento médio dos emojis é %s, e %s dos documentos têm média positiva.",
      "Por isso, textos com palavras negativas tendem a cair em \"Discordam\"%s. Aumentar a zona neutra dos emojis reduz esse efeito."),
      format(round(media_emoji, 2), decimal.mark = ","), pct(sum(d$sent_emoji > 0)),
      if (disc) sprintf(" (neste corpus, %d dos %d casos de discordância têm palavras negativas e emojis positivos)", disc_neg, disc) else ""),
    hipotese = paste(
      "\"Possível ironia\" é uma hipótese para orientar a leitura, não uma detecção de ironia: a discordância também pode",
      "vir de emojis usados como cortesia, de ironia só nas palavras, ou de erros dos dicionários. Leia esses documentos."))
}

# ---- Visualizações -----------------------------------------------
barras_emoji <- function(tab, n = 20) {
  t <- utils::head(tab, n)
  mx <- max(t$ocorrencias)
  tags$div(lapply(seq_len(nrow(t)), function(i) {
    tags$div(class = "d-flex align-items-center mb-1",
      tags$span(style = "font-size:1.5rem;width:2.6rem;text-align:center;", t$emoji[i]),
      tags$div(class = "flex-grow-1 mx-2",
        tags$div(style = sprintf("background:%s;height:1rem;width:%.1f%%;border-radius:3px;",
                                 LEXIA_CORES$primaria, 100 * t$ocorrencias[i] / mx))),
      tags$span(class = "small text-muted text-truncate", style = "width:15rem;",
                paste0(t$ocorrencias[i], " · ", t$nome[i])))
  }))
}

g_emojis_top <- function(tab, n = 20) {
  t <- utils::head(tab, n)
  t$rot <- paste0(t$nome, " (", t$codigo, ")")
  ggplot(t, aes(x = ocorrencias, y = stats::reorder(rot, ocorrencias))) +
    geom_col(fill = LEXIA_CORES$primaria, width = 0.75) +
    labs(x = "Ocorrências", y = NULL) + tema_lexia()
}

g_sent_emoji <- function(docs, grupo = "") {
  d <- docs[!is.na(docs$sent_emoji), ]
  rot <- "Sentimento médio dos emojis (-1 a 1)"
  if (!is.null(grupo) && nzchar(grupo) && grupo %in% names(d)) {
    d$.g <- as.character(d[[grupo]])
    d$.g[is.na(d$.g)] <- "(sem valor)"
    return(ggplot(d, aes(x = .g, y = sent_emoji)) +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
      geom_boxplot(fill = LEXIA_CORES$claro, colour = LEXIA_CORES$primaria, outlier.shape = NA) +
      geom_jitter(width = 0.15, height = 0, alpha = 0.6, colour = LEXIA_CORES$primaria) +
      labs(x = grupo, y = rot) + tema_lexia())
  }
  if (nrow(d) > 40) {
    return(ggplot(d, aes(x = sent_emoji)) + geom_histogram(bins = 30, fill = LEXIA_CORES$primaria) +
      geom_vline(xintercept = 0, linetype = 2) + labs(x = rot, y = "Documentos") + tema_lexia())
  }
  d$sinal <- ifelse(d$sent_emoji >= 0, "Positivo", "Negativo")
  ggplot(d, aes(x = sent_emoji, y = stats::reorder(doc_id, sent_emoji), fill = sinal)) +
    geom_col(width = 0.75) + geom_vline(xintercept = 0, colour = "grey40") +
    scale_fill_manual(values = c(Positivo = LEXIA_CORES$positivo, Negativo = LEXIA_CORES$negativo), name = NULL) +
    labs(x = rot, y = NULL) + tema_lexia()
}

g_comparacao <- function(d) {
  lim <- attr(d, "limites") %||% c(palavras = 0.1, emojis = 0.1)
  cores <- c("Concordam" = LEXIA_CORES$positivo, "Discordam (possível ironia)" = LEXIA_CORES$negativo,
             "Neutro em um dos dois" = "grey60")
  disc <- d[d$situacao == "Discordam (possível ironia)", ]
  ggplot(d, aes(x = indice, y = sent_emoji, colour = situacao)) +
    # zonas neutras (faixas cinza) definidas pelos limiares
    annotate("rect", xmin = -lim[["palavras"]], xmax = lim[["palavras"]], ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.5) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -lim[["emojis"]], ymax = lim[["emojis"]], fill = "grey85", alpha = 0.5) +
    geom_hline(yintercept = 0, colour = "grey70") + geom_vline(xintercept = 0, colour = "grey70") +
    geom_point(size = 3, alpha = 0.8) +
    geom_text(data = disc, aes(label = doc_id), size = 3, vjust = -0.8, check_overlap = TRUE, show.legend = FALSE) +
    scale_colour_manual(values = cores, name = NULL) +
    labs(x = "Sentimento das palavras (índice -1 a 1)", y = "Sentimento dos emojis (-1 a 1)") +
    tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey92"))
}
