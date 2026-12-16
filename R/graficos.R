# =============================================================
# Lexia: gráficos (usados pelo app e pelo relatório)
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
# =============================================================

LEXIA_CORES <- list(primaria = "#1F4E79", secundaria = "#5B7083", destaque = "#D9822B",
                    positivo = "#2E7D5B", negativo = "#B23A48", claro = "#DCE6F0")

tema_lexia <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_blank(),
                   plot.title.position = "plot",
                   strip.text = ggplot2::element_text(face = "bold", hjust = 0),
                   legend.position = "bottom")
}

# Ordena barras dentro de cada painel
.ordenar <- function(termo, grupo, valor) {
  chave <- paste(termo, grupo, sep = "___")
  factor(chave, levels = unique(chave[order(grupo, valor)]))
}
.rotulo <- function(x) sub("___.*$", "", x)

g_freq <- function(tf, medida = "Frequência") {
  tf$ord <- .ordenar(tf$termo, tf$grupo, tf$frequencia)
  g <- ggplot(tf, aes(x = frequencia, y = ord)) +
    geom_col(fill = LEXIA_CORES$primaria, width = 0.75) +
    scale_y_discrete(labels = .rotulo) +
    labs(x = medida, y = NULL) + tema_lexia()
  if (length(unique(tf$grupo)) > 1) g <- g + facet_wrap(~ grupo, scales = "free")
  g
}

desenhar_nuvem <- function(d, n = 25, tfidf = FALSE) {
  if (tfidf) d <- quanteda::dfm_tfidf(d)
  quanteda.textplots::textplot_wordcloud(
    d, max_words = min(300, n * 4), min_count = 0, rotation = 0,
    color = c(LEXIA_CORES$secundaria, LEXIA_CORES$primaria, LEXIA_CORES$destaque))
}

g_sent <- function(docs, grupo = "", tipo = NULL) {
  rot <- if (identical(tipo, "intensidade")) "Saldo de intensidade por 100 palavras" else "Saldo de sentimento por 100 palavras"
  if (!is.null(grupo) && nzchar(grupo) && grupo %in% names(docs)) {
    docs$.g <- as.character(docs[[grupo]])
    docs$.g[is.na(docs$.g)] <- "(sem valor)"
    return(ggplot(docs, aes(x = .g, y = por100)) +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
      geom_boxplot(fill = LEXIA_CORES$claro, colour = LEXIA_CORES$primaria, outlier.shape = NA) +
      geom_jitter(width = 0.15, height = 0, alpha = 0.6, colour = LEXIA_CORES$primaria) +
      labs(x = grupo, y = rot) + tema_lexia())
  }
  if (nrow(docs) > 40) {
    return(ggplot(docs, aes(x = por100)) +
      geom_histogram(bins = 30, fill = LEXIA_CORES$primaria) +
      geom_vline(xintercept = 0, linetype = 2) +
      labs(x = rot, y = "Documentos") + tema_lexia())
  }
  docs$sinal <- ifelse(docs$por100 >= 0, "Positivo", "Negativo")
  ggplot(docs, aes(x = por100, y = stats::reorder(doc_id, por100), fill = sinal)) +
    geom_col(width = 0.75) +
    geom_vline(xintercept = 0, colour = "grey40") +
    scale_fill_manual(values = c(Positivo = LEXIA_CORES$positivo, Negativo = LEXIA_CORES$negativo), name = NULL) +
    labs(x = rot, y = NULL) + tema_lexia()
}

g_palavras_sent <- function(pal, n = 15) {
  pos <- utils::head(pal[pal$contribuicao > 0, ], n)
  neg <- utils::head(pal[pal$contribuicao < 0, ], n)
  p <- rbind(pos, neg)
  if (!nrow(p)) return(NULL)
  p$sinal <- ifelse(p$contribuicao > 0, "Positivo", "Negativo")
  ggplot(p, aes(x = contribuicao, y = stats::reorder(termo, contribuicao), fill = sinal)) +
    geom_col(width = 0.75) +
    scale_fill_manual(values = c(Positivo = LEXIA_CORES$positivo, Negativo = LEXIA_CORES$negativo), name = NULL) +
    labs(x = "Contribuição para o saldo (ocorrências × peso da palavra)", y = NULL) + tema_lexia()
}

g_topicos <- function(termos) {
  termos$rotulo <- factor(paste("Tópico", termos$topico),
                          levels = paste("Tópico", sort(unique(termos$topico))))
  termos$ord <- .ordenar(termos$termo, termos$topico, termos$prob)
  ggplot(termos, aes(x = prob, y = ord)) +
    geom_col(fill = LEXIA_CORES$primaria, width = 0.75) +
    facet_wrap(~ rotulo, scales = "free_y") +
    scale_y_discrete(labels = .rotulo) +
    labs(x = "Probabilidade do termo no tópico", y = NULL) + tema_lexia()
}

g_topicos_grupo <- function(res, grupo) {
  g <- as.character(res$docvars[[grupo]])
  g[is.na(g)] <- "(sem valor)"
  med <- stats::aggregate(as.data.frame(res$theta), list(grupo = g), mean)
  longo <- data.frame(
    grupo = rep(med$grupo, times = res$k),
    topico = factor(rep(paste("Tópico", seq_len(res$k)), each = nrow(med)),
                    levels = paste("Tópico", seq_len(res$k))),
    prop = unlist(med[, -1], use.names = FALSE))
  ggplot(longo, aes(x = topico, y = grupo, fill = prop)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", prop)), size = 3.5) +
    scale_fill_gradient(low = "white", high = LEXIA_CORES$primaria, name = "Proporção média") +
    labs(x = NULL, y = grupo) + tema_lexia() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

g_simil <- function(m, max_docs = 40) {
  n <- min(nrow(m), max_docs)
  m <- m[seq_len(n), seq_len(n), drop = FALSE]
  longo <- data.frame(a = factor(rep(rownames(m), times = n), levels = rownames(m)),
                      b = factor(rep(colnames(m), each = n), levels = rev(colnames(m))),
                      sim = as.vector(m))
  g <- ggplot(longo, aes(x = a, y = b, fill = sim)) +
    geom_tile(colour = "white") +
    scale_fill_gradient(low = "white", high = LEXIA_CORES$primaria, limits = c(0, 1),
                        name = "Similaridade do cosseno") +
    labs(x = NULL, y = NULL) + tema_lexia() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
  if (n <= 15) g <- g + geom_text(aes(label = sprintf("%.2f", sim)), size = 3)
  g
}

g_escala <- function(docs, metodo = "wordfish") {
  docs$inf <- docs$posicao - 1.96 * docs$ep
  docs$sup <- docs$posicao + 1.96 * docs$ep
  cores <- c("Estimado" = LEXIA_CORES$primaria, "Texto virgem" = LEXIA_CORES$primaria,
             "Referência" = LEXIA_CORES$destaque)
  ggplot(docs, aes(x = posicao, y = stats::reorder(doc_id, posicao))) +
    geom_linerange(aes(xmin = inf, xmax = sup), colour = "grey60", na.rm = TRUE) +
    geom_point(aes(colour = tipo), size = 3) +
    scale_colour_manual(values = cores, name = NULL) +
    labs(x = if (metodo == "wordfish") "Posição estimada (theta), com intervalo de 95%"
             else "Escore Wordscores, com intervalo de 95%", y = NULL) +
    tema_lexia()
}

g_wordfish_palavras <- function(pal, n = 40) {
  top <- utils::head(pal[order(-abs(pal$beta)), ], n)
  ggplot(pal, aes(x = beta, y = psi)) +
    geom_point(alpha = 0.2, colour = "grey50") +
    geom_text(data = top, aes(label = termo), colour = LEXIA_CORES$primaria, size = 3.5, check_overlap = TRUE) +
    labs(x = "Peso do termo na dimensão (beta)", y = "Frequência fixa do termo (psi)") +
    tema_lexia()
}

# ---- Emoções e categorias ----------------------------------
paleta_grupos <- function(n) {
  base <- c(LEXIA_CORES$primaria, LEXIA_CORES$destaque, LEXIA_CORES$positivo,
            LEXIA_CORES$negativo, LEXIA_CORES$secundaria)
  if (n <= length(base)) base[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")
}

g_categorias <- function(res, grupo = "") {
  docs <- res$docs
  cats <- res$categorias
  rot <- if (res$modo == "media") "Pontuação média" else "Ocorrências por 100 palavras"
  longo <- data.frame(doc_id = rep(docs$doc_id, times = length(cats)),
                      categoria = factor(rep(cats, each = nrow(docs)), levels = cats),
                      valor = unlist(docs[cats], use.names = FALSE), stringsAsFactors = FALSE)
  if (!is.null(grupo) && nzchar(grupo) && grupo %in% names(docs)) {
    g <- as.character(docs[[grupo]])
    g[is.na(g)] <- "(sem valor)"
    longo$grupo <- rep(g, times = length(cats))
    med <- stats::aggregate(valor ~ categoria + grupo, data = longo, FUN = mean)
    return(ggplot(med, aes(x = categoria, y = valor, fill = grupo)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      scale_fill_manual(values = paleta_grupos(length(unique(med$grupo))), name = grupo) +
      labs(x = NULL, y = rot) + tema_lexia() +
      theme(panel.grid.major.y = element_line(colour = "grey90"), panel.grid.major.x = element_blank()))
  }
  if (nrow(docs) <= 30) {
    longo$doc_id <- factor(longo$doc_id, levels = rev(docs$doc_id))
    return(ggplot(longo, aes(x = categoria, y = doc_id, fill = valor)) +
      geom_tile(colour = "white") +
      geom_text(aes(label = ifelse(is.na(valor), "", formatC(valor, format = "f", digits = 2))), size = 3) +
      scale_fill_gradient(low = "white", high = LEXIA_CORES$primaria, name = rot, na.value = "grey95") +
      labs(x = NULL, y = NULL) + tema_lexia() +
      theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid = element_blank()))
  }
  med <- stats::aggregate(valor ~ categoria, data = longo, FUN = mean)
  ggplot(med, aes(x = valor, y = stats::reorder(categoria, valor))) +
    geom_col(fill = LEXIA_CORES$primaria, width = 0.75) +
    labs(x = paste(rot, "(média do corpus)"), y = NULL) + tema_lexia()
}

g_palavras_cat <- function(pal, n = 8) {
  if (is.null(pal) || !nrow(pal)) return(NULL)
  pal <- do.call(rbind, lapply(split(pal, pal$categoria), function(x) utils::head(x[order(-x$contribuicao), ], n)))
  pal$ord <- .ordenar(pal$termo, pal$categoria, pal$contribuicao)
  ggplot(pal, aes(x = contribuicao, y = ord)) +
    geom_col(fill = LEXIA_CORES$secundaria, width = 0.75) +
    facet_wrap(~ categoria, scales = "free") +
    scale_y_discrete(labels = .rotulo) +
    labs(x = "Contribuição (ocorrências × peso)", y = NULL) + tema_lexia()
}
