# =============================================================
# Lexia: gerador do script R reprodutível
# =============================================================

.dep <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")

gerar_script <- function(e) {
  p <- e$p_prep
  L <- c(
    "# ==============================================================",
    sprintf("# Script gerado pelo Lexia v%s em %s", LEXIA_VERSAO, format(Sys.time(), "%d/%m/%Y %H:%M")),
    sprintf("# Lexia: análise de texto como dado | %s", LEXIA_AUTORIA),
    "# Reproduz no R as análises feitas no aplicativo.",
    "# Deixe este script na mesma pasta do arquivo corpus_lexia.csv.",
    "# ==============================================================",
    "",
    "library(quanteda)",
    "library(quanteda.textstats)",
    "library(quanteda.textmodels)",
    "library(ggplot2)",
    "",
    "# 1. Dados -------------------------------------------------------",
    'dados <- read.csv2("corpus_lexia.csv", fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)',
    "# padroniza acentos e remove caracteres invisíveis (como no app)",
    'dados$text <- stringi::stri_trans_nfc(dados$text)',
    'dados$text <- stringi::stri_replace_all_regex(dados$text, "[\\\\p{Cf}]", "")',
    'dados$text <- stringi::stri_replace_all_regex(dados$text, "[\\\\p{Zs}]", " ")',
    'corp <- corpus(dados, docid_field = "doc_id", text_field = "text")',
    "")
  if (is.null(p)) return(c(L, "# (O pré-processamento ainda não foi feito no app.)"))

  L <- c(L,
    "# 2. Pré-processamento ------------------------------------------",
    if (identical(p$emojis, "palavras"))
      "# Emojis: o app os converteu em palavras (nomes CLDR); veja emojis_para_palavras() em R/emojis.R do Lexia",
    sprintf("toks <- tokens(corp, remove_punct = %s, remove_numbers = %s, remove_symbols = %s, remove_url = %s)",
            p$rm_pont, p$rm_num, p$rm_simb && !identical(p$emojis, "manter"), p$rm_url),
    "tp <- types(toks)",
    'eh_emoji <- stringi::stri_detect_regex(tp, "[\\\\p{Extended_Pictographic}\\\\p{Regional_Indicator}]")',
    if (identical(p$emojis, "manter") && p$rm_simb)
      'toks <- tokens_remove(toks, tp[stringi::stri_detect_regex(tp, "^[\\\\p{S}\\\\p{M}]+$") & !eh_emoji], valuetype = "fixed")  # símbolos, mantendo emojis',
    if (is.null(p$emojis) || identical(p$emojis, "remover"))
      'toks <- tokens_remove(toks, tp[eh_emoji], valuetype = "fixed")  # remove emojis',
    if (p$minusculas) "toks <- tokens_tolower(toks)",
    "toks_base <- toks  # versão usada pelos dicionários de sentimento",
    if (length(p$compostos)) sprintf('toks <- tokens_compound(toks, phrase(%s), concatenator = "_", case_insensitive = TRUE)', .dep(p$compostos)),
    sprintf("remover <- c(%s%s)",
            if (p$rm_stop) sprintf('stopwords::stopwords("%s", source = "snowball")', p$idioma) else "",
            if (length(p$stop_extra)) paste0(if (p$rm_stop) ", " else "", .dep(p$stop_extra)) else ""),
    if (p$rm_acento) 'remover <- unique(c(remover, stringi::stri_trans_general(remover, "Latin-ASCII")))',
    'if (length(remover)) toks <- tokens_remove(toks, remover, valuetype = "glob", case_insensitive = TRUE)',
    if (p$radical) sprintf('toks <- tokens_wordstem(toks, language = "%s")', snowball_nome[[p$idioma]]),
    if (p$rm_acento) c("tp <- types(toks)",
                       'toks <- tokens_replace(toks, tp, stringi::stri_trans_general(tp, "Latin-ASCII"), valuetype = "fixed")',
                       'if (length(remover)) toks <- tokens_remove(toks, remover, valuetype = "glob", case_insensitive = TRUE)'),
    if (max(p$ngram) > 1) sprintf('toks <- tokens_ngrams(toks, n = %d:%d, concatenator = " ")', p$ngram[1], p$ngram[2]),
    sprintf("d <- dfm(toks, tolower = %s)", p$minusculas),
    sprintf('d <- dfm_trim(d, min_termfreq = %d, min_docfreq = %d, docfreq_type = "count")', p$min_tf, p$min_df),
    if (!is.null(p$max_esp) && p$max_esp < 1) sprintf("d <- dfm_trim(d, sparsity = %s)   # esparsidade m\u00e1xima", p$max_esp),
    "d",
    "")

  if (!is.null(e$lexical)) {
    L <- c(L,
      "# 3. An\u00e1lise lexical ----------------------------------------------",
      "sparsity(d)                                   # esparsidade da matriz",
      "dfm_trim(d, sparsity = 0.95)                  # ex.: corte por esparsidade (como removeSparseTerms)",
      'textstat_lexdiv(toks_base, measure = c("TTR", "R", "C", "K"))   # riqueza lexical',
      if (!is.null(attr(e$lexical$riqueza, "janela_mattr"))) sprintf(
        'textstat_lexdiv(toks_base[ntoken(toks_base) >= %d], measure = "MATTR", MATTR_window = %d)   # MATTR (janela fixa)',
        attr(e$lexical$riqueza, "janela_mattr"), attr(e$lexical$riqueza, "janela_mattr")),
      "ff <- sort(featfreq(dfm(toks_base)), decreasing = TRUE)",
      "sum(ff == 1)                                  # hapax legomena",
      "coef(lm(log10(ff) ~ log10(seq_along(ff))))    # inclina\u00e7\u00e3o de Zipf",
      if (!is.null(e$lexical$zipf$mv)) c(
        "# Zipf por m\u00e1xima verossimilhan\u00e7a (Clauset et al., 2009): copie zipf_mv() e as fun\u00e7\u00f5es auxiliares de R/lexical.R do Lexia",
        "# zipf_mv(ff)   # ou: poweRlaw::displ$new(as.numeric(ff)), estimate_xmin() e estimate_pars()"),
      if (!is.null(e$lexical$colocacoes)) c(
        "toks_col <- tokens_remove(toks_base, remover, valuetype = \"glob\", padding = TRUE)",
        "textstat_collocations(toks_col, size = 2:3, min_count = 3)"),
      if (!is.null(e$lexical$keyness)) sprintf(
        'textstat_keyness(d, target = docvars(d, "%s") == "%s", measure = "%s")',
        e$lexical$keyness$var, e$lexical$keyness$alvo, e$lexical$keyness$medida),
      "")
  }

  f <- e$p_freq
  if (!is.null(e$freq) && !is.null(f)) {
    L <- c(L,
      "# 3. Frequência --------------------------------------------------",
      if (identical(f$modo, "tfidf_doc")) c(
        "# TF-IDF por documento: termos mais caracter\u00edsticos de cada documento",
        sprintf("topfeatures(dfm_tfidf(d), n = %d, groups = docnames(d))", f$n))
      else if (isTRUE(f$tfidf) && nzchar(f$grupo %||% "")) c(
        "# TF-IDF entre grupos: cada grupo vira um documento",
        sprintf('dg <- dfm_group(d, groups = docvars(d, "%s"))', f$grupo),
        sprintf("topfeatures(dfm_tfidf(dg), n = %d, groups = docnames(dg))", f$n))
      else c(
        if (isTRUE(f$tfidf)) "d_freq <- dfm_tfidf(d)   # TF-IDF somado no corpus (= frequ\u00eancia total x IDF)" else "d_freq <- d",
        if (nzchar(f$grupo %||% ""))
          sprintf('freq <- textstat_frequency(d_freq, n = %d, groups = docvars(d_freq, "%s"), force = TRUE)', f$n, f$grupo)
        else sprintf("freq <- textstat_frequency(d_freq, n = %d, force = TRUE)", f$n),
        "freq",
        "ggplot(freq, aes(x = frequency, y = reorder(feature, frequency))) + geom_col() +",
        sprintf('  labs(x = "%s", y = NULL) + theme_minimal()', if (isTRUE(f$tfidf)) "TF-IDF somado" else "Frequ\u00eancia")),
      "")
  }

  s <- e$p_sent
  if (!is.null(e$sent) && !is.null(s)) {
    L <- c(L, "# 4. Sentimento e emo\u00e7\u00f5es ------------------------------------------",
           sprintf("# Dicion\u00e1rio: %s", s$nome_lexico),
           sprintf("# Refer\u00eancia: %s", s$citacao %||% ""))
    L <- c(L, script_lexico(s$lexico, s$idioma %||% "pt", s$arquivo))
    if (!is.null(e$sent$docs)) {
      if (s$lexico == "lsd") {
        neg <- !identical(s$negacao, FALSE)
        L <- c(L,
          "# tokens_lookup reconhece as express\u00f5es de v\u00e1rias palavras do dicion\u00e1rio (ex.: \"at odds\", \"not good\")",
          "look <- dfm(tokens_lookup(toks_base, data_dictionary_LSD2015, valuetype = \"glob\"))",
          "cont <- function(k) if (k %in% featnames(look)) as.numeric(look[, k]) else rep(0, ndoc(look))",
          "sent <- data.frame(doc_id = docnames(look), palavras = as.numeric(ntoken(toks_base)))",
          if (neg) c(
            "# Negações (Young e Soroka, 2012): \"not good\" anula um positivo; \"not bad\" anula um negativo",
            "sent$neg_positivas <- cont(\"neg_positive\"); sent$neg_negativas <- cont(\"neg_negative\")",
            "sent$positivas <- pmax(cont(\"positive\") - sent$neg_positivas, 0)",
            "sent$negativas <- pmax(cont(\"negative\") - sent$neg_negativas, 0)")
          else c(
            "# Negações não tratadas (opção desmarcada no app)",
            "sent$positivas <- cont(\"positive\"); sent$negativas <- cont(\"negative\")"),
          "sent$saldo <- sent$positivas - sent$negativas")
      } else {
        L <- c(L,
          "d_base <- dfm(toks_base)",
          "pesos <- tapply(pol$polaridade, tolower(pol$termo), mean)",
          "comuns <- intersect(featnames(d_base), names(pesos))",
          "m <- d_base[, comuns]",
          "w <- as.numeric(pesos[comuns])",
          "sent <- data.frame(doc_id = docnames(d_base), palavras = ntoken(d_base),",
          "                   positivas = as.numeric(m %*% as.numeric(w > 0)),",
          "                   negativas = as.numeric(m %*% as.numeric(w < 0)),",
          "                   saldo = as.numeric(m %*% w))")
      }
      L <- c(L, "sent$por100 <- 100 * sent$saldo / sent$palavras",
             if (identical(e$sent$tipo, "intensidade")) c(
               "# L\u00e9xico de intensidade: somas de intensidade e \u00edndice ponderado",
               "sent$positivas <- as.numeric(m %*% pmax(w, 0)); sent$negativas <- as.numeric(m %*% pmax(-w, 0))"),
             "sent$indice <- ifelse(sent$positivas + sent$negativas > 0, (sent$positivas - sent$negativas) / (sent$positivas + sent$negativas), 0)",
             "sent")
    }
    if (!is.null(e$sent$cat)) {
      media <- identical(e$sent$cat$modo, "media")
      lim <- e$sent$cat$limiar %||% 0
      L <- c(L,
        if (isTRUE(lim > 0)) c(sprintf("# S\u00f3 palavras com intensidade >= %s (Teodorescu e Mohammad, 2023)", lim),
                               sprintf("cats <- cats[cats$peso >= %s, ]", lim)),
        "d_base <- dfm(toks_base)",
        "emoc <- sapply(split(cats, cats$categoria), function(x) {",
        sprintf("  w <- tapply(x$peso, tolower(x$termo), %s)", if (media) "mean" else "max"),
        "  comuns <- intersect(featnames(d_base), names(w))",
        "  m <- d_base[, comuns]",
        if (media) c("  n <- as.numeric(m %*% rep(1, length(comuns)))",
                     "  as.numeric(m %*% as.numeric(w[comuns])) / n   # m\u00e9dia das palavras encontradas")
        else "  100 * as.numeric(m %*% as.numeric(w[comuns])) / ntoken(d_base)   # por 100 palavras",
        "})",
        "rownames(emoc) <- docnames(d_base)",
        if (media) c(
          "# Quantas ocorr\u00eancias de palavras do l\u00e9xico entraram em cada m\u00e9dia",
          "n_emoc <- sapply(split(cats, cats$categoria), function(x) {",
          "  comuns <- intersect(featnames(d_base), unique(tolower(x$termo)))",
          "  as.numeric(rowSums(d_base[, comuns]))",
          "})",
          "rownames(n_emoc) <- docnames(d_base)",
          sprintf("poucas <- rownames(n_emoc)[apply(n_emoc, 1, min) < %d]   # m\u00e9dias inst\u00e1veis", as.integer(e$sent$cat$min_palavras %||% 10))),
        "round(emoc, 3)")
    }
    L <- c(L, "")
  }

  t <- e$p_topicos
  if (!is.null(e$topicos) && !is.null(t)) {
    ctrl <- if (t$metodo == "Gibbs") sprintf("list(seed = %d, burnin = 500, iter = 1000)", as.integer(t$semente))
            else sprintf("list(seed = %d)", as.integer(t$semente))
    L <- c(L,
      "# 5. Tópicos (LDA) ----------------------------------------------",
      "d_top <- dfm_subset(d, ntoken(d) > 0)",
      sprintf('lda <- topicmodels::LDA(convert(d_top, to = "topicmodels"), k = %d, method = "%s", control = %s)',
              as.integer(t$k), t$metodo, ctrl),
      sprintf("topicmodels::terms(lda, %d)", as.integer(t$n_termos)),
      "theta <- topicmodels::posterior(lda)$topics  # proporção de cada tópico por documento",
      "round(theta, 3)",
      "")
  }

  if (!is.null(e$simil) && !is.null(e$p_simil)) {
    L <- c(L,
      "# 6. Similaridade do cosseno ------------------------------------",
      "d_sim <- dfm_subset(d, ntoken(d) > 0)",
      if (isTRUE(e$p_simil$tfidf)) "d_sim <- dfm_tfidf(d_sim)",
      'sim <- as.matrix(textstat_simil(d_sim, method = "cosine", margin = "documents"))',
      "round(sim, 2)",
      "")
  }

  if (!is.null(e$redes) && !is.null(e$p_redes)) L <- c(L, script_redes(e$p_redes, e$p_prep), "")

  es <- e$p_escala
  if (!is.null(e$escala) && !is.null(es)) {
    L <- c(L, "# 7. Escalonamento ----------------------------------------------",
           "d_esc <- dfm_subset(d, ntoken(d) > 0)")
    if (es$metodo == "wordfish") {
      L <- c(L,
        sprintf('wf <- textmodel_wordfish(d_esc, dir = c(match("%s", docnames(d_esc)), match("%s", docnames(d_esc))))',
                es$esq, es$dir),
        "summary(wf)",
        "quanteda.textplots::textplot_scale1d(wf)")
    } else {
      L <- c(L,
        "y <- rep(NA_real_, ndoc(d_esc)); names(y) <- docnames(d_esc)",
        sprintf("y[%s] <- %s", .dep(es$refs), .dep(es$valores)),
        "ws <- textmodel_wordscores(d_esc, y = unname(y))",
        sprintf('predict(ws, se.fit = TRUE, rescaling = "%s")', es$resc))
    }
    L <- c(L, "")
  }
  L
}

# Linhas que carregam o dicionário usado (objetos `pol` e/ou `cats`)
script_lexico <- function(id, idioma, arquivo = NULL) {
  td <- function(nome) c(
    "# install.packages(\"textdata\")  # na primeira vez, aceite a licen\u00e7a no console",
    sprintf("lex <- as.data.frame(textdata::lexicon_%s())", nome),
    "names(lex) <- tolower(names(lex))")
  switch(id,
    oplexicon = c("lex <- lexiconPT::oplexicon_v3.0",
                  "pol <- data.frame(termo = lex$term, polaridade = as.numeric(lex$polarity))"),
    sentilex  = c("# Com lematiza\u00e7\u00e3o: lexiconPT::sentiLex_lem_PT02 sobre os tokens lematizados (udpipe).",
                  "# Sem lematiza\u00e7\u00e3o: arquivo SentiLex-flex-PT02.txt (formas flexionadas); veja ler_sentilex_flex() em R/lexicos.R do Lexia.",
                  "lex <- lexiconPT::sentiLex_lem_PT02",
                  "pol <- data.frame(termo = lex$term, polaridade = as.numeric(lex$polarity))"),
    lsd       = character(),
    proprio   = c(sprintf("# L\u00e9xico pr\u00f3prio enviado ao app: %s", arquivo %||% "(arquivo)"),
                  "lex <- read.csv2(\"meu_lexico.csv\", stringsAsFactors = FALSE)  # ajuste o nome do arquivo",
                  "pol <- data.frame(termo = lex[[1]], polaridade = as.numeric(lex[[2]]))"),
    afinn     = c(td("afinn"), "pol <- data.frame(termo = lex$word, polaridade = lex$value)"),
    bing      = c(td("bing"), "pol <- data.frame(termo = lex$word, polaridade = ifelse(lex$sentiment == \"positive\", 1, -1))"),
    loughran  = c(td("loughran"),
                  "pn <- lex$sentiment %in% c(\"positive\", \"negative\")",
                  "pol <- data.frame(termo = lex$word[pn], polaridade = ifelse(lex$sentiment[pn] == \"positive\", 1, -1))",
                  "cats <- data.frame(termo = lex$word[!pn], categoria = lex$sentiment[!pn], peso = 1)"),
    nrc_eil   = c(td("nrc_eil"),
                  "cats <- data.frame(termo = lex$term, categoria = lex$affectdimension, peso = lex$score)"),
    nrc_vad   = c(td("nrc_vad"),
                  "cats <- rbind(data.frame(termo = lex$word, categoria = \"valence\", peso = lex$valence),",
                  "              data.frame(termo = lex$word, categoria = \"arousal\", peso = lex$arousal),",
                  "              data.frame(termo = lex$word, categoria = \"dominance\", peso = lex$dominance))"),
    nrc = c(
      sprintf("# NRC EmoLex: baixe o pacote em %s (uso em pesquisa e ensino)", URL_NRC_PAGINA),
      if (idioma == "en") c(
        "lex <- read.delim(\"NRC-Emotion-Lexicon-Wordlevel-v0.92.txt\", header = FALSE, quote = \"\",",
        "                  col.names = c(\"termo\", \"categoria\", \"valor\"))",
        "lex <- lex[lex$valor == 1, ]")
      else c(
        sprintf("nrc <- read.delim(\"%s-NRC-EmoLex.txt\", check.names = FALSE, quote = \"\")", NOME_INGLES[[idioma]]),
        "names(nrc) <- tolower(names(nrc))",
        sprintf("termo <- tolower(nrc[[grep(\"%s\", names(nrc))[1]]])", tolower(NOME_INGLES[[idioma]])),
        "emos <- c(\"anger\", \"anticipation\", \"disgust\", \"fear\", \"joy\", \"sadness\", \"surprise\", \"trust\", \"positive\", \"negative\")",
        "lex <- do.call(rbind, lapply(emos, function(x) data.frame(termo = termo[nrc[[x]] == 1], categoria = x)))"),
      "lex <- lex[!grepl(\"\\\\s\", lex$termo), ]",
      "pn <- lex$categoria %in% c(\"positive\", \"negative\")",
      "pol <- data.frame(termo = lex$termo[pn], polaridade = ifelse(lex$categoria[pn] == \"positive\", 1, -1))",
      "cats <- data.frame(termo = lex$termo[!pn], categoria = lex$categoria[!pn], peso = 1)"),
    character())
}

# v1.5.9: peso das ligações de co-ocorrência (medida de associação)
script_associacao <- function(medida, contexto) {
  if (identical(medida, "contagem")) return("w <- m   # peso = contagem bruta")
  c(if (identical(contexto, "janela"))
      c("n_i <- featfreq(d)[rownames(m)]; N <- sum(ntoken(toks))   # ocorr\u00eancias e total de palavras")
    else c("n_i <- docfreq(d)[rownames(m)]; N <- ndoc(d)   # documentos com o termo e total de documentos"),
    switch(medida,
      jaccard = c("a <- pmin(m, outer(n_i, n_i, pmin))", "w <- a / (outer(n_i, n_i, \"+\") - a)   # Jaccard"),
      dice    = c("a <- pmin(m, outer(n_i, n_i, pmin))", "w <- 2 * a / outer(n_i, n_i, \"+\")   # Dice"),
      ppmi    = "w <- log2(m * N / outer(n_i, n_i))   # PMI",
      npmi    = c("w <- log2(m * N / outer(n_i, n_i)) / (-log2(m / N))   # NPMI", "w[m > 0 & m >= N] <- 1")),
    "w[!is.finite(w) | w < 0] <- 0   # s\u00f3 associa\u00e7\u00f5es positivas")
}

# v1.5.10: tokens em que stopwords e termos excluídos deixam lacuna (janela no texto original)
script_tokens_lacunas <- function(pp) {
  if (is.null(pp)) return(character())
  c("# Janela medida no texto original: as palavras removidas deixam lacuna (\"\")",
    "toks_pad <- toks_base",
    if (length(pp$compostos)) sprintf('toks_pad <- tokens_compound(toks_pad, phrase(%s), concatenator = "_", case_insensitive = TRUE)', .dep(pp$compostos)),
    'toks_pad <- tokens_remove(toks_pad, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)',
    if (isTRUE(pp$radical)) sprintf('toks_pad <- tokens_wordstem(toks_pad, language = "%s")', snowball_nome[[pp$idioma]]),
    if (!isTRUE(pp$radical) && isTRUE(pp$lema)) "# (o app tamb\u00e9m lematizou estes tokens com o UDPipe; veja lematizar_tokens() em R/lematizacao.R)",
    if (isTRUE(pp$rm_acento)) c("tpp <- types(toks_pad)",
      'toks_pad <- tokens_replace(toks_pad, tpp, stringi::stri_trans_general(tpp, "Latin-ASCII"), valuetype = "fixed")',
      'toks_pad <- tokens_remove(toks_pad, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)'))
}

# Linhas que refazem a rede construída no app
script_redes <- function(r, pp = NULL) {
  L <- c("# 8. Redes -------------------------------------------------------",
         "library(igraph)")
  corpo <- switch(r$tipo,
    palavras = c(
      sprintf("top <- names(topfeatures(d, %d))", as.integer(r$n_nos)),
      if (r$contexto == "janela") c(
        if (identical(r$distancia, "original")) script_tokens_lacunas(pp),
        sprintf('f <- fcm(%s, context = "window", window = %d, tri = FALSE)',
                if (identical(r$distancia, "original")) "toks_pad" else "toks", as.integer(r$janela)),
        'm <- as.matrix(fcm_select(f, pattern = top, valuetype = "fixed"))')
      else c(
        'x <- as(dfm_select(d, pattern = top, valuetype = "fixed"), "dgCMatrix"); x@x[] <- 1',
        "m <- as.matrix(Matrix::crossprod(x))   # n\u00ba de documentos em que os termos aparecem juntos"),
      "m <- pmax(m, t(m)); diag(m) <- 0",
      script_associacao(r$medida_assoc %||% "contagem", r$contexto),
      sprintf("idx <- which(upper.tri(m) & m >= %s & w > 0, arr.ind = TRUE)   # m\u00ednimo vale para a contagem bruta", r$min_peso),
      "arestas <- data.frame(from = rownames(m)[idx[, 1]], to = colnames(m)[idx[, 2]], weight = w[idx], coocorrencias = m[idx])",
      "g <- graph_from_data_frame(arestas, directed = FALSE)"),
    bigramas = c(
      'toks_bi <- tokens_remove(toks_base, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)',
      'ff <- featfreq(dfm(tokens_ngrams(toks_bi, n = 2, concatenator = " "), tolower = FALSE))',
      'partes <- strsplit(names(ff), " ", fixed = TRUE)',
      "ok <- lengths(partes) == 2",
      "arestas <- data.frame(from = sapply(partes[ok], `[`, 1), to = sapply(partes[ok], `[`, 2), weight = as.numeric(ff[ok]))",
      sprintf("arestas <- head(arestas[arestas$weight >= %s, ][order(-arestas$weight[arestas$weight >= %s]), ], %d)",
              r$min_freq, r$min_freq, as.integer(r$n_arestas)),
      "g <- graph_from_data_frame(arestas, directed = TRUE)"),
    documentos = c(
      "d_sim <- dfm_subset(d, ntoken(d) > 0)",
      if (isTRUE(r$tfidf)) "d_sim <- dfm_tfidf(d_sim)",
      'm <- as.matrix(textstat_simil(d_sim, method = "cosine", margin = "documents")); diag(m) <- 0',
      sprintf("idx <- which(upper.tri(m) & m >= %s, arr.ind = TRUE)", r$limiar),
      "arestas <- data.frame(from = rownames(m)[idx[, 1]], to = colnames(m)[idx[, 2]], weight = m[idx])",
      "g <- graph_from_data_frame(arestas, directed = FALSE)"),
    mencoes = c(
      'marcas <- lapply(stringi::stri_extract_all_regex(as.character(corp), "[@#][\\\\p{L}\\\\p{N}_]+"),',
      "                 function(x) unique(tolower(x[!is.na(x)])))",
      sprintf("top <- names(sort(table(unlist(marcas)), decreasing = TRUE))[1:%d]", as.integer(r$n_nos_m)),
      if (nzchar(r$autor %||% "")) c(
        sprintf('autor <- as.character(docvars(corp, "%s"))', r$autor),
        "pares <- do.call(rbind, lapply(seq_along(marcas), function(i) {",
        "  t <- intersect(marcas[[i]], top); if (length(t)) data.frame(from = autor[i], to = t) }))")
      else c(
        "pares <- do.call(rbind, lapply(marcas, function(x) {",
        "  t <- sort(intersect(x, top)); if (length(t) >= 2) { cb <- combn(t, 2); data.frame(from = cb[1, ], to = cb[2, ]) } }))"),
      "pares$weight <- 1",
      "arestas <- aggregate(weight ~ from + to, data = pares, FUN = sum)",
      sprintf("arestas <- arestas[arestas$weight >= %s, ]", r$min_peso_m),
      sprintf("g <- graph_from_data_frame(arestas, directed = %s)", nzchar(r$autor %||% ""))),
    metadado = c(
      sprintf('dg <- dfm_group(d, groups = docvars(d, "%s"))', r$var),
      if (r$medida == "tfidf") "w <- dfm_tfidf(dg)" else 'w <- dfm_weight(dg, scheme = "prop")',
      "arestas <- do.call(rbind, lapply(docnames(w), function(gr) {",
      "  x <- as.numeric(w[gr, ]); names(x) <- featnames(w)",
      sprintf("  t <- head(sort(x[x > 0], decreasing = TRUE), %d)", as.integer(r$k)),
      '  data.frame(from = paste0("grupo::", gr), to = names(t), weight = as.numeric(t)) }))',
      "g <- graph_from_data_frame(arestas, directed = FALSE)"),
    character())
  c(L, corpo,
    'gu <- as.undirected(g, mode = "collapse", edge.attr.comb = list(weight = "sum", "ignore"))',
    sprintf("set.seed(%d)   # o Louvain percorre os n\u00f3s em ordem aleat\u00f3ria", as.integer(r$semente %||% 123)),
    "com <- cluster_louvain(gu)",
    "modularity(com)   # modularidade Q da parti\u00e7\u00e3o",
    "cent <- data.frame(no = V(g)$name, grau = degree(g), forca = strength(g),",
    "                   intermediacao = betweenness(g, weights = 1 / E(g)$weight, normalized = TRUE),",
    "                   comunidade = as.integer(membership(com)))",
    "head(cent[order(-cent$forca), ], 20)",
    "plot(g, vertex.color = membership(com), vertex.size = 5, vertex.label.cex = 0.7,",
    "     edge.width = 0.5 + 4 * E(g)$weight / max(E(g)$weight), edge.arrow.size = 0.3)",
    'write_graph(g, "rede_lexia.graphml", format = "graphml")   # abre no Gephi')
}
