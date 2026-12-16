# =============================================================
# Lexia: funções de análise (independentes da interface)
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
# =============================================================

# ---- Pré-processamento --------------------------------------
preprocessar <- function(corp, idioma = "pt", minusculas = TRUE, rm_pont = TRUE,
                         rm_num = TRUE, rm_simb = TRUE, rm_url = TRUE, rm_stop = TRUE,
                         stop_extra = character(), rm_acento = FALSE, radical = FALSE,
                         ngram = c(1L, 1L), min_tf = 1L, min_df = 1L,
                         emojis = "remover", nomes_emoji = NULL,
                         max_esp = 1, compostos = character(),
                         lema = FALSE, mapa_lemas = NULL) {
  # v1.5.0: as etapas da limpeza são registradas aqui mesmo, depois de cada passo,
  # para que a tabela "Efeito de cada etapa" mostre exatamente o que foi feito.
  etapas <- list(.linha_etapa("Texto original", quanteda::tokens(corp)))
  marcar <- function(nome) etapas[[length(etapas) + 1L]] <<- .linha_etapa(nome, toks)

  if (emojis == "palavras" && length(nomes_emoji)) {
    corp <- quanteda::corpus(emojis_para_palavras(as.character(corp), nomes_emoji),
                             docnames = quanteda::docnames(corp), docvars = quanteda::docvars(corp))
  }
  toks <- quanteda::tokens(corp, remove_punct = rm_pont, remove_numbers = rm_num,
                           remove_symbols = rm_simb && emojis != "manter", remove_url = rm_url)
  tp <- quanteda::types(toks)
  eh_emoji <- stringi::stri_detect_regex(tp, PICTO)
  if (emojis == "manter" && rm_simb) {
    simb <- tp[stringi::stri_detect_regex(tp, "^[\\p{S}\\p{M}]+$") & !eh_emoji]
    if (length(simb)) toks <- quanteda::tokens_remove(toks, simb, valuetype = "fixed")
  }
  if (emojis == "remover" && any(eh_emoji)) toks <- quanteda::tokens_remove(toks, tp[eh_emoji], valuetype = "fixed")
  marcar(.rotulo_limpeza(rm_pont, rm_num, rm_simb, rm_url, emojis, length(nomes_emoji) > 0))
  if (minusculas) { toks <- quanteda::tokens_tolower(toks); marcar("Minúsculas") }
  base <- toks  # sem stopwords nem radicais: usado pelos dicionários de sentimento
  # v1.5.6: versão lematizada da base, usada pelo SentiLex de lemas
  base_lema <- if (isTRUE(lema)) lematizar_tokens(base, mapa_lemas) else NULL
  if (length(compostos)) {
    toks <- quanteda::tokens_compound(toks, quanteda::phrase(compostos), concatenator = "_",
                                      case_insensitive = TRUE)
    marcar("Expressões unidas (colocações)")
  }
  # Lista do que remover: stopwords + termos do usuário (e as versões sem acento,
  # para que "é" -> "e" também seja removido quando os acentos forem retirados)
  remover <- c(if (rm_stop) stopwords::stopwords(idioma, source = "snowball"), stop_extra)
  if (rm_acento) remover <- unique(c(remover, stringi::stri_trans_general(remover, "Latin-ASCII")))
  # v1.5.10: cópia paralela em que stopwords e termos excluídos deixam lacuna (""),
  # para a rede de co-ocorrência por janela medir a distância no texto original.
  # Pontuação, números, símbolos e URLs não ocupam posição nas duas versões.
  pad <- toks
  if (length(remover)) {
    pad <- quanteda::tokens_remove(pad, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)
    toks <- quanteda::tokens_remove(toks, remover, valuetype = "glob", case_insensitive = TRUE)
    marcar("Sem stopwords e termos excluídos")
  }
  if (radical) {
    toks <- quanteda::tokens_wordstem(toks, language = snowball_nome[[idioma]])
    pad <- quanteda::tokens_wordstem(pad, language = snowball_nome[[idioma]])
    marcar("Redução ao radical")
  } else if (isTRUE(lema)) {
    toks <- lematizar_tokens(toks, mapa_lemas)
    pad <- lematizar_tokens(pad, mapa_lemas)
    # lemas que coincidem com stopwords (ex.: "foram" -> "ser") também saem
    if (length(remover)) {
      toks <- quanteda::tokens_remove(toks, remover, valuetype = "glob", case_insensitive = TRUE)
      pad <- quanteda::tokens_remove(pad, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)
    }
    marcar("Lematização")
  }
  if (rm_acento) {
    tp <- quanteda::types(toks)
    toks <- quanteda::tokens_replace(toks, tp, stringi::stri_trans_general(tp, "Latin-ASCII"),
                                     valuetype = "fixed")
    tpp <- quanteda::types(pad)
    pad <- quanteda::tokens_replace(pad, tpp, stringi::stri_trans_general(tpp, "Latin-ASCII"), valuetype = "fixed")
    # segunda passada: palavras que só ficaram iguais à lista depois de perder o acento
    if (length(remover)) {
      toks <- quanteda::tokens_remove(toks, remover, valuetype = "glob", case_insensitive = TRUE)
      pad <- quanteda::tokens_remove(pad, remover, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)
    }
    marcar("Sem acentos")
  }
  if (max(ngram) > 1) {
    toks <- quanteda::tokens_ngrams(toks, n = seq(ngram[1], ngram[2]), concatenator = " ")
    marcar("N-gramas")
  }
  d <- quanteda::dfm(toks, tolower = minusculas)
  d <- quanteda::dfm_trim(d, min_termfreq = min_tf, min_docfreq = min_df, docfreq_type = "count")
  if (!is.null(max_esp) && max_esp < 1) d <- quanteda::dfm_trim(d, sparsity = max_esp)
  etapas[[length(etapas) + 1L]] <- data.frame(
    Etapa = "Cortes de frequência e esparsidade (matriz final)",
    ocorrencias = sum(quanteda::ntoken(d)), vocabulario = quanteda::nfeat(d),
    esparsidade = if (quanteda::nfeat(d)) quanteda::sparsity(d) else NA_real_,
    stringsAsFactors = FALSE)
  # Com n-gramas, a versão com lacunas não se aplica (a janela usa os tokens finais).
  list(tokens = toks, tokens_lacunas = if (max(ngram) > 1) NULL else pad,
       tokens_base = base, tokens_base_lema = base_lema, dfm = d,
       etapas = do.call(rbind, etapas))
}

# Rótulo da etapa de tokenização conforme as opções realmente usadas
.rotulo_limpeza <- function(rm_pont, rm_num, rm_simb, rm_url, emojis, tem_nomes) {
  itens <- c(if (rm_pont) "pontuação", if (rm_num) "números", if (rm_simb) "símbolos", if (rm_url) "URLs")
  r <- if (length(itens) > 1) {
    paste("Sem", paste(utils::head(itens, -1), collapse = ", "), "e", utils::tail(itens, 1))
  } else if (length(itens) == 1) paste("Sem", itens) else "Divisão em palavras"
  nota <- switch(emojis,
    palavras = if (tem_nomes) "emojis convertidos em palavras",
    manter = "emojis mantidos",
    remover = if (!rm_simb) "emojis removidos")
  if (length(nota)) paste0(r, " (", nota, ")") else r
}

descrever_prep <- function(p) {
  if (is.null(p)) return("pré-processamento não realizado.")
  itens <- c(
    sprintf("idioma %s", nome_idioma(p$idioma)),
    if (p$minusculas) "conversão para minúsculas",
    if (p$rm_pont) "remoção de pontuação",
    if (p$rm_num) "remoção de números",
    if (p$rm_simb) "remoção de símbolos",
    if (p$rm_url) "remoção de endereços web",
    if (p$rm_stop) "remoção de palavras vazias (lista Snowball)",
    if (length(p$stop_extra)) sprintf("remoção dos termos %s", paste(p$stop_extra, collapse = ", ")),
    if (p$radical) "redução ao radical (stemming)",
    if (isTRUE(p$lema)) sprintf("lematização (UDPipe, modelo %s)", MODELOS_LEMA[[p$idioma]]$lingua %||% p$idioma),
    if (p$rm_acento) "remoção de acentos",
    switch(p$emojis %||% "remover", manter = "emojis mantidos como símbolos",
           palavras = "emojis convertidos em palavras (nomes oficiais Unicode)", NULL),
    if (max(p$ngram) > 1) sprintf("expressões de %d a %d palavras (n-gramas)", p$ngram[1], p$ngram[2]),
    if (length(p$compostos)) sprintf("%d express\u00f5es unidas como termo \u00fanico (ex.: %s)",
                                     length(p$compostos), paste(utils::head(p$compostos, 3), collapse = "; ")),
    if (!is.null(p$max_esp) && p$max_esp < 1) sprintf("termos com esparsidade acima de %s%% exclu\u00eddos", format_num(100 * p$max_esp, 1)),
    sprintf("frequência mínima de %d ocorrência(s) e presença em pelo menos %d documento(s)",
            as.integer(p$min_tf), as.integer(p$min_df))
  )
  paste0(paste(itens, collapse = "; "), ".")
}

# ---- Frequência ---------------------------------------------
# v1.5.5: três medidas, explicadas em NOTAS_FREQ
#  contagem  - frequência simples (somada no corpus ou em cada grupo)
#  tfidf     - sem grupo: TF-IDF SOMADO no corpus (= frequência total x IDF);
#              com grupo: TF-IDF ENTRE GRUPOS (cada grupo vira um documento)
#  tfidf_doc - TF-IDF POR DOCUMENTO: os termos mais característicos de cada documento

# Para cada linha de uma matriz esparsa, os n maiores valores (termo, valor, linha)
.top_por_linha <- function(m, n) {
  m <- methods::as(m, "CsparseMatrix")
  s <- Matrix::summary(m)
  s <- s[s$x > 0, , drop = FALSE]
  if (!nrow(s)) return(data.frame(termo = character(), valor = numeric(), linha = character()))
  s <- s[order(s$i, -s$x), , drop = FALSE]
  s <- s[stats::ave(s$x, s$i, FUN = seq_along) <= n, , drop = FALSE]
  data.frame(termo = colnames(m)[s$j], valor = s$x, linha = rownames(m)[s$i], stringsAsFactors = FALSE)
}

.grupos_doc <- function(d, grupo) {
  g <- as.character(quanteda::docvars(d, grupo))
  g[is.na(g)] <- "(sem valor)"
  g
}

calcular_frequencia <- function(d, n = 25, tfidf = FALSE, grupo = "", modo = NULL) {
  modo <- modo %||% if (isTRUE(tfidf)) "tfidf" else "contagem"
  tem_grupo <- !is.null(grupo) && nzchar(grupo)
  if (modo == "tfidf_doc") {
    w <- quanteda::dfm_tfidf(d)
    top <- .top_por_linha(w, n)
    df <- quanteda::docfreq(d)
    return(data.frame(termo = top$termo, frequencia = top$valor, documentos = as.numeric(df[top$termo]),
                      grupo = top$linha, stringsAsFactors = FALSE))
  }
  if (modo == "tfidf" && tem_grupo) {
    g <- .grupos_doc(d, grupo)
    w <- quanteda::dfm_tfidf(quanteda::dfm_group(d, groups = g))
    top <- .top_por_linha(w, n)
    # quantos documentos do grupo contêm o termo
    db <- quanteda::dfm_group(quanteda::dfm_weight(d, scheme = "boolean"), groups = g)
    ndoc <- methods::as(db, "CsparseMatrix")
    nd <- ndoc[cbind(match(top$linha, rownames(ndoc)), match(top$termo, colnames(ndoc)))]
    return(data.frame(termo = top$termo, frequencia = top$valor, documentos = as.numeric(nd),
                      grupo = top$linha, stringsAsFactors = FALSE))
  }
  if (modo == "tfidf") d <- quanteda::dfm_tfidf(d)
  if (tem_grupo) {
    grupos_lexia_ <- .grupos_doc(d, grupo)
    tf <- quanteda.textstats::textstat_frequency(d, n = n, groups = grupos_lexia_, force = TRUE)
    grp <- as.character(tf$group)
  } else {
    tf <- quanteda.textstats::textstat_frequency(d, n = n, force = TRUE)
    grp <- "Todos"
  }
  data.frame(termo = tf$feature, frequencia = tf$frequency, documentos = tf$docfreq,
             grupo = grp, stringsAsFactors = FALSE)
}

# Rótulos e notas explicativas de cada medida (usados no app e no relatório)
rotulo_freq <- function(modo, grupo = "") {
  tem_grupo <- nzchar(grupo %||% "")
  switch(modo,
    contagem = "Frequência",
    tfidf = if (tem_grupo) "TF-IDF entre grupos" else "TF-IDF somado",
    tfidf_doc = "TF-IDF no documento")
}

nota_freq <- function(modo, grupo = "", n_grupos = NA) {
  tem_grupo <- nzchar(grupo %||% "")
  switch(modo,
    contagem = paste(
      "Frequência: número de vezes que o termo aparece no corpus (ou em cada grupo). Para comparar grupos de tamanhos",
      "diferentes, prefira proporções ou a aba Palavras-chave."),
    tfidf = if (!tem_grupo) paste(
      "TF-IDF somado: o TF-IDF é calculado para cada termo em cada documento, como contagem no documento × log10(número",
      "de documentos / documentos que contêm o termo), e depois somado em todos os documentos. A soma equivale à",
      "frequência total do termo × IDF: destaca termos frequentes, mas concentrados em poucos documentos. Ela não diz",
      "QUAL documento o termo caracteriza; para isso, use \"TF-IDF por documento\". Termos presentes em todos os",
      "documentos têm IDF zero e não aparecem. Um documento longo que repete muito uma palavra pode dominar o ranking.")
    else paste0(
      "TF-IDF entre grupos: os textos de cada grupo são juntados e tratados como um único documento; o TF-IDF é ",
      "contagem no grupo × log10(número de grupos / grupos que usam o termo). Mostra os termos que caracterizam cada ",
      "grupo em relação aos outros. Termos usados por todos os grupos recebem peso zero",
      if (!is.na(n_grupos) && n_grupos == 2) "; com só 2 grupos, só aparecem termos exclusivos de um deles" else "",
      ". A coluna Documentos informa em quantos textos do grupo o termo aparece: um termo alto que aparece em um só ",
      "texto reflete aquele texto, não o grupo. Para testar se a diferença é estatisticamente relevante, use a aba ",
      "Análise lexical → Palavras-chave."),
    tfidf_doc = paste(
      "TF-IDF por documento: para cada documento, os termos com maior TF-IDF, isto é, frequentes nele e raros nos",
      "demais. É o uso clássico do TF-IDF: mostra o que caracteriza cada texto. A coluna Documentos informa em quantos",
      "documentos do corpus o termo aparece."))
}

# ---- Sentimento ---------------------------------------------
# (dicionários: ver R/lexicos.R)

# v1.5.6: léxicos de POLARIDADE (pesos só -1, 0 e +1) e de INTENSIDADE (pesos
# graduados, como o AFINN, de -5 a +5) são tratados separadamente.
#  Polaridade: positivas/negativas = nº de ocorrências; índice = (P - N) / (P + N).
#  Intensidade: positivas/negativas = soma das intensidades; índice = saldo / soma
#  das intensidades absolutas; intensidade média = saldo / nº de palavras encontradas.
tipo_lexico <- function(lex) {
  if (quanteda::is.dictionary(lex)) return("polaridade")
  w <- suppressWarnings(as.numeric(lex$polaridade))
  w <- w[!is.na(w)]
  if (length(w) && all(w %in% c(-1, 0, 1))) "polaridade" else "intensidade"
}

# v1.5.7: ocorrências de uma chave de dicionário, com expressões de várias palavras.
# As expressões (ex.: "not good*", "at odds") são unidas num só token antes da
# contagem; as palavras simples são selecionadas por padrão glob (ex.: "abandon*").
# Devolve um dfm só com os termos encontrados daquela chave.
dfm_chave <- function(toks, valores) {
  valores <- unique(tolower(as.character(unlist(valores))))
  multi <- valores[grepl(" ", valores, fixed = TRUE)]
  simples <- valores[!grepl(" ", valores, fixed = TRUE)]
  if (length(multi))
    toks <- quanteda::tokens_compound(toks, quanteda::phrase(multi), concatenator = " ",
                                      valuetype = "glob", case_insensitive = TRUE)
  d <- quanteda::dfm(toks, tolower = TRUE)
  f <- quanteda::featnames(d)
  sel <- grepl(" ", f, fixed = TRUE)   # tokens com espaço só surgem da união acima
  if (length(simples))
    sel <- sel | f %in% quanteda::featnames(quanteda::dfm_select(d, pattern = simples, valuetype = "glob"))
  d[, sel]
}

# v1.5.7: Lexicoder (LSD2015) com tratamento de negações (Young e Soroka, 2012).
# positivas = positive - neg_positive   ("not good" anula o "good")
# negativas = negative - neg_negative   ("not bad" anula o "bad")
# Sem negação, conta apenas positive e negative (agora incluindo as expressões
# de várias palavras, que o dfm_lookup da versão 1.4.0 não reconhecia).
contar_lsd <- function(toks, lex, negacao = TRUE) {
  chaves <- if (negacao) c("positive", "negative", "neg_positive", "neg_negative") else c("positive", "negative")
  sinal <- c(positive = 1, negative = -1, neg_positive = -1, neg_negative = 1)
  ds <- lapply(chaves, function(k) dfm_chave(toks, lex[[k]]))
  names(ds) <- chaves
  cont <- lapply(ds, function(x) as.numeric(Matrix::rowSums(x)))
  pal <- do.call(rbind, lapply(chaves, function(k) {
    f <- quanteda::featfreq(ds[[k]])
    if (!length(f)) return(NULL)
    data.frame(termo = names(f), ocorrencias = as.numeric(f), polaridade = unname(sinal[k]),
               chave = k, stringsAsFactors = FALSE)
  }))
  if (is.null(pal)) pal <- data.frame(termo = character(), ocorrencias = numeric(), polaridade = numeric(), chave = character())
  pos <- cont$positive; neg <- cont$negative
  n_negpos <- if (negacao) cont$neg_positive else 0 * pos
  n_negneg <- if (negacao) cont$neg_negative else 0 * neg
  list(pos = pmax(pos - n_negpos, 0), neg = pmax(neg - n_negneg, 0),
       neg_positivas = n_negpos, neg_negativas = n_negneg, palavras = pal)
}

calcular_sentimento <- function(toks_base, lex, negacao = TRUE) {
  d <- quanteda::dfm(toks_base, tolower = TRUE)
  palavras_doc <- as.numeric(quanteda::ntoken(d))
  tipo <- tipo_lexico(lex)
  extra <- NULL
  if (quanteda::is.dictionary(lex)) {
    negacao <- isTRUE(negacao) && all(c("neg_positive", "neg_negative") %in% names(lex))
    r <- contar_lsd(toks_base, lex, negacao)
    pos <- r$pos; neg <- r$neg
    n_pos <- pos; n_neg <- neg
    saldo <- pos - neg
    pal <- r$palavras[, c("termo", "ocorrencias", "polaridade")]
    if (negacao) extra <- data.frame(neg_positivas = r$neg_positivas, neg_negativas = r$neg_negativas)
  } else {
    lex$termo <- tolower(trimws(lex$termo))
    lex <- lex[!is.na(lex$polaridade) & nzchar(lex$termo) & !grepl("\\s", lex$termo), ]
    if (!nrow(lex)) stop("O léxico não tem termos válidos.")
    w <- tapply(lex$polaridade, lex$termo, mean)
    comuns <- intersect(quanteda::featnames(d), names(w))
    if (!length(comuns)) stop("Nenhuma palavra do léxico foi encontrada nos textos.")
    m <- d[, comuns]
    wv <- as.numeric(w[comuns])
    n_pos <- as.numeric(m %*% as.numeric(wv > 0))     # ocorrências de palavras positivas
    n_neg <- as.numeric(m %*% as.numeric(wv < 0))
    if (tipo == "intensidade") {
      pos <- as.numeric(m %*% pmax(wv, 0))            # soma das intensidades positivas
      neg <- as.numeric(m %*% pmax(-wv, 0))           # soma das intensidades negativas (em módulo)
    } else {
      pos <- n_pos; neg <- n_neg
    }
    saldo <- as.numeric(m %*% wv)
    pal <- data.frame(termo = comuns, ocorrencias = as.numeric(quanteda::featfreq(m)), polaridade = wv)
  }
  pal$contribuicao <- pal$ocorrencias * pal$polaridade
  pal <- pal[pal$ocorrencias > 0 & pal$polaridade != 0, ]
  indice <- ifelse(pos + neg > 0, (pos - neg) / (pos + neg), 0)
  docs <- data.frame(doc_id = quanteda::docnames(d), palavras = palavras_doc,
                     positivas = pos, negativas = neg, saldo = saldo,
                     por100 = ifelse(palavras_doc > 0, 100 * saldo / palavras_doc, 0),
                     indice = indice, stringsAsFactors = FALSE)
  if (!is.null(extra)) docs <- cbind(docs, extra)
  if (tipo == "intensidade") {
    docs$palavras_encontradas <- n_pos + n_neg
    docs$intensidade_media <- ifelse(n_pos + n_neg > 0, saldo / (n_pos + n_neg), NA_real_)
  }
  list(docs = cbind(docs, quanteda::docvars(d)), palavras = pal[order(-abs(pal$contribuicao)), ], tipo = tipo)
}

# Rótulos das colunas conforme o tipo de léxico (app, relatório e CSV)
rotulos_sentimento <- function(tipo) {
  if (identical(tipo, "intensidade")) c(
    positivas = "Intensidade positiva (soma)", negativas = "Intensidade negativa (soma)",
    saldo = "Saldo de intensidade", por100 = "Saldo/100 palavras", indice = "Índice ponderado (-1 a 1)",
    palavras_encontradas = "Palavras do léxico", intensidade_media = "Intensidade média")
  else c(positivas = "Positivas", negativas = "Negativas", saldo = "Saldo", por100 = "Saldo/100 palavras",
         indice = "Índice (-1 a 1)", neg_positivas = "Positivas negadas", neg_negativas = "Negativas negadas")
}

nota_sentimento <- function(tipo, negacao = NULL) {
  if (identical(tipo, "intensidade")) paste(
    "Léxico de INTENSIDADE: cada palavra tem um peso graduado (no AFINN, de -5 a +5). Positivas e negativas são somas",
    "de intensidades; o saldo é a soma dos pesos; o índice ponderado é saldo / (intensidade positiva + negativa) e vai",
    "de -1 a 1; a intensidade média é o saldo dividido pelo número de palavras do léxico encontradas no documento.")
  else paste(
    "Léxico de POLARIDADE: cada palavra é só positiva (+1) ou negativa (-1). Positivas e negativas são contagens de",
    "ocorrências; o saldo é positivas - negativas; o índice, (P - N) / (P + N), vai de -1 (só negativas) a 1 (só positivas).",
    if (isTRUE(negacao)) paste(
      "Negações tratadas (Lexicoder): cada expressão negada (ex.: \"not good\") é descontada das positivas, e cada",
      "negativa negada (ex.: \"not bad\") é descontada das negativas, como recomendam Young e Soroka (2012).",
      "Na tabela de palavras, as expressões negadas aparecem com o sinal do desconto.")
    else if (identical(negacao, FALSE)) "Negações não tratadas: \"not good\" conta como uma palavra positiva.")
}

# ---- Tópicos (LDA) ------------------------------------------
estimar_topicos <- function(d, k = 5, metodo = "VEM", semente = 1234, n_termos = 10) {
  d <- quanteda::dfm_subset(d, quanteda::ntoken(d) > 0)
  if (quanteda::ndoc(d) < 3) stop("são necessários ao menos 3 documentos com termos.")
  dtm <- quanteda::convert(d, to = "topicmodels")
  ctrl <- if (metodo == "Gibbs") list(seed = semente, burnin = 500, iter = 1000) else list(seed = semente)
  mod <- topicmodels::LDA(dtm, k = k, method = metodo, control = ctrl)
  post <- topicmodels::posterior(mod)
  beta <- post$terms
  theta <- post$topics
  n_termos <- min(n_termos, ncol(beta))
  termos <- do.call(rbind, lapply(seq_len(k), function(t) {
    b <- sort(beta[t, ], decreasing = TRUE)[seq_len(n_termos)]
    data.frame(topico = t, termo = names(b), prob = as.numeric(b), stringsAsFactors = FALSE)
  }))
  rotulos <- vapply(seq_len(k), function(t) paste(utils::head(termos$termo[termos$topico == t], 5), collapse = ", "), "")
  docs <- data.frame(doc_id = quanteda::docnames(d), round(theta, 4), check.names = FALSE)
  names(docs)[-1] <- paste("Tópico", seq_len(k))
  docs$dominante <- paste("Tópico", max.col(theta, ties.method = "first"))
  list(termos = termos, docs = docs, theta = theta, k = k,
       rotulos = data.frame(topico = paste("Tópico", seq_len(k)), termos_principais = rotulos),
       docvars = quanteda::docvars(d))
}

# ---- Similaridade do cosseno --------------------------------
calcular_similaridade <- function(d, tfidf = TRUE) {
  d <- quanteda::dfm_subset(d, quanteda::ntoken(d) > 0)
  if (quanteda::ndoc(d) < 2) stop("são necessários ao menos 2 documentos com termos.")
  if (tfidf) d <- quanteda::dfm_tfidf(d)
  as.matrix(quanteda.textstats::textstat_simil(d, method = "cosine", margin = "documents"))
}

pares_similares <- function(m) {
  idx <- which(upper.tri(m), arr.ind = TRUE)
  p <- data.frame(documento_a = rownames(m)[idx[, 1]], documento_b = colnames(m)[idx[, 2]],
                  similaridade = m[idx], stringsAsFactors = FALSE)
  p[order(-p$similaridade), ]
}

# ---- Escalonamento ------------------------------------------
estimar_wordfish <- function(d, esq, dir) {
  d <- quanteda::dfm_subset(d, quanteda::ntoken(d) > 0)
  if (quanteda::ndoc(d) < 3) stop("o Wordfish precisa de ao menos 3 documentos.")
  i <- match(esq, quanteda::docnames(d))
  j <- match(dir, quanteda::docnames(d))
  if (is.na(i) || is.na(j) || i == j) stop("escolha dois documentos diferentes para orientar o eixo.")
  wf <- quanteda.textmodels::textmodel_wordfish(d, dir = c(i, j))
  docs <- data.frame(doc_id = quanteda::docnames(d), posicao = as.numeric(wf$theta),
                     ep = as.numeric(wf$se.theta), tipo = "Estimado", stringsAsFactors = FALSE)
  pal <- data.frame(termo = wf$features %||% quanteda::featnames(d), beta = as.numeric(wf$beta), psi = as.numeric(wf$psi),
                    stringsAsFactors = FALSE)
  list(metodo = "wordfish", docs = cbind(docs, quanteda::docvars(d)), palavras = pal)
}

estimar_wordscores <- function(d, refs, valores, rescaling = "none") {
  d <- quanteda::dfm_subset(d, quanteda::ntoken(d) > 0)
  if (length(refs) < 2) stop("escolha ao menos dois textos de referência.")
  if (anyNA(valores)) stop("informe a posição de todos os textos de referência.")
  if (length(unique(valores)) < 2) stop("as posições de referência precisam ser diferentes entre si.")
  y <- rep(NA_real_, quanteda::ndoc(d))
  names(y) <- quanteda::docnames(d)
  if (!all(refs %in% names(y))) stop("algum texto de referência ficou sem termos após o processamento.")
  y[refs] <- valores
  if (rescaling == "lbg" && sum(is.na(y)) < 2)
    stop("o reescalonamento LBG exige ao menos dois textos que não sejam referência.")
  ws <- quanteda.textmodels::textmodel_wordscores(d, y = unname(y))
  pr <- suppressWarnings(stats::predict(ws, se.fit = TRUE, rescaling = rescaling))
  fit <- if (is.list(pr)) pr$fit else pr
  if (is.matrix(fit)) fit <- fit[, 1]
  se <- if (is.list(pr) && !is.null(pr$se.fit)) pr$se.fit else NA_real_
  docs <- data.frame(doc_id = quanteda::docnames(d), posicao = as.numeric(fit), ep = as.numeric(se),
                     tipo = ifelse(is.na(y), "Texto virgem", "Referência"), stringsAsFactors = FALSE)
  pal <- data.frame(termo = names(ws$wordscores), escore = as.numeric(ws$wordscores), stringsAsFactors = FALSE)
  list(metodo = "wordscores", docs = cbind(docs, quanteda::docvars(d)),
       palavras = pal[order(pal$escore), ], referencias = stats::setNames(valores, refs))
}
