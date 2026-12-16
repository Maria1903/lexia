# =============================================================
# Lexia: análise de redes (construção, métricas e visualização)
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
# =============================================================

TIPOS_REDE <- c(
  palavras   = "Co-ocorrência de palavras",
  bigramas   = "Bigramas (sequência de palavras)",
  documentos = "Documentos semelhantes",
  mencoes    = "Menções e hashtags",
  metadado   = "Metadado – termo")

.lista_remover <- function(p) {
  r <- c(if (isTRUE(p$rm_stop)) stopwords::stopwords(p$idioma, source = "snowball"), p$stop_extra)
  if (isTRUE(p$rm_acento)) r <- unique(c(r, stringi::stri_trans_general(r, "Latin-ASCII")))
  r
}

arestas_de_matriz <- function(m, minimo) {
  idx <- which(upper.tri(m) & m >= minimo & m > 0, arr.ind = TRUE)
  data.frame(from = rownames(m)[idx[, 1]], to = colnames(m)[idx[, 2]], peso = m[idx],
             stringsAsFactors = FALSE)
}

# v1.5.9: medidas de associação para o peso das ligações de co-ocorrência.
# a = co-ocorrências do par; n_i, n_j = frequências de cada termo; N = total.
# No contexto "documento": a = documentos com os dois termos, n = documentos com o
# termo, N = número de documentos. No contexto "janela": a = co-ocorrências na
# janela, n = ocorrências do termo, N = total de palavras.
MEDIDAS_ASSOCIACAO <- c(
  contagem = "Contagem bruta",
  jaccard  = "Jaccard",
  dice     = "Dice",
  ppmi     = "Informação mútua pontual (PMI positiva)",
  npmi     = "PMI normalizada (NPMI)")

pesos_associacao <- function(m, freq, total, medida = "contagem") {
  if (medida == "contagem") return(m)
  fi <- as.numeric(freq[rownames(m)])
  soma <- outer(fi, fi, "+")
  prod <- outer(fi, fi)
  a <- m
  # Na janela, um par pode co-ocorrer mais vezes que a frequência do termo mais raro;
  # para Jaccard e Dice, a é limitado a esse valor, para que fiquem entre 0 e 1.
  if (medida %in% c("jaccard", "dice")) a <- pmin(a, outer(fi, fi, pmin))
  w <- switch(medida,
    jaccard = a / (soma - a),
    dice    = 2 * a / soma,
    ppmi    = log2(a * total / prod),
    npmi    = {
      v <- log2(a * total / prod) / (-log2(a / total))
      v[a > 0 & a >= total] <- 1            # par presente em todos os contextos
      v
    },
    stop("medida de associação desconhecida: ", medida))
  w[!is.finite(w) | w < 0] <- 0             # só associações positivas viram ligação
  dimnames(w) <- dimnames(m)
  w
}

# 1. Co-ocorrência de palavras ---------------------------------
# v1.5.10: distancia = "original" mede a janela no texto original (stopwords e termos
# excluídos ocupam posição, como lacunas); "conteudo" conta só as palavras que
# sobraram depois da limpeza (comportamento até a 1.5.9).
rede_palavras <- function(prep, contexto = "documento", janela = 5, n_nos = 50, min_peso = 2,
                          medida = "contagem", distancia = "original") {
  d <- prep$dfm
  if (quanteda::nfeat(d) < 2) stop("há poucos termos para montar a rede.")
  top <- names(quanteda::topfeatures(d, n_nos))
  distancia_usada <- NULL
  if (contexto == "janela") {
    usar_lacunas <- identical(distancia, "original") && !is.null(prep$tokens_lacunas)
    distancia_usada <- if (usar_lacunas) "original" else "conteudo"
    toks_janela <- if (usar_lacunas) prep$tokens_lacunas else prep$tokens
    f <- quanteda::fcm(toks_janela, context = "window", window = janela, tri = FALSE)
    m <- as.matrix(quanteda::fcm_select(f, pattern = top, valuetype = "fixed"))
    freq_assoc <- quanteda::featfreq(d)
    total <- sum(quanteda::ntoken(prep$tokens))
  } else {
    x <- methods::as(quanteda::dfm_select(d, pattern = top, valuetype = "fixed"), "dgCMatrix")
    x@x[] <- 1
    m <- as.matrix(Matrix::crossprod(x))
    freq_assoc <- quanteda::docfreq(d)
    total <- quanteda::ndoc(d)
  }
  m <- pmax(m, t(m))
  diag(m) <- 0
  w <- pesos_associacao(m, freq_assoc, total, medida)
  # O mínimo de co-ocorrências vale sempre para a contagem bruta; o peso é a medida escolhida.
  idx <- which(upper.tri(m) & m >= min_peso & m > 0 & w > 0, arr.ind = TRUE)
  ar <- data.frame(from = rownames(m)[idx[, 1]], to = colnames(m)[idx[, 2]], peso = w[idx],
                   coocorrencias = m[idx], stringsAsFactors = FALSE)
  freq <- quanteda::featfreq(d)
  rot_cont <- if (contexto == "janela") "Co-ocorrências na janela" else "Documentos em comum"
  list(nos = data.frame(id = rownames(m), label = rownames(m), valor = as.numeric(freq[rownames(m)]),
                        stringsAsFactors = FALSE),
       arestas = ar, dirigida = FALSE,
       rotulo_valor = "Frequência", medida = medida, distancia = distancia_usada,
       rotulo_peso = if (medida == "contagem") rot_cont else paste0(MEDIDAS_ASSOCIACAO[[medida]], " (", tolower(rot_cont), ")"))
}

# 2. Bigramas ---------------------------------------------------
rede_bigramas <- function(prep, p, n_arestas = 80, min_freq = 2) {
  toks <- prep$tokens_base
  remover <- .lista_remover(p)
  if (length(remover)) toks <- quanteda::tokens_remove(toks, remover, valuetype = "glob",
                                                       case_insensitive = TRUE, padding = TRUE)
  if (isTRUE(p$rm_acento)) {
    tp <- quanteda::types(toks)
    toks <- quanteda::tokens_replace(toks, tp, stringi::stri_trans_general(tp, "Latin-ASCII"), valuetype = "fixed")
    if (length(remover)) toks <- quanteda::tokens_remove(toks, remover, valuetype = "glob",
                                                         case_insensitive = TRUE, padding = TRUE)
  }
  ff <- quanteda::featfreq(quanteda::dfm(quanteda::tokens_ngrams(toks, n = 2, concatenator = " "), tolower = FALSE))
  partes <- strsplit(names(ff), " ", fixed = TRUE)
  ok <- lengths(partes) == 2 & vapply(partes, function(x) all(nzchar(x)), logical(1))
  if (!any(ok)) stop("nenhum bigrama encontrado.")
  ar <- data.frame(from = vapply(partes[ok], `[`, "", 1), to = vapply(partes[ok], `[`, "", 2),
                   peso = as.numeric(ff[ok]), stringsAsFactors = FALSE)
  ar <- ar[ar$peso >= min_freq, ]
  ar <- utils::head(ar[order(-ar$peso), ], n_arestas)
  termos <- unique(c(ar$from, ar$to))
  ft <- quanteda::featfreq(quanteda::dfm(toks, tolower = FALSE))
  val <- as.numeric(ft[termos])
  val[is.na(val)] <- 1
  list(nos = data.frame(id = termos, label = termos, valor = val, stringsAsFactors = FALSE),
       arestas = ar, dirigida = TRUE, rotulo_valor = "Frequência", rotulo_peso = "Vezes em sequência")
}

# 3. Documentos semelhantes ------------------------------------
rede_documentos <- function(prep, limiar = 0.2, tfidf = TRUE) {
  m <- calcular_similaridade(prep$dfm, tfidf = tfidf)
  diag(m) <- 0
  d <- prep$dfm
  pos <- match(rownames(m), quanteda::docnames(d))
  nos <- data.frame(id = rownames(m), label = rownames(m), valor = as.numeric(quanteda::ntoken(d))[pos],
                    stringsAsFactors = FALSE)
  dv <- quanteda::docvars(d)
  if (ncol(dv)) nos <- cbind(nos, dv[pos, , drop = FALSE])
  list(nos = nos, arestas = arestas_de_matriz(m, limiar), dirigida = FALSE,
       rotulo_valor = "Palavras", rotulo_peso = "Similaridade do cosseno")
}

# 4. Menções e hashtags ----------------------------------------
rede_mencoes <- function(corp, col_autor = "", min_peso = 1, n_nos = 60) {
  txt <- as.character(corp)
  marcas <- stringi::stri_extract_all_regex(txt, "[@#][\\p{L}\\p{N}_]+")
  marcas <- lapply(marcas, function(x) unique(tolower(x[!is.na(x)])))
  if (!sum(lengths(marcas))) stop("nenhuma @menção ou #hashtag foi encontrada nos textos.")
  freq <- sort(table(unlist(marcas)), decreasing = TRUE)
  top <- names(freq)[seq_len(min(n_nos, length(freq)))]
  if (nzchar(col_autor %||% "")) {
    autor <- as.character(quanteda::docvars(corp, col_autor))
    autor[is.na(autor) | !nzchar(autor)] <- "(sem autor)"
    pares <- do.call(rbind, lapply(seq_along(marcas), function(i) {
      t <- intersect(marcas[[i]], top)
      if (length(t)) data.frame(from = autor[i], to = t, stringsAsFactors = FALSE)
    }))
    if (is.null(pares)) stop("nenhuma menção entre as mais frequentes.")
    dirigida <- TRUE
    n_aut <- table(autor)
  } else {
    pares <- do.call(rbind, lapply(marcas, function(x) {
      t <- sort(intersect(x, top))
      if (length(t) >= 2) { cb <- utils::combn(t, 2); data.frame(from = cb[1, ], to = cb[2, ], stringsAsFactors = FALSE) }
    }))
    if (is.null(pares)) stop("nenhum texto tem duas ou mais menções/hashtags entre as mais frequentes.")
    dirigida <- FALSE
    n_aut <- NULL
  }
  pares$peso <- 1
  ar <- stats::aggregate(peso ~ from + to, data = pares, FUN = sum)
  ar <- ar[ar$peso >= min_peso, ]
  ids <- unique(c(ar$from, ar$to))
  val <- as.numeric(freq[ids])
  if (!is.null(n_aut)) val[is.na(val)] <- as.numeric(n_aut[ids[is.na(val)]])
  val[is.na(val)] <- 1
  tipo <- ifelse(startsWith(ids, "@"), "Menção", ifelse(startsWith(ids, "#"), "Hashtag", "Autor"))
  list(nos = data.frame(id = ids, label = ids, valor = val, tipo = tipo, stringsAsFactors = FALSE),
       arestas = ar, dirigida = dirigida, rotulo_valor = "Ocorrências",
       rotulo_peso = if (dirigida) "Vezes que mencionou" else "Textos em comum")
}

# 5. Metadado – termo ------------------------------------------
rede_metadado <- function(prep, var, k = 10, medida = "freq") {
  d <- prep$dfm
  grupos_rede_lexia_ <- as.character(quanteda::docvars(d, var))
  grupos_rede_lexia_[is.na(grupos_rede_lexia_)] <- "(sem valor)"
  dg <- quanteda::dfm_group(d, groups = grupos_rede_lexia_)
  w <- if (medida == "tfidf") quanteda::dfm_tfidf(dg) else quanteda::dfm_weight(dg, scheme = "prop")
  fn <- quanteda::featnames(w)
  ar <- do.call(rbind, lapply(quanteda::docnames(w), function(gr) {
    x <- as.numeric(w[gr, ])
    names(x) <- fn
    t <- utils::head(sort(x[x > 0], decreasing = TRUE), k)
    if (length(t)) data.frame(from = paste0("grupo::", gr), to = names(t), peso = as.numeric(t), stringsAsFactors = FALSE)
  }))
  if (is.null(ar)) stop("nenhum termo distintivo encontrado.")
  grupos <- quanteda::docnames(dg)
  termos <- unique(ar$to)
  ft <- quanteda::featfreq(d)
  nos <- rbind(
    data.frame(id = paste0("grupo::", grupos), label = grupos, valor = as.numeric(quanteda::ntoken(dg)),
               tipo = "Grupo", stringsAsFactors = FALSE),
    data.frame(id = termos, label = termos, valor = as.numeric(ft[termos]), tipo = "Termo", stringsAsFactors = FALSE))
  list(nos = nos, arestas = ar, dirigida = FALSE, rotulo_valor = "Frequência",
       rotulo_peso = if (medida == "tfidf") "Peso TF-IDF" else "Proporção no grupo")
}

# ---- Métricas e comunidades -----------------------------------
.nao_dirigida <- function(g) {
  f <- tryCatch(getExportedValue("igraph", "as_undirected"), error = function(e) igraph::as.undirected)
  f(g, mode = "collapse", edge.attr.comb = list(peso = "sum", "ignore"))
}

# v1.5.9: a semente é fixada antes do Louvain (que percorre os nós em ordem
# aleatória), para que a mesma rede gere sempre as mesmas comunidades, e a
# modularidade Q da partição é devolvida.
finalizar_rede <- function(rede, semente = 123) {
  ar <- rede$arestas
  if (is.null(ar) || !nrow(ar)) stop("nenhuma ligação atingiu o mínimo escolhido. Afrouxe os filtros.")
  if (nrow(ar) > 2000) ar <- utils::head(ar[order(-ar$peso), ], 2000)
  nos <- rede$nos[rede$nos$id %in% c(ar$from, ar$to), , drop = FALSE]
  for (cc in names(nos)) if (!is.numeric(nos[[cc]])) nos[[cc]] <- as.character(nos[[cc]])
  nos$valor[is.na(nos$valor)] <- 1
  rownames(nos) <- NULL
  g <- igraph::graph_from_data_frame(ar, directed = rede$dirigida, vertices = nos)
  gu <- if (rede$dirigida) .nao_dirigida(g) else g
  pu <- igraph::E(gu)$peso
  set.seed(as.integer(semente %||% 123))
  memb <- as.integer(igraph::membership(igraph::cluster_louvain(gu, weights = pu)))
  modularidade <- igraph::modularity(gu, memb, weights = pu)
  w <- igraph::E(g)$peso
  cent <- data.frame(
    id = igraph::V(g)$name,
    no = igraph::V(g)$label,
    grau = as.numeric(igraph::degree(g, mode = "all")),
    forca = as.numeric(igraph::strength(g, mode = "all", weights = w)),
    intermediacao = as.numeric(igraph::betweenness(g, weights = 1 / w, normalized = TRUE)),
    autovetor = as.numeric(suppressWarnings(igraph::eigen_centrality(gu, weights = pu)$vector)),
    comunidade = memb,
    stringsAsFactors = FALSE)
  nos$comunidade <- memb[match(nos$id, igraph::V(g)$name)]
  igraph::V(g)$comunidade <- memb
  cent <- cent[order(-cent$forca), ]
  resumo <- do.call(rbind, lapply(split(cent, cent$comunidade), function(x) {
    data.frame(comunidade = x$comunidade[1], nos = nrow(x),
               principais = paste(utils::head(x$no, 8), collapse = ", "), stringsAsFactors = FALSE)
  }))
  resumo <- resumo[order(-resumo$nos), ]
  c(rede[setdiff(names(rede), c("nos", "arestas"))],
    list(nos = nos, arestas = ar, g = g, cent = cent, comunidades = resumo,
         densidade = igraph::edge_density(g), modularidade = modularidade, semente = semente))
}

# ---- Visualização -----------------------------------------------
rede_vis <- function(rede, cor = "comunidade") {
  nos <- rede$nos
  grp <- if (!is.null(cor) && cor != "comunidade" && cor %in% names(nos)) as.character(nos[[cor]])
         else paste("Comunidade", nos$comunidade)
  grp[is.na(grp)] <- "(sem valor)"
  vn <- data.frame(
    id = nos$id, label = nos$label, value = nos$valor, group = grp,
    shape = if ("tipo" %in% names(nos)) ifelse(nos$tipo %in% c("Grupo", "Autor"), "box", "dot") else "dot",
    title = paste0("<b>", htmltools::htmlEscape(nos$label), "</b><br>", rede$rotulo_valor, ": ",
                   format_num(nos$valor, 0), "<br>Comunidade: ", nos$comunidade),
    stringsAsFactors = FALSE)
  ve <- data.frame(from = rede$arestas$from, to = rede$arestas$to, value = rede$arestas$peso,
                   title = paste0(rede$rotulo_peso, ": ", format(round(rede$arestas$peso, 3), decimal.mark = ","),
                                  if (!is.null(rede$arestas$coocorrencias) && !identical(rede$medida, "contagem"))
                                    paste0("<br>Co-ocorrências: ", rede$arestas$coocorrencias) else ""),
                   stringsAsFactors = FALSE)
  v <- visNetwork::visNetwork(vn, ve, width = "100%", height = "100%")
  v <- visNetwork::visIgraphLayout(v, layout = "layout_with_fr", randomSeed = 123)
  v <- visNetwork::visNodes(v, font = list(size = 18, face = "Segoe UI, Arial"), scaling = list(min = 8, max = 40))
  v <- visNetwork::visEdges(v, arrows = if (rede$dirigida) "to" else "",
                            color = list(color = "#A9B8C8", highlight = LEXIA_CORES$destaque, opacity = 0.7),
                            scaling = list(min = 1, max = 8), smooth = FALSE)
  v <- visNetwork::visOptions(v, highlightNearest = list(enabled = TRUE, degree = 1, hover = TRUE),
                              nodesIdSelection = list(enabled = TRUE, main = "Buscar nó"))
  visNetwork::visInteraction(v, navigationButtons = TRUE, tooltipDelay = 100)
}

desenhar_rede <- function(rede, max_rotulos = 60) {
  g <- rede$g
  set.seed(123)
  lay <- igraph::layout_with_fr(g, weights = igraph::E(g)$peso)
  com <- igraph::V(g)$comunidade
  pal <- paleta_grupos(max(com))
  val <- igraph::V(g)$valor
  val[is.na(val)] <- 1
  tam <- 3 + 12 * sqrt(val / max(val))
  forca <- rede$cent$forca[match(igraph::V(g)$name, rede$cent$id)]
  rot <- igraph::V(g)$label
  rot[!(seq_along(rot) %in% utils::head(order(-forca), max_rotulos))] <- NA
  pw <- igraph::E(g)$peso
  forma <- if (!is.null(igraph::V(g)$tipo)) ifelse(igraph::V(g)$tipo %in% c("Grupo", "Autor"), "square", "circle") else "circle"
  op <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(op))
  plot(g, layout = lay, vertex.size = tam, vertex.color = pal[com], vertex.frame.color = "white",
       vertex.shape = forma, vertex.label = rot, vertex.label.cex = 0.8, vertex.label.color = "grey15",
       vertex.label.family = "sans", edge.width = 0.4 + 4 * pw / max(pw),
       edge.color = grDevices::adjustcolor("grey50", 0.4),
       edge.arrow.size = if (rede$dirigida) 0.3 else 0)
}

# Leitura da modularidade Q (Newman e Girvan, 2004; Clauset, Newman e Moore, 2004)
ler_modularidade <- function(q) {
  if (is.null(q) || is.na(q)) return("")
  if (q < 0.3) "estrutura de comunidades fraca (Q < 0,3): os grupos se misturam bastante"
  else if (q < 0.5) "estrutura de comunidades moderada (Q entre 0,3 e 0,5)"
  else "estrutura de comunidades nítida (Q de 0,5 ou mais)"
}

descrever_janela <- function(janela, distancia) {
  if (identical(distancia, "original"))
    sprintf("até %d palavras de distância no texto original (stopwords e termos excluídos contam na distância; pontuação, não)", as.integer(janela))
  else sprintf("até %d palavras de conteúdo de distância (stopwords e termos excluídos não contam na distância)", as.integer(janela))
}
