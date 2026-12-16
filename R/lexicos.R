# =============================================================
# Lexia: catálogo e carregamento dos dicionários de sentimento e emoção
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
#
# Dicionários com termos de uso NÃO são distribuídos com o Lexia:
# são baixados das fontes oficiais somente depois que o usuário
# aceita os termos na interface, e ficam guardados no computador.
# =============================================================

URL_NRC_PAGINA <- "https://saifmohammad.com/WebPages/NRC-Emotion-Lexicon.htm"
URL_NRC_LEXICOS <- "https://www.saifmohammad.com/WebPages/lexicons.html"
URL_NRC_ZIP <- "http://saifmohammad.com/WebDocs/Lexicons/NRC-Emotion-Lexicon.zip"

TERMOS_NRC <- paste(
  "Uso gratuito para pesquisa e ensino. Uso comercial exige licença do",
  "National Research Council Canada (NRC). Cite os autores e leia a declaração de ética do NRC.")

CATALOGO_LEXICOS <- list(
  oplexicon = list(nome = "OpLexicon 3.0", idiomas = "pt", tipo = "Polaridade", escala = "polaridade (-1, 0, +1)",
    descricao = "Cerca de 32 mil palavras do português com polaridade -1, 0 ou 1.",
    citacao = "Souza, M.; Vieira, R.; Busetti, D.; Chishman, R.; Alves, I. M. (2011). Construction of a Portuguese opinion lexicon from multiple resources. STIL."),
  sentilex = list(nome = "SentiLex-PT 02", idiomas = "pt", tipo = "Polaridade", escala = "polaridade (-1, 0, +1)",
    descricao = "Palavras do português com polaridade; criado para opiniões sobre pessoas. Com lematização, usa a versão de lemas; sem lematização, a de formas flexionadas.",
    citacao = "Silva, M. J.; Carvalho, P.; Sarmento, L. (2012). Building a sentiment lexicon for social judgement mining. PROPOR."),
  lsd = list(nome = "Lexicoder (LSD2015)", idiomas = "en", tipo = "Polaridade", escala = "polaridade (positiva ou negativa)",
    descricao = "Desenvolvido para notícias e discursos políticos em inglês.",
    citacao = "Young, L.; Soroka, S. (2012). Affective news: the automated coding of sentiment in political texts. Political Communication, 29(2), 205-231."),
  afinn = list(nome = "AFINN-111", idiomas = "en", tipo = "Intensidade", escala = "intensidade (-5 a +5)",
    descricao = "Cerca de 2.500 palavras com notas de -5 a +5; bom para textos curtos.",
    termos = "Licença Open Database License (ODbL) 1.0. Cite o autor.",
    citacao = "Nielsen, F. Å. (2011). A new ANEW: evaluation of a word list for sentiment analysis in microblogs. ESWC Workshop."),
  bing = list(nome = "Bing (Hu e Liu)", idiomas = "en", tipo = "Polaridade", escala = "polaridade (positiva ou negativa)",
    descricao = "Cerca de 6.800 palavras classificadas como positivas ou negativas.",
    termos = "Uso com citação dos autores.",
    citacao = "Hu, M.; Liu, B. (2004). Mining and summarizing customer reviews. KDD."),
  loughran = list(nome = "Loughran-McDonald", idiomas = "en", tipo = "Polaridade", escala = "polaridade (positiva ou negativa) + categorias",
    descricao = "Para textos financeiros e econômicos; inclui incerteza, litígio e restrição.",
    termos = "Uso acadêmico livre. Uso comercial exige licença dos autores.",
    citacao = "Loughran, T.; McDonald, B. (2011). When is a liability not a liability? Textual analysis, dictionaries, and 10-Ks. Journal of Finance, 66(1), 35-65."),
  nrc = list(nome = "NRC EmoLex", idiomas = "todos", tipo = "Emoções", escala = "associação sim/não (contagem por 100 palavras)",
    descricao = "8 emoções (raiva, medo, antecipação, confiança, surpresa, tristeza, alegria, nojo) e polaridade.",
    termos = TERMOS_NRC, url = URL_NRC_PAGINA,
    citacao = "Mohammad, S. M.; Turney, P. D. (2013). Crowdsourcing a word-emotion association lexicon. Computational Intelligence, 29(3), 436-465."),
  nrc_eil = list(nome = "NRC Emotion Intensity", idiomas = "en", tipo = "Emoções (intensidade)", escala = "intensidade (0 a 1; média das palavras encontradas)",
    descricao = "Intensidade (0 a 1) de raiva, medo, tristeza e alegria.",
    termos = TERMOS_NRC, url = URL_NRC_LEXICOS,
    citacao = "Mohammad, S. M. (2018). Word affect intensities. LREC."),
  nrc_vad = list(nome = "NRC VAD", idiomas = "en", tipo = "Emoções (intensidade)", escala = "intensidade (média das palavras encontradas)",
    descricao = "Valência, excitação e dominância de cada palavra.",
    termos = TERMOS_NRC, url = URL_NRC_LEXICOS,
    citacao = "Mohammad, S. M. (2018). Obtaining reliable human ratings of valence, arousal, and dominance for 20,000 English words. ACL."),
  proprio = list(nome = "Meu próprio léxico (planilha)", idiomas = "todos", tipo = "Polaridade ou intensidade", escala = "detectada pelos pesos: só -1, 0 e +1 = polaridade; outros valores = intensidade",
    descricao = "Planilha com duas colunas: termo e polaridade.",
    citacao = "Léxico próprio fornecido pela pesquisadora.")
)

TRAD_CAT <- c(
  anger = "Raiva", anticipation = "Antecipação", disgust = "Nojo", fear = "Medo",
  joy = "Alegria", sadness = "Tristeza", surprise = "Surpresa", trust = "Confiança",
  valence = "Valência", arousal = "Excitação", dominance = "Dominância",
  uncertainty = "Incerteza", litigious = "Litigioso", constraining = "Restritivo",
  superfluous = "Supérfluo", positive = "Positivo", negative = "Negativo")
EMOCOES_NRC <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness", "surprise", "trust")
NOME_INGLES <- c(pt = "Portuguese", en = "English", es = "Spanish", fr = "French", it = "Italian", de = "German")

rotulo_cat <- function(x) {
  r <- unname(TRAD_CAT[x])
  r[is.na(r)] <- x[is.na(r)]
  r
}

precisa_termos <- function(id) !is.null(CATALOGO_LEXICOS[[id]]$termos)

nome_lexico <- function(id, idioma = "en") {
  n <- CATALOGO_LEXICOS[[id]]$nome
  if (id == "nrc" && idioma != "en") n <- paste0(n, " (", nome_idioma(idioma), ", tradução automática)")
  n
}

# v1.5.7: só o Lexicoder (LSD2015) exige que a detecção automática indique inglês.
# Os demais léxicos só em inglês (AFINN, Bing, Loughran-McDonald, NRC Intensity e VAD)
# voltam a aparecer sempre que o idioma escolhido for o inglês, como antes da 1.5.6.
LEXICOS_EXIGEM_INGLES_DETECTADO <- c("lsd")

lexicos_disponiveis <- function(idioma, idioma_detectado = NULL) {
  ok <- vapply(CATALOGO_LEXICOS, function(x) idioma %in% x$idiomas || identical(x$idiomas, "todos"), logical(1))
  if (!is.null(idioma_detectado) && !identical(idioma_detectado, "en"))
    ok[names(CATALOGO_LEXICOS) %in% LEXICOS_EXIGEM_INGLES_DETECTADO] <- FALSE
  ids <- names(CATALOGO_LEXICOS)[ok]
  if (!tem_lexiconPT()) ids <- setdiff(ids, c("oplexicon", "sentilex"))
  tipos <- vapply(CATALOGO_LEXICOS[ids], function(x) x$tipo, "")
  grupos <- split(ids, factor(tipos, levels = unique(tipos)))
  lapply(grupos, function(g) as.list(stats::setNames(g, vapply(g, nome_lexico, "", idioma = idioma))))
}

pasta_cache <- function(...) {
  p <- file.path(tools::R_user_dir("lexia", which = "cache"), ...)
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
  # v1.6.0: em servidores sem pasta de usuário gravável, usa a pasta temporária
  if (!dir.exists(p) || file.access(p, 2) != 0) {
    p <- file.path(tempdir(), "lexia-cache", ...)
    dir.create(p, recursive = TRUE, showWarnings = FALSE)
  }
  p
}

dados_pacote <- function(nome, pacote) {
  e <- new.env()
  utils::data(list = nome, package = pacote, envir = e)
  e[[nome]]
}

# ---- textdata (AFINN, Bing, Loughran, NRC EIL, NRC VAD) ------
# Só é chamado depois que o usuário aceita os termos na interface.
carregar_textdata <- function(nome) {
  if (!requireNamespace("textdata", quietly = TRUE))
    stop("instale o pacote textdata: install.packages('textdata').")
  f <- getExportedValue("textdata", paste0("lexicon_", nome))
  manual <- sprintf("No console do R, rode textdata::lexicon_%s() e responda 1 para aceitar a licença; depois tente de novo.", nome)
  pasta <- as.character(f(return_path = TRUE))
  if (length(list.files(pasta, pattern = "\\.rds$"))) return(as.data.frame(f()))
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  baixar <- tryCatch(utils::getFromNamespace("download_functions", "textdata")[[nome]], error = function(e) NULL)
  if (is.null(baixar)) stop(manual)
  tryCatch({
    baixar(pasta)
    as.data.frame(f(manual_download = TRUE))
  }, error = function(e) stop(paste("download automático falhou.", manual)))
}

# ---- NRC EmoLex (todas as línguas) ----------------------------
ler_nrc_longo <- function(arquivo) {
  x <- utils::read.delim(arquivo, header = FALSE, quote = "", stringsAsFactors = FALSE,
                         col.names = c("termo", "categoria", "valor"), encoding = "UTF-8")
  x <- x[suppressWarnings(as.numeric(x$valor)) %in% 1 & x$categoria %in% c(EMOCOES_NRC, "positive", "negative"), ]
  x[, c("termo", "categoria")]
}

ler_nrc_largo <- function(df, idioma) {
  nm <- tolower(names(df))
  emo <- c(EMOCOES_NRC, "positive", "negative")
  cols <- match(emo, nm)
  if (anyNA(cols)) stop("formato do arquivo NRC não reconhecido.")
  if (idioma == "en") {
    col_t <- grep("english", nm)[1]
  } else {
    cand <- setdiff(grep(paste0(tolower(NOME_INGLES[[idioma]]), "|\\(", idioma, "\\)"), nm), cols)
    if (!length(cand)) cand <- setdiff(seq_along(nm), c(cols, grep("english", nm)))
    col_t <- cand[1]
  }
  if (is.na(col_t)) stop("não encontrei a coluna de palavras do idioma no arquivo NRC.")
  termos <- as.character(df[[col_t]])
  do.call(rbind, lapply(seq_along(emo), function(i) {
    v <- suppressWarnings(as.numeric(df[[cols[i]]]))
    data.frame(termo = termos[!is.na(v) & v == 1], categoria = emo[i], stringsAsFactors = FALSE)
  }))
}

ler_nrc_arquivos <- function(arqs, idioma) {
  base <- basename(arqs)
  if (idioma == "en") {
    f <- arqs[grepl("Wordlevel.*\\.txt$", base, ignore.case = TRUE)]
    if (length(f)) return(ler_nrc_longo(f[1]))
  }
  f <- arqs[grepl(paste0("^", NOME_INGLES[[idioma]], "-NRC-EmoLex\\.txt$"), base, ignore.case = TRUE)]
  if (length(f)) {
    return(ler_nrc_largo(utils::read.delim(f[1], check.names = FALSE, quote = "", encoding = "UTF-8",
                                           stringsAsFactors = FALSE), idioma))
  }
  f <- arqs[grepl("\\.xlsx$", base, ignore.case = TRUE) & !grepl("older|^~", arqs, ignore.case = TRUE)]
  if (length(f)) return(ler_nrc_largo(as.data.frame(readxl::read_excel(f[1])), idioma))
  stop("não encontrei o arquivo deste idioma no pacote do NRC.")
}

ler_nrc_enviado <- function(arquivo, idioma) {
  ext <- tolower(tools::file_ext(arquivo$name))
  if (ext == "zip") {
    destino <- tempfile("nrc_")
    utils::unzip(arquivo$datapath, exdir = destino)
    return(ler_nrc_arquivos(list.files(destino, recursive = TRUE, full.names = TRUE), idioma))
  }
  if (ext == "xlsx") return(ler_nrc_largo(as.data.frame(readxl::read_excel(arquivo$datapath)), idioma))
  primeira <- readLines(arquivo$datapath, n = 1, warn = FALSE, encoding = "UTF-8")
  if (length(strsplit(primeira, "\t")[[1]]) == 3) return(ler_nrc_longo(arquivo$datapath))
  ler_nrc_largo(utils::read.delim(arquivo$datapath, check.names = FALSE, quote = "", encoding = "UTF-8",
                                  stringsAsFactors = FALSE), idioma)
}

obter_nrc <- function(idioma, arquivo = NULL) {
  if (!idioma %in% names(NOME_INGLES)) stop("idioma não suportado pelo NRC no Lexia.")
  if (!is.null(arquivo)) return(ler_nrc_enviado(arquivo, idioma))
  pasta <- pasta_cache("nrc")
  arqs <- list.files(pasta, recursive = TRUE, full.names = TRUE)
  if (!any(grepl("EmoLex|Wordlevel", arqs, ignore.case = TRUE))) {
    zipf <- file.path(pasta, "NRC-Emotion-Lexicon.zip")
    tryCatch(utils::download.file(URL_NRC_ZIP, zipf, mode = "wb", quiet = TRUE), error = function(e) NULL)
    if (!file.exists(zipf) || file.size(zipf) < 10000) {
      unlink(zipf)
      stop("não foi possível baixar o NRC EmoLex. Baixe o pacote .zip na página do NRC e envie-o pelo campo 'arquivo do NRC'.")
    }
    utils::unzip(zipf, exdir = pasta)
    arqs <- list.files(pasta, recursive = TRUE, full.names = TRUE)
  }
  ler_nrc_arquivos(arqs, idioma)
}

montar_nrc <- function(longo) {
  longo$termo <- tolower(trimws(longo$termo))
  longo <- longo[!is.na(longo$termo) & nzchar(longo$termo) & !grepl("\\s", longo$termo), ]
  pol <- longo[longo$categoria %in% c("positive", "negative"), ]
  emo <- longo[longo$categoria %in% EMOCOES_NRC, ]
  list(polaridade = data.frame(termo = pol$termo, polaridade = ifelse(pol$categoria == "positive", 1, -1)),
       categorias = data.frame(termo = emo$termo, categoria = emo$categoria, peso = 1),
       modo = "contagem")
}

# ---- SentiLex-PT 02, formas flexionadas (v1.5.6) ---------------
# O pacote lexiconPT traz só a versão de lemas. A versão de formas flexionadas
# (SentiLex-flex-PT02.txt, licença CC BY) é enviada uma vez pela pessoa usuária
# e fica guardada no computador.
URL_SENTILEX <- "http://hdl.handle.net/11304/5a460083-d21a-4d12-89d8-b90f62eb5f3a"

ler_sentilex_flex <- function(caminho) {
  if (grepl("\\.zip$", caminho, ignore.case = TRUE)) {
    destino <- tempfile("sentilex_")
    utils::unzip(caminho, exdir = destino)
    f <- list.files(destino, pattern = "flex.*\\.txt$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if (!length(f)) stop("não encontrei o arquivo SentiLex-flex-PT02.txt dentro do .zip.")
    caminho <- f[1]
  }
  linhas <- readLines(caminho, warn = FALSE, encoding = "UTF-8")
  if (!all(stringi::stri_enc_isutf8(linhas))) linhas <- iconv(readLines(caminho, warn = FALSE), "latin1", "UTF-8")
  linhas <- linhas[grepl("POL:N0=", linhas, fixed = TRUE) & grepl(",", linhas, fixed = TRUE)]
  if (!length(linhas)) stop("o arquivo não parece ser o SentiLex-flex-PT02.txt (formato forma,lema.PoS=...;POL:N0=...).")
  termo <- sub(",.*$", "", linhas)
  pol <- suppressWarnings(as.numeric(sub("^.*POL:N0=(-?[0-9]+).*$", "\\1", linhas)))
  data.frame(termo = termo, polaridade = pol, stringsAsFactors = FALSE)
}

obter_sentilex_flex <- function(arquivo = NULL) {
  f <- file.path(pasta_cache("sentilex"), "sentilex_flex_PT02.rds")
  if (!is.null(arquivo)) {
    x <- ler_sentilex_flex(arquivo$datapath)
    saveRDS(x, f)
    return(x)
  }
  if (file.exists(f)) return(readRDS(f))
  stop(paste("para usar o SentiLex sem lematização, envie uma vez o arquivo SentiLex-flex-PT02.txt",
             "(ou o .zip do SentiLex-PT 02), disponível em", URL_SENTILEX,
             "- ou ative a lematização no pré-processamento."))
}

# ---- Carregamento unificado -----------------------------------
# Retorna list(polaridade = data.frame(termo, polaridade) | dicionário quanteda | NULL,
#              categorias = data.frame(termo, categoria, peso) | NULL,
#              modo = "contagem" (por 100 palavras) | "media" (média das palavras encontradas))
carregar_lexico <- function(id, idioma = "pt", arquivo_lex = NULL, arquivo_nrc = NULL, lematizado = FALSE,
                            arquivo_sentilex = NULL) {
  switch(id,
    oplexicon = {
      x <- dados_pacote("oplexicon_v3.0", "lexiconPT")
      list(polaridade = data.frame(termo = x$term, polaridade = as.numeric(as.character(x$polarity))))
    },
    sentilex = {
      # v1.5.6: lemas (lexiconPT) quando o texto foi lematizado; senão, formas flexionadas
      if (isTRUE(lematizado)) {
        x <- dados_pacote("sentiLex_lem_PT02", "lexiconPT")
        list(polaridade = data.frame(termo = x$term, polaridade = as.numeric(as.character(x$polarity))))
      } else {
        list(polaridade = obter_sentilex_flex(arquivo_sentilex))
      }
    },
    # v1.5.7: as quatro chaves (positive, negative, neg_positive, neg_negative),
    # para tratar as negações como recomendam Young e Soroka (2012)
    lsd = list(polaridade = quanteda::data_dictionary_LSD2015),
    proprio = {
      if (is.null(arquivo_lex)) stop("envie a planilha do léxico.")
      x <- ler_planilha(arquivo_lex$datapath, arquivo_lex$name)
      if (ncol(x) < 2) stop("o léxico precisa de duas colunas: termo e polaridade.")
      list(polaridade = data.frame(termo = as.character(x[[1]]),
             polaridade = suppressWarnings(as.numeric(gsub(",", ".", as.character(x[[2]]))))))
    },
    afinn = {
      x <- carregar_textdata("afinn")
      names(x) <- tolower(names(x))
      list(polaridade = data.frame(termo = x$word, polaridade = as.numeric(x$value)))
    },
    bing = {
      x <- carregar_textdata("bing")
      names(x) <- tolower(names(x))
      list(polaridade = data.frame(termo = x$word, polaridade = ifelse(x$sentiment == "positive", 1, -1)))
    },
    loughran = {
      x <- carregar_textdata("loughran")
      names(x) <- tolower(names(x))
      pol <- x[x$sentiment %in% c("positive", "negative"), ]
      cat_ <- x[!x$sentiment %in% c("positive", "negative"), ]
      list(polaridade = data.frame(termo = pol$word, polaridade = ifelse(pol$sentiment == "positive", 1, -1)),
           categorias = data.frame(termo = cat_$word, categoria = cat_$sentiment, peso = 1),
           modo = "contagem")
    },
    nrc = montar_nrc(obter_nrc(idioma, arquivo_nrc)),
    nrc_eil = {
      x <- carregar_textdata("nrc_eil")
      names(x) <- tolower(names(x))
      list(categorias = data.frame(termo = x$term, categoria = tolower(x$affectdimension),
                                   peso = as.numeric(x$score)),
           modo = "media")  # v1.5.6: intensidade = média das palavras encontradas
    },
    nrc_vad = {
      x <- carregar_textdata("nrc_vad")
      names(x) <- tolower(names(x))
      col_t <- intersect(c("word", "term"), names(x))[1]
      dims <- intersect(c("valence", "arousal", "dominance"), names(x))
      list(categorias = do.call(rbind, lapply(dims, function(dd)
             data.frame(termo = x[[col_t]], categoria = dd, peso = as.numeric(x[[dd]])))),
           modo = "media")
    },
    stop("léxico desconhecido.")
  )
}

# ---- Emoções / categorias ---------------------------------------
# v1.5.8 (modo "media", léxicos de intensidade):
# - limiar: só entram palavras com intensidade >= limiar (0 = todas). Teodorescu e
#   Mohammad (2023) acharam melhores medidas de raiva, medo, alegria e tristeza com
#   cortes de 0,33 a 0,5. Usado só no NRC Emotion Intensity (o VAD é bipolar).
# - min_palavras: cada documento ganha, por categoria, o número de ocorrências de
#   palavras do léxico usadas na média (colunas "(n)"); documentos com menos que
#   min_palavras em alguma categoria são listados em $poucas (médias instáveis).
calcular_categorias <- function(toks_base, cats, modo = "contagem", limiar = 0, min_palavras = 10) {
  d <- quanteda::dfm(toks_base, tolower = TRUE)
  cats$termo <- tolower(trimws(as.character(cats$termo)))
  cats <- cats[!is.na(cats$peso) & !is.na(cats$termo) & nzchar(cats$termo) & !grepl("\\s", cats$termo), ]
  limiar <- if (modo == "media") max(0, as.numeric(limiar %||% 0), na.rm = TRUE) else 0
  if (limiar > 0) {
    cats <- cats[cats$peso >= limiar, ]
    if (!nrow(cats)) stop("nenhuma palavra do léxico tem intensidade igual ou acima do limiar escolhido.")
  }
  palavras_doc <- as.numeric(quanteda::ntoken(d))
  u <- unique(cats$categoria)
  niveis <- c(intersect(names(TRAD_CAT), u), setdiff(u, names(TRAD_CAT)))
  agregar <- if (modo == "media") mean else max
  valores <- list()
  contagens <- list()
  top <- list()
  for (k in niveis) {
    sub <- cats[cats$categoria == k, ]
    w <- tapply(sub$peso, sub$termo, agregar)
    comuns <- intersect(quanteda::featnames(d), names(w))
    if (!length(comuns)) {
      valores[[k]] <- rep(if (modo == "media") NA_real_ else 0, quanteda::ndoc(d))
      contagens[[k]] <- rep(0, quanteda::ndoc(d))
      next
    }
    m <- d[, comuns]
    wv <- as.numeric(w[comuns])
    soma <- as.numeric(m %*% wv)
    if (modo == "media") {
      n <- as.numeric(m %*% rep(1, length(comuns)))
      valores[[k]] <- ifelse(n > 0, soma / n, NA_real_)
      contagens[[k]] <- n
    } else {
      valores[[k]] <- ifelse(palavras_doc > 0, 100 * soma / palavras_doc, 0)
    }
    ff <- as.numeric(quanteda::featfreq(m))
    contrib <- ff * wv
    o <- order(-contrib)[seq_len(min(10, length(comuns)))]
    o <- o[ff[o] > 0]
    if (length(o)) top[[k]] <- data.frame(categoria = rotulo_cat(k), termo = comuns[o],
                                           ocorrencias = ff[o], contribuicao = contrib[o],
                                           stringsAsFactors = FALSE)
  }
  if (!length(top)) stop("nenhuma palavra do léxico foi encontrada nos textos.")
  tab <- as.data.frame(valores, check.names = FALSE)
  names(tab) <- rotulo_cat(niveis)
  docs <- cbind(data.frame(doc_id = quanteda::docnames(d), stringsAsFactors = FALSE), tab)
  cols_n <- character()
  poucas <- NULL
  if (modo == "media") {
    tn <- as.data.frame(contagens[niveis], check.names = FALSE)
    cols_n <- paste(rotulo_cat(niveis), "(n)")
    names(tn) <- cols_n
    docs <- cbind(docs, tn)
    min_palavras <- max(1, as.numeric(min_palavras %||% 10), na.rm = TRUE)
    menor <- apply(as.matrix(tn), 1, min)
    poucas <- docs$doc_id[menor < min_palavras]
  }
  list(docs = cbind(docs, quanteda::docvars(d)), palavras = do.call(rbind, top),
       categorias = rotulo_cat(niveis), modo = modo, colunas_n = cols_n,
       limiar = limiar, min_palavras = if (modo == "media") min_palavras else NULL, poucas = poucas)
}
