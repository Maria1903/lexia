# =============================================================
# Lexia: análise lexical (descrição preliminar do corpus)
# Autoria: Prof.ª Dr.ª Maria do Carmo Soares de Lima
# =============================================================

# ---- 1. Esparsidade ------------------------------------------
resumo_matriz <- function(d) {
  data.frame(
    Medida = c("Documentos", "Termos (colunas)", "Células", "Células com valor",
               "Esparsidade", "Ocorrências", "Média de termos distintos por documento"),
    Valor = c(format_num(quanteda::ndoc(d)), format_num(quanteda::nfeat(d)),
              format_num(as.numeric(quanteda::ndoc(d)) * quanteda::nfeat(d)),
              format_num(sum(quanteda::docfreq(d))),
              paste0(format_num(100 * quanteda::sparsity(d), 2), "%"),
              format_num(sum(quanteda::ntoken(d))),
              format_num(mean(quanteda::ntype(d)), 1)),
    stringsAsFactors = FALSE)
}

# ---- 2. Curva de esparsidade -----------------------------------
curva_esparsidade <- function(d) {
  ff <- quanteda::featfreq(d)
  dfq <- quanteda::docfreq(d)
  nd <- quanteda::ndoc(d)
  cortes <- unique(c(1:10, 15, 20, 30, 50, 75, 100, 200, 500))
  cortes <- cortes[cortes <= max(ff)]
  por_freq <- do.call(rbind, lapply(cortes, function(t) {
    k <- ff >= t
    data.frame(corte = t, termos = sum(k),
               esparsidade = if (sum(k)) 1 - sum(dfq[k]) / (nd * sum(k)) else NA_real_)
  }))
  limites <- c(0.5, 0.6, 0.7, 0.8, 0.9, 0.95, 0.97, 0.98, 0.99, 0.995, 0.999, 1)
  por_esp <- do.call(rbind, lapply(limites, function(s) {
    k <- (1 - dfq / nd) <= s
    data.frame(limite = s, termos = sum(k),
               esparsidade = if (sum(k)) 1 - sum(dfq[k]) / (nd * sum(k)) else NA_real_)
  }))
  list(por_freq = por_freq, por_esp = por_esp)
}

g_curva_esparsidade <- function(cv) {
  d <- cv$por_freq
  longo <- rbind(data.frame(corte = d$corte, valor = d$termos, medida = "Vocabulário (termos)"),
                 data.frame(corte = d$corte, valor = 100 * d$esparsidade, medida = "Esparsidade (%)"))
  ggplot(longo, aes(x = corte, y = valor)) +
    geom_line(colour = LEXIA_CORES$primaria, linewidth = 1) +
    geom_point(colour = LEXIA_CORES$primaria, size = 2) +
    facet_wrap(~ medida, scales = "free_y") +
    scale_x_log10() +
    labs(x = "Frequência mínima do termo (escala log)", y = NULL) +
    tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey92"))
}

# ---- 3. Efeito de cada etapa ------------------------------------
.linha_etapa <- function(nome, toks) {
  d <- quanteda::dfm(toks, tolower = FALSE)
  data.frame(Etapa = nome, ocorrencias = sum(quanteda::ntoken(toks)), vocabulario = quanteda::nfeat(d),
             esparsidade = if (quanteda::nfeat(d)) quanteda::sparsity(d) else NA_real_,
             stringsAsFactors = FALSE)
}

# etapas_limpeza() foi removida na v1.5.0: as etapas agora são registradas
# dentro de preprocessar() (R/analises.R) e chegam prontas em prep$etapas.

g_etapas <- function(et) {
  et$Etapa <- factor(et$Etapa, levels = rev(et$Etapa))
  longo <- rbind(data.frame(Etapa = et$Etapa, valor = et$vocabulario, medida = "Vocabulário"),
                 data.frame(Etapa = et$Etapa, valor = et$ocorrencias, medida = "Ocorrências"))
  ggplot(longo, aes(x = valor, y = Etapa)) +
    geom_col(fill = LEXIA_CORES$primaria, width = 0.7) +
    geom_text(aes(label = format_num(valor)), hjust = -0.1, size = 3.3) +
    facet_wrap(~ medida, scales = "free_x") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
    labs(x = NULL, y = NULL) + tema_lexia()
}

# ---- 4 a 7. Estatísticas por documento --------------------------
# ---- Sílabas (v1.5.2: regras de hiato do português) -------------
# Cada grupo de vogais seguidas vale 1 sílaba; cada par de vogais vizinhas que
# forma HIATO soma +1. Regras (divisão silábica ortográfica):
#  - "u" de "qu"/"gu" antes de vogal não é vogal (qua-tro, guer-ra, á-gua);
#  - segunda vogal com acento agudo/circunflexo: hiato (sa-ú-de, ci-ên-cia, ru-í-do);
#  - duas vogais fortes (a, e, o): hiato (po-e-ta, le-ão, vo-o), exceto os
#    ditongos nasais ão, ãe, õe, ãi (pão, mãe, põe, cãi-bra);
#  - vogal fraca (i, u) + vogal forte: hiato (di-a, pi-a-no, so-ci-al, lu-a);
#  - vogal forte + fraca, ou fraca + fraca: ditongo (pai, céu, mui-to);
#  - grupo final átono (seguido só de s, m ou ns) numa palavra que tem acento
#    gráfico em outra sílaba é ditongo crescente: his-tó-ria, á-gua, sé-rie, á-rea.
#  - i/u em hiato antes de l, m, n, r, z que fecham a sílaba ou de "nh"
#    (ra-iz, sa-ir, ju-iz, ru-im, a-in-da, ra-i-nha), e o sufixo -uição (tu-i-ção).
# Exceções conhecidas que a regra não resolve: Coim-bra, re-u-nir, sa-iu.
.V_FORTE <- "aeoáéóâêôãõà"
.V_ACENTO <- "áéíóúâêô"
.silabas_palavra <- function(w) {
  if (is.na(w) || !nzchar(w)) return(1L)
  if (w %in% c("ao", "aos")) return(1L)
  w <- stringi::stri_replace_all_regex(w, "([qg])[uü](?=[aeioáéíóâêôãõ])", "$1")
  pos <- stringi::stri_locate_all_regex(w, "[aeiouyáéíóúâêôãõàü]+")[[1]]
  if (is.na(pos[1, 1])) return(1L)
  ch <- strsplit(w, "")[[1]]
  forte <- function(x) grepl(x, .V_FORTE, fixed = TRUE)
  acento <- function(x) grepl(x, .V_ACENTO, fixed = TRUE)
  total <- 0L
  for (k in seq_len(nrow(pos))) {
    g <- ch[pos[k, 1]:pos[k, 2]]
    total <- total + 1L
    if (length(g) < 2) next
    resto <- if (pos[k, 2] < length(ch)) paste(ch[(pos[k, 2] + 1):length(ch)], collapse = "") else ""
    fora <- ch[-(pos[k, 1]:pos[k, 2])]
    final_atono <- grepl("^(s|m|ns)?$", resto) && !any(vapply(g, acento, TRUE)) &&
      any(vapply(fora, acento, TRUE))
    if (final_atono) next
    for (j in 2:length(g)) {
      a <- g[j - 1]; b <- g[j]
      par <- paste0(a, b)
      if (par %in% c("ão", "ãe", "õe", "ãi")) next
      # i/u em hiato antes de l, m, n, r, z que fecham a sílaba (ra-iz, sa-ir, ru-im,
      # a-in-da, ra-i-nha) e no sufixo -uição (cons-ti-tu-i-ção)
      hiato_coda <- b %in% c("i", "u") && j == length(g) &&
        grepl("^[lmnrz]([^aeiouyáéíóúâêôãõàü]|$)", resto)
      hiato_uic <- par == "ui" && j == length(g) && startsWith(resto, "ç")
      if (acento(b) || (forte(a) && forte(b)) || (!forte(a) && forte(b)) || hiato_coda || hiato_uic)
        total <- total + 1L
    }
  }
  total
}
contar_silabas <- function(w) {
  w <- tolower(w)
  u <- unique(w)  # cada palavra distinta é analisada uma vez só
  vapply(u, .silabas_palavra, 1L, USE.NAMES = FALSE)[match(w, u)]
}

# ---- Frases (v1.5.2: abreviações protegidas) ----------------------
# O segmentador de frases trata o ponto de abreviações ("Dr. João", "Min. Fux",
# "p. 10") como fim de frase. Antes de contar, o ponto dessas abreviações e das
# iniciais de nomes ("Maria C. Santos") é retirado. "etc." não entra: costuma
# encerrar frases, e o segmentador já não quebra quando a palavra seguinte é minúscula.
ABREVIACOES_PADRAO <- c(
  "art", "arts", "inc", "incs", "al", "par", "parág", "cap", "caps", "fl", "fls", "p", "pp", "pág", "págs",
  "v", "vol", "vols", "n", "nº", "núm", "num", "ex", "exa", "exmo", "exma", "ilmo", "ilma", "sr", "sra",
  "srs", "sras", "srta", "dr", "dra", "drs", "dras", "prof", "profa", "profs", "min", "mins", "rel", "des",
  "desa", "dep", "sen", "gov", "pres", "vice", "cel", "gen", "ten", "sgt", "cf", "obs", "fig", "figs",
  "tab", "ed", "eds", "org", "orgs", "coord", "trad", "ltda", "cia", "av", "proc", "res", "resp",
  "rext", "agr", "emb", "jr", "sto", "sta", "s", "ss", "tb", "op", "cit", "ibid", "id")

proteger_abreviacoes <- function(txt, abreviacoes = ABREVIACOES_PADRAO) {
  abreviacoes <- unique(tolower(trimws(sub("\\.$", "", abreviacoes))))
  abreviacoes <- abreviacoes[nzchar(abreviacoes)]
  if (length(abreviacoes)) {
    esc <- stringi::stri_replace_all_regex(abreviacoes, "([.\\\\^$|?*+()\\[\\]{}])", "\\\\$1")
    padrao <- paste0("(?<![\\p{L}\\p{N}])(", paste(esc, collapse = "|"), ")\\.(?=\\s)")
    txt <- stringi::stri_replace_all_regex(txt, padrao, "$1",
                                           opts_regex = stringi::stri_opts_regex(case_insensitive = TRUE))
  }
  # iniciais de nomes: uma letra maiúscula + ponto, antes de outra palavra com maiúscula
  stringi::stri_replace_all_regex(txt, "(?<![\\p{L}\\p{N}])(\\p{Lu})\\.(?=\\s+\\p{Lu})", "$1")
}

contar_frases <- function(corp, abreviacoes = ABREVIACOES_PADRAO) {
  txt <- proteger_abreviacoes(as.character(corp), abreviacoes)
  n <- as.numeric(quanteda::nsentence(quanteda::corpus(unname(txt))))
  n[n == 0] <- 1
  n
}

mtld_dir <- function(w, lim = 0.72) {
  fatores <- 0
  vistos <- new.env(hash = TRUE)
  ntip <- 0
  n <- 0
  ttr <- 1
  for (x in w) {
    n <- n + 1
    if (is.null(vistos[[x]])) { assign(x, TRUE, envir = vistos); ntip <- ntip + 1 }
    ttr <- ntip / n
    if (ttr <= lim) {
      fatores <- fatores + 1
      vistos <- new.env(hash = TRUE)
      ntip <- 0; n <- 0; ttr <- 1
    }
  }
  if (n > 0) fatores <- fatores + (1 - ttr) / (1 - lim)
  if (fatores == 0) NA_real_ else length(w) / fatores
}

mtld <- function(w) {
  w <- w[nzchar(w)]
  if (length(w) < 10) return(NA_real_)
  mean(c(mtld_dir(w), mtld_dir(rev(w))))
}

# v1.5.1: todas as estatísticas por documento usam a mesma base fixa de palavras
# (sem pontuação, números, símbolos e URLs), que não depende das opções do
# pré-processamento. Antes, "tipos" e "proporção de hapax" vinham de tokens_base.
estatisticas_docs <- function(corp, abreviacoes = ABREVIACOES_PADRAO) {
  palavras_tok <- quanteda::tokens(corp, remove_punct = TRUE, remove_symbols = TRUE,
                                   remove_numbers = TRUE, remove_url = TRUE)
  lw <- as.list(palavras_tok)
  lm_ <- as.list(quanteda::tokens_tolower(palavras_tok))  # minúsculas, para contar tipos
  n_pal <- lengths(lw)
  frases <- contar_frases(corp, abreviacoes)
  tipos_corpus <- unique(unlist(lm_, use.names = FALSE))
  sil_tipo <- contar_silabas(tipos_corpus)
  silabas <- vapply(lm_, function(x) if (length(x)) sum(sil_tipo[match(x, tipos_corpus)]) else 0, 1)
  tam <- vapply(lw, function(x) if (length(x)) mean(nchar(x)) else NA_real_, 1)
  flesch <- ifelse(n_pal > 0, 248.835 - 1.015 * (n_pal / frases) - 84.6 * (silabas / pmax(n_pal, 1)), NA_real_)
  hapax_doc <- vapply(lm_, function(x) { if (!length(x)) return(NA_real_); t <- table(x); mean(t == 1) }, 1)
  data.frame(doc_id = quanteda::docnames(corp), palavras = n_pal,
             tipos = vapply(lm_, function(x) length(unique(x)), 1),
             frases = frases, palavras_por_frase = n_pal / frases,
             tamanho_medio = tam, silabas_por_palavra = silabas / pmax(n_pal, 1),
             flesch = flesch,
             nivel_leitura = cut(flesch, c(-Inf, 25, 50, 75, Inf),
                                 labels = c("Muito difícil", "Difícil", "Fácil", "Muito fácil")),
             prop_hapax = hapax_doc, stringsAsFactors = FALSE)
}

# v1.5.3: janela do MATTR fixa (padrão 50) e escolhida pela pessoa, em vez de
# depender do tamanho dos documentos do corpus.
MATTR_JANELA_PADRAO <- 50L
riqueza_lexical <- function(toks_base, janela = MATTR_JANELA_PADRAO) {
  nt <- quanteda::ntoken(toks_base)
  medidas <- c("TTR", "R", "C", "K")
  r <- quanteda.textstats::textstat_lexdiv(toks_base, measure = medidas)
  out <- data.frame(doc_id = r$document, TTR = r$TTR, Guiraud = r$R, Herdan = r$C, Yule_K = r$K,
                    stringsAsFactors = FALSE)
  jan <- as.integer(max(5, round(janela %||% MATTR_JANELA_PADRAO)))
  ok <- nt >= jan
  out$MATTR <- NA_real_
  if (any(ok)) {
    m <- tryCatch(quanteda.textstats::textstat_lexdiv(toks_base[ok], measure = "MATTR", MATTR_window = jan),
                  error = function(e) NULL)
    if (!is.null(m)) out$MATTR[ok] <- m$MATTR
  }
  out$MTLD <- vapply(as.list(toks_base), mtld, 1)
  attr(out, "janela_mattr") <- jan
  attr(out, "mattr_sem_valor") <- sum(!ok)  # documentos menores que a janela
  out
}

resumo_hapax <- function(toks_base) {
  ff <- quanteda::featfreq(quanteda::dfm(toks_base))
  n <- sum(ff)
  v <- length(ff)
  list(
    tabela = data.frame(
      Medida = c("Vocabulário", "Hapax legomena (1 ocorrência)", "Dis legomena (2 ocorrências)",
                 "Hapax / vocabulário", "Hapax / ocorrências"),
      Valor = c(format_num(v), format_num(sum(ff == 1)), format_num(sum(ff == 2)),
                paste0(format_num(100 * sum(ff == 1) / v, 1), "%"),
                paste0(format_num(100 * sum(ff == 1) / n, 1), "%")),
      stringsAsFactors = FALSE),
    exemplos = utils::head(sort(names(ff)[ff == 1]), 300),
    espectro = as.data.frame(table(frequencia = pmin(ff, 10)), stringsAsFactors = FALSE))
}

g_estatistica <- function(docs, var, rotulo, grupo = "") {
  d <- docs[!is.na(docs[[var]]), ]
  d$.v <- d[[var]]
  if (!is.null(grupo) && nzchar(grupo) && grupo %in% names(d)) {
    d$.g <- as.character(d[[grupo]])
    d$.g[is.na(d$.g)] <- "(sem valor)"
    return(ggplot(d, aes(x = .g, y = .v)) +
      geom_boxplot(fill = LEXIA_CORES$claro, colour = LEXIA_CORES$primaria, outlier.shape = NA) +
      geom_jitter(width = 0.15, height = 0, alpha = 0.6, colour = LEXIA_CORES$primaria) +
      labs(x = grupo, y = rotulo) + tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey92")))
  }
  ggplot(d, aes(x = .v)) +
    geom_histogram(bins = min(30, max(5, nrow(d))), fill = LEXIA_CORES$primaria, colour = "white") +
    geom_vline(xintercept = stats::median(d$.v), linetype = 2, colour = LEXIA_CORES$destaque) +
    labs(x = rotulo, y = "Documentos", caption = "Linha tracejada: mediana") + tema_lexia()
}

# ---- 8 e 9. Zipf e Heaps -------------------------------------------
zipf <- function(toks_base, mv = FALSE) {
  ff <- sort(as.numeric(quanteda::featfreq(quanteda::dfm(toks_base))), decreasing = TRUE)
  d <- data.frame(posicao = seq_along(ff), frequencia = ff)
  ajuste <- stats::lm(log10(frequencia) ~ log10(posicao), data = d)
  list(dados = d, inclinacao = unname(stats::coef(ajuste)[2]), r2 = summary(ajuste)$r.squared,
       intercepto = unname(stats::coef(ajuste)[1]),
       mv = if (isTRUE(mv)) tryCatch(zipf_mv(ff), error = function(e) NULL))
}

# ---- Zipf por máxima verossimilhança (v1.5.4) ----------------------
# Método de Clauset, Shalizi e Newman (2009), "Power-law distributions in
# empirical data", SIAM Review 51(4): ajusta uma lei de potência DISCRETA à
# distribuição das frequências das palavras, P(f) ~ f^(-alfa) para f >= xmin.
# xmin é escolhido minimizando a distância de Kolmogorov-Smirnov (KS).
# Expoente de Zipf equivalente no gráfico posição x frequência: s = 1 / (alfa - 1).

# Função zeta de Hurwitz: soma de k^(-a) para k = q, q+1, ... (soma direta + Euler-Maclaurin)
.zeta_hurwitz <- function(a, q, m = 2000L) {
  k <- q + 0:(m - 1)
  b <- q + m
  sum(k^(-a)) + b^(1 - a) / (a - 1) + b^(-a) / 2 + a * b^(-a - 1) / 12
}

.nll_potencia <- function(a, n, slog, xmin) n * log(.zeta_hurwitz(a, xmin)) + a * slog

.ajustar_alfa <- function(x, xmin) {
  x <- x[x >= xmin]
  n <- length(x)
  slog <- sum(log(x))
  o <- stats::optimize(.nll_potencia, c(1.0001, 6), n = n, slog = slog, xmin = xmin)
  a <- o$minimum
  h <- 1e-4  # erro-padrão pela curvatura da log-verossimilhança
  d2 <- (.nll_potencia(a + h, n, slog, xmin) - 2 * o$objective + .nll_potencia(a - h, n, slog, xmin)) / h^2
  list(alfa = a, ep = if (is.finite(d2) && d2 > 0) 1 / sqrt(d2) else NA_real_, n = n)
}

.ks_potencia <- function(x, xmin, alfa) {
  x <- sort(x[x >= xmin])
  k <- xmin:max(x)
  pmf <- k^(-alfa) / .zeta_hurwitz(alfa, xmin)
  cdf_teo <- cumsum(pmf)
  u <- unique(x)
  cdf_emp <- findInterval(u, x) / length(x)      # P(X <= u) observada
  max(abs(cdf_emp - cdf_teo[u - xmin + 1]))
}

zipf_mv <- function(freqs, min_cauda = 50L, max_candidatos = 150L) {
  x <- as.numeric(freqs[freqs > 0])
  x <- round(x)
  cand <- sort(unique(x))
  cand <- cand[vapply(cand, function(m) sum(x >= m), 1) >= min_cauda]
  if (!length(cand)) stop("há poucas palavras para estimar o expoente por máxima verossimilhança.")
  if (length(cand) > max_candidatos) cand <- unique(cand[round(seq(1, length(cand), length.out = max_candidatos))])
  ks <- vapply(cand, function(m) .ks_potencia(x, m, .ajustar_alfa(x, m)$alfa), 1)
  xmin <- cand[which.min(ks)]
  aj <- .ajustar_alfa(x, xmin)
  list(alfa = aj$alfa, ep = aj$ep, xmin = xmin, n_cauda = aj$n, ks = min(ks),
       s = 1 / (aj$alfa - 1), prop_tipos = aj$n / length(x), prop_ocorrencias = sum(x[x >= xmin]) / sum(x))
}

g_zipf <- function(z) {
  sub <- sprintf("MQO (linha contínua): inclinação = %s (Zipf ideal ≈ -1); R² = %s",
                 format_num(z$inclinacao, 2), format_num(z$r2, 3))
  g <- ggplot(z$dados, aes(x = posicao, y = frequencia)) +
    geom_point(colour = LEXIA_CORES$primaria, alpha = 0.5, size = 1.5) +
    geom_abline(intercept = z$intercepto, slope = z$inclinacao, colour = LEXIA_CORES$destaque, linewidth = 1)
  m <- z$mv
  if (!is.null(m)) {
    # Reta implicada pelo ajuste: f(r) = xmin * (r / n_cauda)^(-s), para as palavras com f >= xmin
    rr <- c(1, m$n_cauda)
    linha <- data.frame(posicao = rr, frequencia = m$xmin * (rr / m$n_cauda)^(-m$s))
    g <- g + geom_line(data = linha, colour = "grey15", linetype = 2, linewidth = 1) +
      geom_hline(yintercept = m$xmin, colour = "grey60", linetype = 3)
    sub <- paste0(sub, sprintf(
      "\nMáxima verossimilhança, Clauset et al. 2009 (linha tracejada): α = %s ± %s; xmin = %s (%s palavras)\nZipf equivalente s = 1/(α − 1) = %s; KS = %s",
      format_num(m$alfa, 2), format_num(m$ep, 2), format_num(m$xmin), format_num(m$n_cauda),
      format_num(m$s, 2), format_num(m$ks, 3)))
  }
  g + scale_x_log10() + scale_y_log10() +
    labs(x = "Posição no ranking (log)", y = "Frequência (log)", subtitle = sub) +
    tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey92"))
}

heaps <- function(toks_base) {
  w <- unlist(as.list(toks_base), use.names = FALSE)
  w <- w[nzchar(w)]
  if (length(w) < 20) stop("há poucas palavras para a curva de Heaps.")
  v <- cumsum(!duplicated(w))
  idx <- unique(round(exp(seq(log(10), log(length(w)), length.out = 120))))
  d <- data.frame(ocorrencias = idx, vocabulario = v[idx])
  ajuste <- stats::lm(log(vocabulario) ~ log(ocorrencias), data = d)
  list(dados = d, beta = unname(stats::coef(ajuste)[2]), K = exp(unname(stats::coef(ajuste)[1])))
}

g_heaps <- function(h) {
  d <- h$dados
  d$ajuste <- h$K * d$ocorrencias^h$beta
  ggplot(d, aes(x = ocorrencias, y = vocabulario)) +
    geom_line(colour = LEXIA_CORES$primaria, linewidth = 1) +
    geom_line(aes(y = ajuste), colour = LEXIA_CORES$destaque, linetype = 2) +
    labs(x = "Ocorrências acumuladas", y = "Vocabulário acumulado",
         subtitle = sprintf("V = %s × N^%s (β perto de 1: vocabulário ainda crescendo; perto de 0,4–0,6: típico de língua natural)",
                            format_num(h$K, 1), format_num(h$beta, 2))) +
    tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey92"))
}

# ---- 10. Colocações -------------------------------------------------
calcular_colocacoes <- function(prep, p, tamanhos = 2:3, min_cont = 3) {
  toks <- prep$tokens_base
  rem <- .lista_remover(p)
  if (length(rem)) toks <- quanteda::tokens_remove(toks, rem, valuetype = "glob", case_insensitive = TRUE, padding = TRUE)
  cc <- quanteda.textstats::textstat_collocations(toks, size = tamanhos, min_count = min_cont)
  if (!nrow(cc)) stop("nenhuma colocação atingiu a contagem mínima.")
  out <- data.frame(expressao = cc$collocation, palavras = cc$length, ocorrencias = cc$count,
                    lambda = cc$lambda, z = cc$z, stringsAsFactors = FALSE)
  out[order(-out$z), ]
}

# ---- 11. Palavras-chave (keyness) ------------------------------------
calcular_keyness <- function(d, var, alvo, medida = "chi2") {
  g <- as.character(quanteda::docvars(d, var))
  alvo_log <- !is.na(g) & g == alvo
  if (!any(alvo_log) || all(alvo_log)) stop("o grupo-alvo precisa ter documentos e não pode ser o corpus inteiro.")
  k <- quanteda.textstats::textstat_keyness(d, target = alvo_log, measure = medida)
  k <- as.data.frame(k)
  names(k)[2] <- "estatistica"
  data.frame(termo = k$feature, estatistica = k$estatistica, p = k$p,
             freq_alvo = k$n_target, freq_referencia = k$n_reference, stringsAsFactors = FALSE)
}

g_keyness <- function(k, alvo, n = 20, medida = "chi2") {
  top <- rbind(utils::head(k[k$estatistica > 0, ], n), utils::tail(k[k$estatistica < 0, ], n))
  top$lado <- ifelse(top$estatistica > 0, paste("Característico de", alvo), "Característico dos demais")
  ggplot(top, aes(x = estatistica, y = stats::reorder(termo, estatistica), fill = lado)) +
    geom_col(width = 0.75) +
    scale_fill_manual(values = stats::setNames(c(LEXIA_CORES$primaria, LEXIA_CORES$destaque),
                                               c(paste("Característico de", alvo), "Característico dos demais")),
                      name = NULL) +
    labs(x = if (medida == "lr") "Razão de verossimilhança (G²)" else "Qui-quadrado (χ²)", y = NULL) +
    tema_lexia()
}

# ---- 12. Dispersão ------------------------------------------------------
calcular_dispersao <- function(corp, termos, max_docs = 40) {
  toks <- quanteda::tokens(corp)
  nt <- quanteda::ntoken(toks)
  d <- do.call(rbind, lapply(termos, function(t) {
    k <- as.data.frame(quanteda::kwic(toks, pattern = quanteda::phrase(t), window = 1, case_insensitive = TRUE))
    if (!nrow(k)) return(NULL)
    data.frame(termo = t, documento = k$docname, posicao = k$from / nt[k$docname], stringsAsFactors = FALSE)
  }))
  if (is.null(d)) stop("nenhum dos termos foi encontrado.")
  cont <- sort(table(d$documento), decreasing = TRUE)
  manter <- names(cont)[seq_len(min(max_docs, length(cont)))]
  d <- d[d$documento %in% manter, ]
  d$documento <- factor(d$documento, levels = rev(manter))
  d
}

g_dispersao <- function(d) {
  ggplot(d, aes(x = posicao, y = documento)) +
    geom_point(shape = "|", size = 5, colour = LEXIA_CORES$primaria) +
    facet_wrap(~ termo) +
    scale_x_continuous(limits = c(0, 1), labels = function(x) paste0(round(100 * x), "%")) +
    labs(x = "Posição no texto (início → fim)", y = NULL) +
    tema_lexia() + theme(panel.grid.major.y = element_line(colour = "grey94"))
}
