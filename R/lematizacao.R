# =============================================================
# Lexia: lematização com UDPipe (v1.5.6)
#
# O modelo do idioma é baixado do repositório oficial do pacote udpipe na
# primeira vez e guardado no computador. Para pt, en, es e fr usamos os modelos
# do repositório bnosac/udpipe.models.ud, cujas licenças permitem uso comercial;
# para it e de só há modelos com licença não comercial (UD 2.5).
# =============================================================

MODELOS_LEMA <- list(
  pt = list(lingua = "portuguese",     repo = "bnosac/udpipe.models.ud",        licenca = "CC BY-SA 4.0"),
  en = list(lingua = "english",        repo = "bnosac/udpipe.models.ud",        licenca = "CC BY-SA 4.0"),
  es = list(lingua = "spanish-ancora", repo = "bnosac/udpipe.models.ud",        licenca = "GPL-3.0"),
  fr = list(lingua = "french-sequoia", repo = "bnosac/udpipe.models.ud",        licenca = "LGPL-LR"),
  it = list(lingua = "italian-isdt",   repo = "jwijffels/udpipe.models.ud.2.5", licenca = "CC BY-NC-SA 4.0 (somente uso não comercial)"),
  de = list(lingua = "german-gsd",     repo = "jwijffels/udpipe.models.ud.2.5", licenca = "CC BY-NC-SA 4.0 (somente uso não comercial)"))

CITA_UDPIPE <- "Straka, M.; Straková, J. (2017). Tokenizing, POS tagging, lemmatizing and parsing UD 2.0 with UDPipe. CoNLL 2017 Shared Task. Pacote R udpipe (Wijffels)."

tem_udpipe <- function() requireNamespace("udpipe", quietly = TRUE)

termos_lematizacao <- function(idioma) {
  m <- MODELOS_LEMA[[idioma]]
  if (is.null(m)) return("Lematização indisponível para este idioma.")
  sprintf("Na primeira vez, o modelo UDPipe \"%s\" (cerca de 20 MB) é baixado do GitHub e guardado neste computador. Licença do modelo: %s.",
          m$lingua, m$licenca)
}

carregar_modelo_lema <- function(idioma) {
  if (!tem_udpipe()) stop("instale o pacote udpipe: install.packages('udpipe').")
  m <- MODELOS_LEMA[[idioma]]
  if (is.null(m)) stop("lematização indisponível para este idioma.")
  pasta <- pasta_cache("udpipe")
  arq <- list.files(pasta, pattern = paste0("^", sub("-.*$", "", m$lingua), ".*\\.udpipe$"), full.names = TRUE)
  arq <- arq[grepl(sub("^[^-]*-?", "", m$lingua), basename(arq), fixed = TRUE)]
  if (!length(arq)) {
    info <- udpipe::udpipe_download_model(language = m$lingua, model_dir = pasta,
                                          udpipe_model_repo = m$repo, overwrite = FALSE)
    if (isTRUE(info$download_failed[1]) || !file.exists(info$file_model[1]))
      stop("não foi possível baixar o modelo de lematização (verifique a conexão).")
    arq <- info$file_model[1]
  }
  udpipe::udpipe_load_model(arq[1])
}

# Dicionário forma -> lema, a partir da anotação dos próprios textos (a forma
# recebe o lema mais frequente com que aparece no corpus).
mapa_lemas <- function(corp, idioma) {
  modelo <- carregar_modelo_lema(idioma)
  ann <- udpipe::udpipe_annotate(modelo, x = as.character(corp), doc_id = quanteda::docnames(corp),
                                 tagger = "default", parser = "none")
  a <- as.data.frame(ann, stringsAsFactors = FALSE)
  a <- a[!is.na(a$token) & !is.na(a$lemma) & nzchar(a$lemma) & a$lemma != "_", c("token", "lemma")]
  if (!nrow(a)) return(character())
  a$token <- tolower(a$token)
  a$lemma <- tolower(a$lemma)
  cont <- stats::aggregate(list(n = rep(1L, nrow(a))), a, length)
  cont <- cont[order(cont$token, -cont$n), ]
  cont <- cont[!duplicated(cont$token), ]
  stats::setNames(cont$lemma, cont$token)
}

# Troca cada forma pelo seu lema (formas fora do dicionário ficam como estão)
lematizar_tokens <- function(toks, mapa) {
  if (!length(mapa)) return(toks)
  tp <- quanteda::types(toks)
  novo <- unname(mapa[tolower(tp)])
  troca <- !is.na(novo) & novo != tp
  if (!any(troca)) return(toks)
  quanteda::tokens_replace(toks, tp[troca], novo[troca], valuetype = "fixed")
}
