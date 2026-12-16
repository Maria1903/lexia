# =============================================================
# Lexia 1.5.4: teste do estimador de Zipf por máxima verossimilhança
# Rode com a pasta "lexia" como diretório de trabalho:
#   source("validacao/testar_zipf_mv.R")
# Gera dados com expoente conhecido e confere se o estimador o recupera.
# =============================================================
source("R/lexical.R", encoding = "UTF-8")
gera <- function(n, a, xmin = 1) { k <- xmin:200000; sample(k, n, TRUE, prob = k^-a) }
set.seed(42)
for (a in c(1.8, 2.0, 2.5)) {
  m <- zipf_mv(gera(5000, a))
  cat(sprintf("alfa real %.2f -> estimado %.3f (erro-padrão %.3f), xmin %d\n", a, m$alfa, m$ep, m$xmin))
}
set.seed(7)
m <- zipf_mv(c(sample(1:9, 20000, TRUE), gera(3000, 2.2, 10)))
cat(sprintf("Lei de potência só acima de 10 (alfa 2,2): estimado %.3f, xmin %d\n", m$alfa, m$xmin))
set.seed(3)
f <- tabulate(sample(1:30000, 300000, TRUE, prob = (1:30000)^-1))
m <- zipf_mv(f[f > 0])
cat(sprintf("Texto simulado com Zipf s = 1: alfa %.3f -> s equivalente %.2f, xmin %d\n", m$alfa, m$s, m$xmin))
