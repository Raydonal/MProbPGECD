# Cap. 7: O paradoxo de São Petersburgo.
source("R/comum/gerador.R")
# Prêmio 2^K, K = número de lançamentos até a 1a cara
g <- gerador(2027)
n <- 1000000
u <- g$unif(n)
k <- 1 + floor(log(u) / log(0.5))
premio <- 2^k
media <- cumsum(premio) / (1:n)
cat("        n   média amostral   média/log2(n)\n")
for (j in c(100, 1000, 10000, 100000, 1000000)) {
  cat(sprintf("%9d %16.2f %15.3f\n", j, media[j], media[j] / log2(j)))
}
cat(sprintf("Maior prêmio observado: %.0f\n", max(premio)))
cat("\nBanca com 2^m reais: E(prêmio) = m + 1\n")
for (m in c(10, 20, 30, 40)) {
  cat(sprintf("m = %d: banca = %.3g, valor justo = %d\n", m, 2^m,
              m + 1))
}
# Preço máximo com utilidade log (Bernoulli):
# resolve E log(w - c + 2^K) = log w
kk <- 1:399
pk <- 0.5^kk
excesso <- function(c, w) sum(pk * log(w - c + 2^kk)) - log(w)
cat("\nUtilidade logarítmica: preço máximo c(w)\n")
for (w in c(10, 100, 1000, 1e6)) {
  a <- 0; b <- w + 1.99
  for (it in 1:80) {
    c0 <- (a + b) / 2
    if (excesso(c0, w) > 0) a <- c0 else b <- c0
  }
  cat(sprintf("riqueza w = %9.0f: c = %6.2f\n", w, c0))
}
