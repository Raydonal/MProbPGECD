# Cap. 2: Continuidade da probabilidade com lançamentos de moeda.
source("R/comum/gerador.R")

# A_n = {pelo menos uma cara nos n primeiros lançamentos} cresce
# para A = {alguma cara}; C_n = {as n primeiras são caras} decresce
# para {todas são caras}.
g <- gerador(2027)
M <- 10000; K <- 20
cara <- matrix(g$unif(M * K) < 0.5, M, K, byrow = TRUE)
alguma <- t(apply(cara, 1, cumsum)) > 0
todas <- t(apply(cara, 1, cumprod)) == 1
cat(" n  freq(A_n)  1-2^-n   freq(C_n)  2^-n\n")
for (n in c(1, 2, 5, 10, 20)) {
  cat(sprintf("%2d %10.4f %8.4f %10.4f %8.6f\n", n,
              mean(alguma[, n]), 1 - 0.5^n, mean(todas[, n]), 0.5^n))
}
nunca <- M - sum(alguma[, K])
cat(sprintf("sequências sem nenhuma cara em %d lançamentos: %d\n",
            K, nunca))
