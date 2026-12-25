# Cap. 4: Inversão de uma distribuição discreta por busca em tabela.
source("R/comum/gerador.R")
# Número de chamadas por minuto numa central: Poisson(2.5)
lam <- 2.5; n <- 10000
g <- gerador(2027)
u <- g$unif(n)
x <- integer(n); comp <- 0
for (i in seq_len(n)) {
  k <- 0; p <- exp(-lam); F <- p; comp <- comp + 1
  while (u[i] > F) {             # menor k com F(k) >= u
    k <- k + 1; p <- p * lam / k; F <- F + p; comp <- comp + 1
  }
  x[i] <- k
}
cat(" k  freq.rel  P(X=k)\n")
for (k in 0:8)
  cat(sprintf("%2d  %.4f   %.4f\n", k, mean(x == k), dpois(k, lam)))
cat(sprintf("Média amostral = %.4f (teórica %g)\n", mean(x), lam))
cat(sprintf(paste("Comparações por amostra = %.4f",
                  "(teórico 1 + E[X] = %g)\n"),
            comp / n, 1 + lam))
