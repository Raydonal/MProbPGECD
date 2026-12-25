# Cap. 10: A maldição do vencedor num placar de modelos.
source("R/comum/gerador.R")
# K modelos, todos com acurácia verdadeira 0,7, avaliados em
# conjuntos de teste independentes de n questões; reporta-se o maior.
K <- 20; n <- 500; mu <- 0.7; R <- 500
g <- gerador(2027)
mx <- numeric(R)
for (r in 1:R) {
  s <- numeric(K)
  for (k in 1:K) s[k] <- mean(g$unif(n) < mu)
  mx[r] <- max(s)
}
cat(sprintf("K = %d modelos, n = %d, acurácia verdadeira %.1f\n", K,
            n, mu))
cat(sprintf("Média do maior escore: %.4f (viés %.4f)\n", mean(mx),
            mean(mx) - mu))
cat(sprintf("Cota sqrt(log K / (2n)) para o viés: %.4f\n",
            sqrt(log(K) / (2 * n))))
cat(sprintf("Frequência de max > %.2f: %.3f\n", mu + 0.03,
            mean(mx > mu + 0.03)))
d <- 0.05
cat(sprintf("Raio uniforme (delta = %.2f): %.4f; um modelo: %.4f\n",
            d, sqrt(log(2 * K / d) / (2 * n)),
            sqrt(log(2 / d) / (2 * n))))
