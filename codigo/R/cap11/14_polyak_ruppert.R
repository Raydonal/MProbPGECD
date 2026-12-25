# Cap. 11: SGD e a média de Polyak-Ruppert.
source("R/comum/gerador.R")
# perda (theta - x)^2 / 2, dados Exp(1): theta* = 1, sigma^2 = 1
g <- gerador(2027)
n <- 1000; R <- 2000; z <- 1.959964
x <- matrix(-log(g$unif(R * n)), R, n, byrow = TRUE)
theta <- numeric(R); soma <- numeric(R)
for (k in 1:n) {
  passo <- 0.5 * k^(-0.6)
  theta <- theta - passo * (theta - x[, k])
  soma <- soma + theta
}
media <- soma / n
cat(sprintf("SGD com passo 0.5 k^(-0.6), n = %d, %d replicas\n",
            n, R))
cat(sprintf("n*Var(ultimo iterado)       = %8.3f\n", n * var(theta)))
cat(sprintf("n*Var(media dos iterados)   = %8.3f\n", n * var(media)))
cat(sprintf("n*Var(media amostral)       = %8.3f\n",
            n * var(rowMeans(x))))
cat("Limite teorico (Polyak-Ruppert): sigma^2 = 1\n")
cob <- abs(media - 1) <= z / sqrt(n)
cat(sprintf("Cobertura de media +/- 1,96/raiz(n): %.3f\n", mean(cob)))
