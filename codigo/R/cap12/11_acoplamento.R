# Cap. 12: Acoplamento e a velocidade de convergência (clima).
source("R/comum/gerador.R")
P <- matrix(c(0.7, 0.2, 0.1, 0.3, 0.4, 0.3, 0.2, 0.3, 0.5), 3,
            byrow = TRUE)
pi_ <- c(21, 13, 12) / 46
# distância de variação total d(n) = max_i ||P^n(i, .) - pi||_VT
Q <- diag(3); d <- numeric(8)
for (n in 1:8) { Q <- Q %*% P; d[n] <- max(0.5 * rowSums(abs(
  sweep(Q, 2, pi_)))) }
# acoplamento: X parte do sol, Y da chuva; independentes até se
# encontrarem. P(T > n) limita a distância entre as leis.
g <- gerador(2027)
C <- 5000; Tenc <- numeric(C); acum <- t(apply(P, 1, cumsum))
for (c in 1:C) {
  x <- 1; y <- 3; t <- 0
  while (x != y) {
    u <- g$unif(2); t <- t + 1
    x <- which(u[1] < acum[x, ])[1]; y <- which(u[2] < acum[y, ])[1]
  }
  Tenc[c] <- t
}
cat(sprintf("%3s %12s %12s\n", "n", "d(n) exata", "P(T > n)"))
for (n in 1:8) cat(sprintf("%3d %12.5f %12.4f\n", n, d[n],
                           mean(Tenc > n)))
cat(sprintf("Tempo médio de encontro: %.3f passos\n", mean(Tenc)))
cat(sprintf("Razão d(8)/d(7) = %.4f (segundo autovalor: %.4f)\n",
            d[8] / d[7], sort(Mod(eigen(P)$values), TRUE)[2]))
