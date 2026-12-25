# Cap. 9: Dois jogadores e a lei da esperança total.
source("R/comum/gerador.R")
# Jogador I lança n moedas: Y caras. Jogador II lança Y moedas: X.
g <- gerador(2027)
R <- 20000; n <- 10
u <- matrix(g$unif(2 * n * R), R, 2 * n, byrow = TRUE)
Y <- rowSums(u[, 1:n] < 0.5)
moedas <- u[, (n + 1):(2 * n)] < 0.5
usadas <- outer(Y, 1:n, ">=")
X <- rowSums(moedas & usadas)

cat(sprintf("%d rodadas, n = %d\n", R, n))
cat("  k   #{Y=k}  E[X|Y=k] simulado  teoria k/2\n")
for (k in 2:8) {
  s <- Y == k
  cat(sprintf("%3d %8d %18.3f %11.1f\n", k, sum(s), mean(X[s]),
              k / 2))
}
medias <- sapply(0:n, function(k) if (any(Y == k)) mean(X[Y == k])
                 else 0)
ajust <- medias[Y + 1]
vt <- mean((X - mean(X))^2)
ve <- mean((ajust - mean(ajust))^2)
cat(sprintf("E[X]          simulado %.4f  teoria 2.5\n", mean(X)))
cat(sprintf("Var(X)        simulado %.4f  teoria 1.875\n", vt))
cat(sprintf("Var(E[X|Y])   simulado %.4f  teoria 0.625\n", ve))
cat(sprintf("E[Var(X|Y)]   simulado %.4f  teoria 1.25\n", vt - ve))
