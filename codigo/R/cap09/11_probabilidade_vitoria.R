# Cap. 9: Probabilidade de vitória durante uma partida.
source("R/comum/gerador.R")
# Partida com T = 101 posses; cada posse soma +1 ou -1 ao saldo D_t
# de A com prob. 1/2. p_t = P(D_T > 0 | D_t) é um martingal.
T <- 101
prob_vitoria <- function(D, t) {
  k <- T - t
  1 - pbinom(floor((k - D) / 2), k, 0.5)
}
g <- gerador(2027)
M <- 5000
u <- matrix(g$unif(M * T), M, T, byrow = TRUE)
D <- t(apply(ifelse(u < 0.5, 1, -1), 1, cumsum))
D <- cbind(0, D)
p <- sapply(0:T, function(t) prob_vitoria(D[, t + 1], t))
venceu <- D[, T + 1] > 0
cat(sprintf("%d partidas de %d posses\n", M, T))
cat(sprintf("p no intervalo (t = 50, saldo +6): %.4f\n",
            prob_vitoria(6, 50)))
cat(sprintf("Média de p_t: t = 0: %.3f; t = 50: %.3f; ",
            mean(p[, 1]), mean(p[, 51])))
cat(sprintf("t = 100: %.3f\n", mean(p[, 101])))
inc <- p[, -1] - p[, -(T + 1)]
cat(sprintf("Média dos incrementos p_(t+1) - p_t: %.5f\n", mean(inc)))
cat("Calibração em t = 50:\n")
cat("  faixa de p_50   partidas  média p_50  fração vitórias\n")
cortes <- c(0, 0.2, 0.4, 0.6, 0.8, 1.0001)
for (j in 1:5) {
  s <- p[, 51] >= cortes[j] & p[, 51] < cortes[j + 1]
  cat(sprintf("  [%.1f, %.1f)     %8d %11.3f %16.3f\n", cortes[j],
              min(cortes[j + 1], 1), sum(s), mean(p[s, 51]),
              mean(venceu[s])))
}
