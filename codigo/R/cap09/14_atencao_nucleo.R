# Cap. 9: A atenção como regressão de núcleo no círculo.
source("R/comum/gerador.R")
# Chaves K = (cos T, sen T), T ~ U(0, 2 pi); V = cos T + 0,3 e.
# Consulta q = (1, 0); pesos exp(<q, K> / tau) = exp(kappa cos T).
bes <- function(m, kap) {  # (1/pi) int_0^pi e^{kap cos t} cos(mt)
  integrate(function(t) exp(kap * cos(t)) * cos(m * t), 0,
            pi)$value / pi
}
g <- gerador(2027)
n <- 200; R <- 500; kaps <- c(1, 4, 16, 64)
saida <- matrix(0, R, length(kaps))
for (r in 1:R) {
  t <- 2 * pi * g$unif(n)
  v <- cos(t) + 0.3 * g$normal(n)
  for (j in seq_along(kaps)) {
    w <- exp(kaps[j] * (cos(t) - 1))  # o fator e^{-kappa} cancela
    saida[r, j] <- sum(w * v) / sum(w)
  }
}
cat(sprintf("Alvo E[V | K = q] = 1; n = %d chaves; %d repetições\n",
            n, R))
cat("kappa = 1/tau  teoria I1/I0  média    viés     dp\n")
for (j in seq_along(kaps)) {
  A <- bes(1, kaps[j]) / bes(0, kaps[j])
  cat(sprintf("%8g %13.4f %8.4f %8.4f %7.4f\n", kaps[j], A,
              mean(saida[, j]), mean(saida[, j]) - 1,
              sd(saida[, j])))
}
