# Cap. 7: Quantas amostras? Hoeffding em testes A/B e em ML.
source("R/comum/gerador.R")
n_hoef <- function(eps, delta, faixa = 1, k = 1) {
  ceiling(faixa^2 * log(2 * k / delta) / (2 * eps^2))
}
cat("Tamanho para |média - p| < eps com prob. >= 1 - delta\n")
cat("  eps  delta  Hoeffding  Chebyshev  normal(TCL)\n")
casos <- list(c(0.05, 0.05), c(0.02, 0.05), c(0.01, 0.05),
              c(0.01, 0.01))
for (cs in casos) {
  eps <- cs[1]; delta <- cs[2]
  nc <- ceiling(1 / (4 * eps^2 * delta))
  z <- if (delta == 0.05) 1.959964 else 2.575829
  nn <- ceiling(z^2 / (4 * eps^2))
  cat(sprintf("%5.2f %6.2f %10d %10d %12d\n", eps, delta,
              as.integer(n_hoef(eps, delta)), as.integer(nc),
              as.integer(nn)))
}
cat("\nTeste A/B, diferença com eps = 0,01, delta = 0,05:\n")
# A/B: 2n parcelas independentes, cada uma com amplitude 1/n,
# logo P(|D - d| >= eps) <= 2 exp(-n eps^2)
cat(sprintf("  n por grupo (Hoeffding) = %d\n",
            as.integer(ceiling(log(2 / 0.05) / 0.01^2))))
cat("Acurácia de 100 modelos no mesmo conjunto de teste,\n")
cat(sprintf("  eps = 0,02, delta = 0,05: n = %d (um só modelo: %d)\n",
            as.integer(n_hoef(0.02, 0.05, 1, 100)),
            as.integer(n_hoef(0.02, 0.05))))
g <- gerador(2027)
n <- 1000; R <- 1000; eps <- 0.03
desvio <- numeric(R)
for (r in 1:R) desvio[r] <- abs(mean(g$unif(n) < 0.5) - 0.5)
cat(sprintf("\nn = %d: P(|média - 1/2| >= %.2f) simulada = %.3f\n", n,
            eps, mean(desvio >= eps)))
cat(sprintf("cota de Hoeffding = %.3f\n", 2 * exp(-2 * n * eps^2)))
