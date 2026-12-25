# Cap. 10: Quando a lei falha: médias de Cauchy e de normais.
source("R/comum/gerador.R")
g <- gerador(2027)
N <- 100000
cc <- tan(pi * (g$unif(N) - 0.5))       # Cauchy padrão
z <- g$normal(N)                        # N(0, 1)
mc <- cumsum(cc) / (1:N)
mz <- cumsum(z) / (1:N)
cat("       n   média Cauchy   média normal\n")
for (k in c(10, 100, 1000, 10000, 100000))
  cat(sprintf("%8d %14.4f %14.4f\n", k, mc[k], mz[k]))
cat(sprintf("maior |X_i| Cauchy: %.1f\n", max(abs(cc))))

# A média de n Cauchy é Cauchy: P(|media| > 1) = 1/2 para todo n
R <- 2000
cat("\nP(|média| > 1) em 2000 réplicas (Cauchy: 0,5 exato)\n")
for (k in c(1, 10, 100)) {
  m <- sapply(1:R, function(i) mean(tan(pi * (g$unif(k) - 0.5))))
  cat(sprintf("n = %3d: %.3f\n", k, mean(abs(m) > 1)))
}
