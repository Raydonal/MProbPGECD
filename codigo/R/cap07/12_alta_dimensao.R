# Cap. 7: Concentração em alta dimensão.
source("R/comum/gerador.R")
# Z em R^d com coordenadas N(0,1) iid: |Z|/sqrt(d) e o cosseno
# entre dois vetores independentes; R pares por dimensão
g <- gerador(2027)
R <- 50
cat("   d  média |Z|/√d  DP |Z|/√d  máx |cos|  1/√d\n")
for (d in c(10, 100, 1000, 10000)) {
  z <- matrix(g$normal(2 * R * d), 2 * R, d, byrow = TRUE)
  nz <- sqrt(rowSums(z^2))
  i1 <- seq(1, 2 * R, 2); i2 <- i1 + 1
  cs <- rowSums(z[i1, ] * z[i2, ]) / (nz[i1] * nz[i2])
  r <- nz / sqrt(d)
  cat(sprintf("%5d %12.4f %10.4f %10.4f %6.4f\n", d, mean(r),
              sd(r), max(abs(cs)), 1 / sqrt(d)))
}
# Chebyshev para |Z|^2/d: Var = 2/d
cat("\nChebyshev: P(||Z|^2/d - 1| >= 0,1) <= 200/d\n")
# Hoeffding para vetores de sinais em {-1, 1}^d:
# P(|cos| >= eps) <= 2 exp(-d eps^2 / 2); cota da união nos pares
d <- 10000; eps <- 0.1; N <- 1e6
pares <- N * (N - 1) / 2
cota <- pares * 2 * exp(-d * eps^2 / 2)
cat(sprintf("N = 10^6 vetores de sinais em d = %d, eps = %.1f:\n",
            d, eps))
cat(sprintf("P(algum par com |cos| >= eps) <= 10^%.1f\n",
            log10(cota)))
