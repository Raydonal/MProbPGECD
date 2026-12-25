# Cap. 6: A razão de duas normais é Cauchy.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 100000
z <- matrix(g$normal(2 * n), ncol = 2, byrow = TRUE)
r <- z[, 1] / z[, 2]
cat(sprintf("R = Z1/Z2 com %d pares de N(0,1) independentes\n", n))
cat(sprintf("  P(|R| <= 1): simulada %.4f, exata 0.5000\n",
            mean(abs(r) <= 1)))
cat(sprintf("  P(R <= 2):   simulada %.4f, exata %.4f\n",
            mean(r <= 2), 0.5 + atan(2) / pi))
cat(sprintf("  mediana amostral = %.4f\n", median(r)))
cat("  médias acumuladas: R (Cauchy) e Z1 (normal)\n")
for (m in c(100, 1000, 10000, 100000))
  cat(sprintf("    n = %6d:  %9.4f   %8.4f\n", m, mean(r[1:m]),
              mean(z[1:m, 1])))
cat(sprintf("  maior |R| observado = %.1f\n", max(abs(r))))
