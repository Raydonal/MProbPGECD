# Cap. 6: Somas de uniformes e a convolução (Irwin-Hall).
source("R/comum/gerador.R")
# Fda de U1 + ... + Un (Irwin-Hall), fórmula exata
fda_ih <- function(x, n) {
  if (x <= 0) return(0)
  if (x >= n) return(1)
  k <- 0:floor(x)
  sum((-1)^k * choose(n, k) * (x - k)^n) / factorial(n)
}
cat("Fda exata de S_n = U1 + ... + Un\n")
cat(sprintf("  P(S_2 <= 1,5)  = %.4f\n", fda_ih(1.5, 2)))
cat(sprintf("  P(S_3 <= 1)    = %.4f   (1/6)\n", fda_ih(1, 3)))
cat(sprintf("  P(S_3 <= 2)    = %.4f   (5/6)\n", fda_ih(2, 3)))

g <- gerador(2027)
R <- 100000
s3 <- rowSums(matrix(g$unif(3 * R), ncol = 3, byrow = TRUE))
cat(sprintf("\nSimulação (%d réplicas): P(S_3 <= 1) = %.4f\n",
            R, mean(s3 <= 1)))

cat("\nS_12 - 6 como aproximação de N(0,1)\n")
cat("     z   P(S12-6 <= z)   Phi(z)\n")
for (z in c(0.5, 1, 2, 3))
  cat(sprintf("  %4.1f   %.6f    %.6f\n", z, fda_ih(z + 6, 12),
              pnorm(z)))
cauda <- 1 - fda_ih(10, 12)
cat(sprintf("  P(S12 - 6 > 4) = %.2e  vs  normal %.2e\n",
            cauda, pnorm(4, lower.tail = FALSE)))
