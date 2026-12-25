# Cap. 7: Dois classificadores no mesmo conjunto de teste.
source("R/comum/gerador.R")
# Lei conjunta dos acertos (A, B): ambos, só A, só B, nenhum
pr <- c(0.81, 0.04, 0.02, 0.13)
n <- 2000; d <- 0.04 - 0.02
s2 <- (0.04 + 0.02) - d^2  # Var(D_i), D_i = A_i - B_i
cat(sprintf("Acurácias: A = %.2f, B = %.2f, d = %.2f, n = %d\n",
            pr[1] + pr[2], pr[1] + pr[3], d, n))
cat(sprintf("Var(D_i) = %.4f; dp(média pareada) = %.5f\n", s2,
            sqrt(s2 / n)))
vi <- (0.85 * 0.15 + 0.83 * 0.17) / n
cat(sprintf("dp com testes independentes de tamanho n = %.5f\n",
            sqrt(vi)))
cat(sprintf("Cotas para P(média de D <= 0), desvio eps = %.2f:\n", d))
cat(sprintf("  Hoeffding (D em [-1, 1]): %.4f\n", exp(-n * d^2 / 2)))
cat(sprintf("  Chebyshev:               %.4f\n", s2 / (n * d^2)))
M <- 1 + d
cat(sprintf("  Bernstein (M = %.2f):     %.4f\n", M,
            exp(-n * d^2 / (2 * (s2 + M * d / 3)))))
g <- gerador(2027)
R <- 2000; dbar <- numeric(R)
for (r in 1:R) {
  cat_r <- findInterval(g$unif(n), cumsum(pr)) + 1
  dbar[r] <- (sum(cat_r == 2) - sum(cat_r == 3)) / n
}
cat(sprintf("Simulação (%d conjuntos de teste): média de D = %.4f,\n",
            R, mean(dbar)))
cat(sprintf("  dp = %.5f, frequência de D <= 0: %.4f\n", sd(dbar),
            mean(dbar <= 0)))
