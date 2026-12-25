# Cap. 6: Estatísticas de ordem de uniformes e exponenciais.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 5; R <- 50000
u <- t(apply(matrix(g$unif(n * R), ncol = n, byrow = TRUE), 1, sort))
cat(sprintf("Uniformes: n = %d, %d réplicas\n", n, R))
cat("  k   média simulada   k/(n+1)\n")
for (k in 1:n)
  cat(sprintf("  %d      %.4f        %.4f\n", k, mean(u[, k]),
              k / (n + 1)))
p <- mean(u[, 3] <= 0.3)
cat(sprintf("  P(U_(3) <= 0,3): simulada %.4f, Beta(3,3) %.4f\n",
            p, pbeta(0.3, 3, 3)))
amp <- u[, n] - u[, 1]
ex <- 1 - (n * 0.5^(n - 1) - (n - 1) * 0.5^n)
cat(sprintf("  P(amplitude > 0,5): simulada %.4f, exata %.4f\n",
            mean(amp > 0.5), ex))

# Exponenciais: mínimo, máximo e espaçamentos (Rényi)
e <- t(apply(matrix(-log(g$unif(n * R)), ncol = n, byrow = TRUE),
             1, sort))
h5 <- sum(1 / (1:n))
cat(sprintf("\nExponenciais Exp(1): n = %d\n", n))
cat(sprintf("  E[min]: simulada %.4f, exata %.4f\n", mean(e[, 1]),
            1 / n))
cat(sprintf("  E[max]: simulada %.4f, exata %.4f\n", mean(e[, n]),
            h5))
esp <- e - cbind(0, e[, -n])
cat("  espaçamentos D_k = E_(k) - E_(k-1): média e 1/(n-k+1)\n")
for (k in 1:n)
  cat(sprintf("    k = %d: %.4f   %.4f\n", k, mean(esp[, k]),
              1 / (n - k + 1)))
