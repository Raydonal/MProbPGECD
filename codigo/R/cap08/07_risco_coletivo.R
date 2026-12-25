# Cap. 8: Risco coletivo: Poisson composta e recursão de Panjer.
source("R/comum/gerador.R")
lam <- 3
y <- c(0.30, 0.25, 0.20, 0.15, 0.10)
j <- 1:5
EY <- sum(j * y); EY2 <- sum(j^2 * y); EY3 <- sum(j^3 * y)
k1 <- lam * EY; k2 <- lam * EY2; k3 <- lam * EY3
cat("Cumulantes de S (unidade: R$ 10 mil)\n")
cat(sprintf("  E(S) = %.2f  Var(S) = %.2f  assimetria = %.4f\n",
            k1, k2, k3 / k2^1.5))
smax <- 80
f <- numeric(smax + 1)             # f[s + 1] = P(S = s)
f[1] <- exp(-lam)
for (s in 1:smax) {
  jj <- j[j <= s]
  f[s + 1] <- lam / s * sum(jj * y[jj] * f[s - jj + 1])
}
F <- cumsum(f)
cat(sprintf("Panjer: soma das probabilidades = %.6f\n", F[smax + 1]))
cat(sprintf("  P(S = 0) = %.4f   P(S > 15) = %.4f", f[1], 1 - F[16]),
    sprintf("  P(S > 20) = %.4f\n", 1 - F[21]))
for (a in c(0.95, 0.995))
  cat(sprintf("  quantil %s: %d\n", a, which(F >= a)[1] - 1))

g <- gerador(2027)
R <- 20000
cdfN <- cumsum(dpois(0:39, lam))
cdfY <- cumsum(y)
S <- numeric(R)
for (r in 1:R) {
  n <- findInterval(g$unif(1), cdfN, left.open = TRUE)
  if (n > 0)
    S[r] <- sum(findInterval(g$unif(n), cdfY, left.open = TRUE) + 1)
}
cat(sprintf("\nSimulação (%d anos): média = %.4f, variância = %.3f\n",
            R, mean(S), var(S)))
cat(sprintf("  P(S > 15) = %.4f   P(S > 20) = %.4f\n",
            mean(S > 15), mean(S > 20)))
