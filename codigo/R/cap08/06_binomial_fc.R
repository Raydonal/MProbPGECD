# Cap. 8: Convergência de funções características da binomial.
p <- 0.3
t <- seq(0, 3, length.out = 601)
cat("Bin(n; 0,3) padronizada contra N(0,1), |t| <= 3\n")
cat("     n   sup|phi_n - phi|   raiz(n) x sup\n")
for (n in c(10, 30, 100, 300, 1000, 3000)) {
  sd <- sqrt(n * p * (1 - p))
  fc <- exp(-1i * t * n * p / sd) * (1 - p + p * exp(1i * t / sd))^n
  e <- max(Mod(fc - exp(-t^2 / 2)))
  cat(sprintf("%6d %18.5f %15.4f\n", n, e, sqrt(n) * e))
}
lam <- 2
t <- seq(0, pi, length.out = 1001)
cat("\nBin(n; 2/n) contra Poisson(2), |t| <= pi\n")
cat("     n   sup|phi_n - phi|   n x sup\n")
for (n in c(10, 100, 1000, 10000)) {
  fb <- (1 - lam / n + lam / n * exp(1i * t))^n
  fp <- exp(lam * (exp(1i * t) - 1))
  e <- max(Mod(fb - fp))
  cat(sprintf("%6d %18.5f %9.4f\n", n, e, n * e))
}
