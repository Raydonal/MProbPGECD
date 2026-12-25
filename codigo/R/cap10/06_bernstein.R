# Cap. 10: Weierstrass via LGN: polinômios de Bernstein.
x <- (0:1000) / 1000
fs <- list(function(t) abs(t - 0.5), function(t) sin(2 * pi * t))
cat("Erro uniforme sup |B_n f - f| na grade de 1001 pontos\n")
cat("     n   f = |x-1/2|   sqrt(n) erro   f = sen(2 pi x)\n")
for (n in c(10, 100, 1000, 10000)) {
  k <- 0:n
  P <- outer(x, k, function(xx, kk) dbinom(kk, n, xx))
  err <- sapply(fs, function(f) max(abs(P %*% f(k / n) - f(x))))
  cat(sprintf("%6d %13.5f %14.4f %17.5f\n", n, err[1],
              sqrt(n) * err[1], err[2]))
}
cat(sprintf(paste0("limite de sqrt(n) erro em x = 1/2: ",
                   "1/sqrt(2 pi) = %.4f\n"), 1 / sqrt(2 * pi)))
