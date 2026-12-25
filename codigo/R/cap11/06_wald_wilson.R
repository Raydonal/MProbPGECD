# Cap. 11: Cobertura exata dos intervalos de Wald e de Wilson.
z <- qnorm(0.975)
limites <- function(k, n) {
  ph <- k / n
  hw <- z * sqrt(ph * (1 - ph) / n)
  c <- (ph + z^2 / (2 * n)) / (1 + z^2 / n)
  hs <- z / (1 + z^2 / n) * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))
  list(a = ph - hw, b = ph + hw, c = c - hs, d = c + hs)
}
cobertura <- function(p, n) {
  k <- 0:n; L <- limites(k, n); w <- dbinom(k, n, p)
  c(sum(w * (L$a <= p & p <= L$b)), sum(w * (L$c <= p & p <= L$d)))
}
cat("Cobertura exata (nominal 0.95)\n")
cat("  n     p     Wald    Wilson\n")
for (n in c(20, 50, 200)) for (p in c(0.02, 0.10, 0.30, 0.50)) {
  cc <- cobertura(p, n)
  cat(sprintf("%3d  %.2f   %.3f   %.3f\n", n, p, cc[1], cc[2]))
}
grade <- seq(0.01, 0.99, length.out = 981)
cv <- t(sapply(grade, cobertura, n = 50))
cat("n = 50, p em [0,01; 0,99]:\n")
cat(sprintf("  cobertura media: Wald %.3f, Wilson %.3f\n",
            mean(cv[, 1]), mean(cv[, 2])))
cat(sprintf("  cobertura minima: Wald %.3f, Wilson %.3f\n",
            min(cv[, 1]), min(cv[, 2])))
L <- limites(0, 50)
cat(sprintf(
  "k = 0 em n = 50: Wald [%.3f; %.3f]  Wilson [%.3f; %.3f]\n",
            L$a, L$b, max(L$c, 0), L$d))
