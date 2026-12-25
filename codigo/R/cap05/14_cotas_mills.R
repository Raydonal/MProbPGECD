# Cap. 5: A cauda da normal: cotas de Mills e de Chernoff.
cat("   x    P(Z > x)   inferior   superior   Chernoff\n")
for (x in c(0.5, 1, 2, 3, 4, 5, 6)) {
  phi <- dnorm(x)
  cat(sprintf("%4.1f %10.3e %10.3e %10.3e %10.3e\n", x,
              pnorm(x, lower.tail = FALSE), x / (1 + x^2) * phi,
              phi / x, exp(-x^2 / 2)))
}
cat("\nmaximo de n normais padrao independentes\n")
cat("        n  mediana do max  sqrt(2 log n)   razao\n")
for (n in c(10, 100, 1e4, 1e6, 1e8)) {
  # P(max <= med) = 1/2
  med <- qnorm(1 - 0.5^(1 / n), lower.tail = FALSE)
  s <- sqrt(2 * log(n))
  cat(sprintf("%9d %15.4f %14.4f %7.4f\n", as.integer(n), med, s,
              med / s))
}
