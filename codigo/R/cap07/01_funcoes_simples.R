# Cap. 7: A integral de Lebesgue por funções simples.
# X ~ Exp(1).  phi_n(X) = min(floor(2^n X)/2^n, n) é simples e
# cresce até X; calculamos E phi_n(X) de forma exata.
cat("Aproximação de E X = 1 por funções simples, X ~ Exp(1)\n")
cat(" n  valores   E phi_n(X)   1 - E phi_n(X)\n")
for (n in 1:8) {
  h <- 2^(-n)
  k <- 0:(n * 2^n - 1)
  massa <- exp(-k * h) - exp(-(k + 1) * h)
  e_phi <- sum(k * h * massa) + n * exp(-n)
  cat(sprintf("%2d %8d %12.6f %14.6f\n", n, n * 2^n + 1, e_phi,
              1 - e_phi))
}
cat("\nSó a discretização (sem truncar em n): h/(e^h - 1)\n")
for (n in c(1, 2, 4, 8, 16)) {
  h <- 2^(-n)
  cat(sprintf("n = %2d: %.6f\n", n, h / (exp(h) - 1)))
}
