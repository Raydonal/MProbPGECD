# Cap. 5: Captura e recaptura: o tamanho de uma população.
M <- 60; n <- 50; k <- 12   # marcados, recapturados, marcados na 2a
cat(sprintf(paste0("M = %d marcados, n = %d recapturados, ",
                   "k = %d com marca\n"),
            M, n, k))
cat(sprintf("Lincoln-Petersen  M*n/k = %.1f\n", M * n / k))
chap <- (M + 1) * (n + 1) / (k + 1) - 1
cat(sprintf("Chapman (M+1)(n+1)/(k+1) - 1 = %.1f\n", chap))

N <- (M + n - k):2000
# P(K = k | N): hipergeométrica (N - M sem marca, amostra n)
L <- dhyper(k, M, N - M, n)
cat("\nVerossimilhanca L(N) = P(K = 12 | N)\n")
for (Nv in c(150, 200, 240, 249, 250, 251, 300, 400, 600)) {
  cat(sprintf("N = %4d   L(N) = %.5f\n", Nv, dhyper(k, M, Nv - M, n)))
}
imax <- N[L >= max(L) * (1 - 1e-9)]
cat(sprintf("maximos em N = %d e N = %d\n", min(imax), max(imax)))

# faixa plausível: N com P(K <= k) >= 0,025 e P(K >= k) >= 0,025
cdf <- phyper(k, M, N - M, n)
sf <- phyper(k - 1, M, N - M, n, lower.tail = FALSE)
ok <- N[cdf >= 0.025 & sf >= 0.025]
cat(sprintf("faixa plausivel (95%%): N de %d a %d\n",
            min(ok), max(ok)))
