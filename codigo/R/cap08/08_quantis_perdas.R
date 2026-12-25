# Cap. 8: Quantis de perdas: Edgeworth e ponto de sela.
lam <- 10; a <- 0.5; th <- 2
mY <- sapply(0:4, function(r) th^r * exp(lgamma(a + r) - lgamma(a)))
k1 <- lam * mY[2]; k2 <- lam * mY[3]
k3 <- lam * mY[4]; k4 <- lam * mY[5]
g1 <- k3 / k2^1.5; g2 <- k4 / k2^2
cat(sprintf("Cumulantes: k1 = %.1f, k2 = %.1f,", k1, k2),
    sprintf("k3 = %.1f, k4 = %.1f\n", k3, k4))
cat(sprintf("Assimetria = %.4f, excesso de curtose = %.4f\n", g1, g2))
npois <- 1:120
wpois <- exp(-lam + npois * log(lam) - lgamma(npois + 1))
F_exata <- function(x)
  exp(-lam) + sum(wpois * pgamma(x / th, shape = npois * a))
F_edgeworth <- function(x) {
  z <- (x - k1) / sqrt(k2)
  corr <- g1 / 6 * (z^2 - 1) + g2 / 24 * (z^3 - 3 * z) +
    g1^2 / 72 * (z^5 - 10 * z^3 + 15 * z)
  pnorm(z) - dnorm(z) * corr
}
F_sela <- function(x) {
  u <- (1 - (lam * a * th / x)^(1 / (a + 1))) / th
  K <- lam * ((1 - th * u)^(-a) - 1)
  K2 <- lam * a * (a + 1) * th^2 * (1 - th * u)^(-a - 2)
  w <- sign(u) * sqrt(2 * (u * x - K))
  v <- u * sqrt(K2)
  pnorm(w) - dnorm(w) * (1 / v - 1 / w)
}
quantil <- function(F, al, lo = k1 + 1e-6, hi = 200) {
  for (i in 1:80) {
    mid <- (lo + hi) / 2
    if (F(mid) < al) lo <- mid else hi <- mid
  }
  (lo + hi) / 2
}
cat("\nP(S > x)\n")
cat("   x    exata    normal  Edgeworth  ponto de sela\n")
for (x in c(20, 25, 30, 35)) {
  zn <- 1 - pnorm((x - k1) / sqrt(k2))
  cat(sprintf("%4d %8.5f %9.5f %10.5f %14.5f\n", x, 1 - F_exata(x),
              zn, 1 - F_edgeworth(x), 1 - F_sela(x)))
}
cat("\nQuantis (VaR) da perda anual S\n")
cat("  nível   exato  normal  Cornish-Fisher  ponto de sela\n")
for (al in c(0.95, 0.99, 0.995, 0.999)) {
  z <- qnorm(al)
  cf <- z + g1 / 6 * (z^2 - 1) + g2 / 24 * (z^3 - 3 * z) -
    g1^2 / 36 * (2 * z^3 - 5 * z)
  cat(sprintf("%7.3f %7.2f %7.2f %15.2f %14.2f\n", al,
              quantil(F_exata, al), k1 + z * sqrt(k2),
              k1 + cf * sqrt(k2), quantil(F_sela, al)))
}
