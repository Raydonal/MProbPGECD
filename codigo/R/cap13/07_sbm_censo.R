# Cap. 13: Censo na árvore e o limiar de Kesten-Stigum.
# Rótulos +-1 difundidos numa árvore de Galton-Watson Poi(c), com
# c = (a+b)/2 e cópia do rótulo com probabilidade a/(a+b).
source("R/comum/gerador.R")
uk <- function(a, b, k) {                    # E[M_k^2] / c^k
  r <- (a - b)^2 / (2 * (a + b))
  r^k + (if (r == 1) k else (1 - r^k) / (1 - r))
}
rho2 <- function(a, b, k) {                  # correlacao^2
  r <- (a - b)^2 / (2 * (a + b))
  r^k / uk(a, b, k)
}
casos <- list(c(5.5, 0.5), c(5, 1), c(4.5, 1.5), c(4, 2))
cat("kappa = (a-b)^2/(2(a+b)); rho_k^2 para k = 1, 4, 8, 30\n")
for (ab in casos) {
  a <- ab[1]; b <- ab[2]
  r <- (a - b)^2 / (2 * (a + b))
  v <- sapply(c(1, 4, 8, 30), function(k) rho2(a, b, k))
  cat(sprintf("%4.1f %4.1f  kappa = %5.3f  %s  (lim %.3f)\n", a, b, r,
              paste(sprintf("%.3f", v), collapse = " "),
              max(0, 1 - 1 / r)))
}
poisson <- function(u, m) {                  # inversão
  k <- 0; p <- exp(-m); F <- p
  while (u > F) { k <- k + 1; p <- p * m / k; F <- F + p }
  k
}
# Monte Carlo: a = 5, b = 1 (c = 3), raiz com rótulo +1, k = 4
a <- 5; b <- 1; K <- 4; R <- 4000
cc <- (a + b) / 2; q <- a / (a + b)
g <- gerador(2027)
sm <- 0; s2 <- 0
for (rep in 1:R) {
  ger <- 1
  for (k in 1:K) {
    nova <- numeric(0)
    for (s in ger) {
      nf <- poisson(g$unif(1), cc)
      for (j in seq_len(nf))
        nova <- c(nova, if (g$unif(1) < q) s else -s)
    }
    ger <- nova
  }
  M <- sum(ger)
  sm <- sm + M; s2 <- s2 + M * M
}
lam <- (a - b) / (a + b)
m2 <- cc^K * uk(a, b, K)
cat(sprintf("\nSimulacao (a = 5, b = 1, k = %d, %d arvores):\n",
            K, R))
cat(sprintf("E[sigma M_k]: exato %.2f, simulado %.2f\n",
            (cc * lam)^K, sm / R))
cat(sprintf("E[M_k^2]    : exato %.1f, simulado %.1f\n", m2, s2 / R))
cat(sprintf("rho_k       : exato %.3f, simulado %.3f\n",
            sqrt(rho2(a, b, K)), (sm / R) / sqrt(s2 / R)))
