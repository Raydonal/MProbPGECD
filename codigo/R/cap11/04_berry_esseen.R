# Cap. 11: Distância de Kolmogorov exata e cota de Berry-Esseen.
C <- 0.4748
dk_binom <- function(n, p) {
  k <- 0:n
  z <- (k - n * p) / sqrt(n * p * (1 - p))
  F <- pbinom(k, n, p)
  Fm <- F - dbinom(k, n, p)
  max(abs(F - pnorm(z)), abs(Fm - pnorm(z)))
}
dk_exp <- function(n) {
  z <- seq(-6, 6, length.out = 120001)
  x <- n + sqrt(n) * z
  max(abs(pgamma(x, n) - pnorm(z)))
}
cat("Modelo      n      D_n exata   cota B-E   razao\n")
for (p in c(0.5, 0.1)) {
  rho <- p * (1 - p) * (p^2 + (1 - p)^2)
  s3 <- (p * (1 - p))^1.5
  for (n in c(10, 100, 1000)) {
    d <- dk_binom(n, p); b <- C * rho / (s3 * sqrt(n))
    cat(sprintf("Ber(%.1f)  %5d   %9.4f  %9.4f  %6.1f\n",
                p, n, d, b, b / d))
  }
}
rho <- 12 / exp(1) - 2
for (n in c(10, 100, 1000)) {
  d <- dk_exp(n); b <- C * rho / sqrt(n)
  cat(sprintf("Exp(1)    %5d   %9.4f  %9.4f  %6.1f\n",
              n, d, b, b / d))
}
