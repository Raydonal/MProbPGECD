# Cap. 5: Binomial contra Poisson: a cota de Le Cam.
fp_poisson <- function(lam, kmax) {
  f <- numeric(kmax + 1); f[1] <- exp(-lam)
  for (k in 1:kmax) f[k + 1] <- f[k] * lam / k
  f
}
fp_binom <- function(n, p, kmax) {
  f <- numeric(kmax + 1); f[1] <- (1 - p)^n
  for (k in 0:(min(n, kmax) - 1)) {
    f[k + 2] <- f[k + 1] * (n - k) / (k + 1) * p / (1 - p)
  }
  f
}

lam <- 4.5; kmax <- 150
poi <- fp_poisson(lam, kmax)
cat("Bin(n, 4,5/n) contra Poi(4,5)\n")
cat("     n   dTV exata   Le Cam l^2/n   Barbour-Hall\n")
fbh <- (1 - exp(-lam)) / lam
for (n in c(10, 20, 50, 100, 1000, 10000)) {
  d <- 0.5 * sum(abs(fp_binom(n, lam / n, kmax) - poi))
  cc <- lam^2 / n
  cat(sprintf("%6d %11.5f %14.5f %14.5f\n", n, d, cc, fbh * cc))
}

# Le Cam com probabilidades diferentes (Poisson-binomial)
p <- 0.005 + 0.045 * (0:99) / 99
f <- c(1, numeric(100))
for (pi_ in p) {                  # convolução, um ensaio por vez
  f <- c(f[1] * (1 - pi_), f[-1] * (1 - pi_) + f[-101] * pi_)
}
lam2 <- sum(p)
poi2 <- fp_poisson(lam2, 100)
d2 <- 0.5 * sum(abs(f - poi2)) + 0.5 * (1 - sum(poi2))
cat(sprintf(paste0("\n100 ensaios com p_i de 0,005 a 0,05: ",
                   "soma p_i = %.3f\n"),
            lam2))
cat(sprintf("dTV exata = %.5f   cota soma p_i^2 = %.5f\n",
            d2, sum(p^2)))
cat(sprintf("P(S = 0): exata %.4f  Poisson %.4f\n", f[1], poi2[1]))
cat(sprintf("P(S >= 5): exata %.4f  Poisson %.4f\n", 1 - sum(f[1:5]),
            1 - sum(poi2[1:5])))
