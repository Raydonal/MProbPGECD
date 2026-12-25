# Cap. 11: Soma de ruídos uniformes: TCL, valor exato e simulação.
source("R/comum/gerador.R")
n <- 20; a <- 10; c0 <- 105
mu <- n * a / 2; v <- n * a^2 / 12
z <- (c0 - mu) / sqrt(v)
cat(sprintf("V = soma de %d U(0,%g); E(V) = %g, Var(V) = %.3f\n",
            n, a, mu, v))
cat(sprintf("z = %.4f   TCL: P(V > %g) = %.4f\n", z, c0,
            pnorm(z, lower.tail = FALSE)))
irwin <- function(x, n) {
  k <- 0:floor(x)
  sum((-1)^k * choose(n, k) * (x - k)^n) / factorial(n)
}
cat(sprintf("Exato (Irwin-Hall): P(V > %g) = %.4f\n", c0,
            1 - irwin(c0 / a, n)))
g <- gerador(2027)
R <- 20000
V <- a * rowSums(matrix(g$unif(R * n), R, n, byrow = TRUE))
cat(sprintf("Simulacao (%d rep.): P(V > %g) = %.4f\n", R, c0,
            mean(V > c0)))
for (c2 in c(110, 120, 130, 150)) {
  z2 <- (c2 - mu) / sqrt(v)
  cat(sprintf("P(V > %g): exato %.2e  TCL %.2e\n", c2,
              1 - irwin(c2 / a, n), pnorm(z2, lower.tail = FALSE)))
}
