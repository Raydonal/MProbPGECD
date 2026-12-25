# Cap. 6: O graveto quebrado em três pedaços.
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 100000
u <- matrix(g$unif(2 * R), ncol = 2, byrow = TRUE)
a <- pmin(u[, 1], u[, 2])
b <- pmax(u[, 1], u[, 2]) - a
cc <- 1 - pmax(u[, 1], u[, 2])
tri <- (a < 0.5) & (b < 0.5) & (cc < 0.5)
cat(sprintf("Graveto quebrado em 2 pontos uniformes (%d réplicas)\n",
            R))
cat(sprintf("  P(triângulo) simulada = %.4f\n", mean(tri)))
cat(sprintf("  P(triângulo) exata    = %.4f\n", 0.25))

# Variante: quebra uma vez e depois quebra o pedaço MAIOR
v <- matrix(g$unif(2 * R), ncol = 2, byrow = TRUE)
x <- v[, 1]
maior <- pmax(x, 1 - x)
menor <- 1 - maior
p1 <- v[, 2] * maior
p2 <- maior - p1
tri2 <- (menor < 0.5) & (p1 < 0.5) & (p2 < 0.5)
cat("\nVariante: quebrar o pedaço maior na 2a quebra\n")
cat(sprintf("  P(triângulo) simulada = %.4f\n", mean(tri2)))
cat(sprintf("  P(triângulo) exata    = %.4f\n", 2 * log(2) - 1))

# n pedaços formam um polígono se todos forem < 1/2
cat("\nn pedaços formam um polígono (n - 1 quebras)\n")
for (n in 3:6) {
  w <- matrix(g$unif((n - 1) * R), ncol = n - 1, byrow = TRUE)
  w <- t(apply(w, 1, sort))
  pts <- cbind(0, w, 1)
  ped <- pts[, -1, drop = FALSE] - pts[, -(n + 1), drop = FALSE]
  sim <- mean(apply(ped, 1, max) < 0.5)
  ex <- 1 - n / 2^(n - 1)
  cat(sprintf("  n = %d: simulada = %.4f   exata = %.4f\n", n, sim,
              ex))
}
