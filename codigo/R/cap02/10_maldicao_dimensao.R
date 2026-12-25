# Cap. 2: Maldição da dimensionalidade: a bola dentro do cubo.
source("R/comum/gerador.R")

# Ponto uniforme no cubo [0,1]^d (probabilidade geométrica).
# A: cair na bola inscrita (centro 1/2, raio 1/2).
# B: cair a menos de 0,05 da fronteira do cubo (casca).
# Distância entre dois pontos independentes, dividida por sqrt(d/6).
g <- gerador(2027)
n <- 10000
dims <- c(2, 3, 5, 10, 20, 50, 100)
cat(sprintf("n = %d pontos por dimensão\n", n))
cat("  d  P(A) exata  P(A) sim.  P(B) exata  P(B) sim.\n")
dmed <- numeric(0); dcv <- numeric(0)
for (d in dims) {
  x <- matrix(g$unif(n * d), n, d, byrow = TRUE)
  pa <- pi^(d / 2) / gamma(d / 2 + 1) / 2^d
  dentro <- rowSums((x - 0.5)^2) <= 0.25
  pb <- 1 - 0.9^d
  casca <- apply(pmin(x, 1 - x), 1, min) < 0.05
  cat(sprintf("%3d  %10.3e  %9.4f  %10.4f  %9.4f\n", d, pa,
              mean(dentro), pb, mean(casca)))
  par <- x[seq(1, n, 2), , drop = FALSE] - x[seq(2, n, 2), ,
                                              drop = FALSE]
  r <- sqrt(rowSums(par^2)) / sqrt(d / 6)
  dmed <- c(dmed, mean(r)); dcv <- c(dcv, sd(r) / mean(r))
}
cat("Distância entre pares / sqrt(d/6): média e CV\n")
for (i in seq_along(dims)) {
  cat(sprintf("%3d  média = %.4f  CV = %.4f\n", dims[i], dmed[i],
              dcv[i]))
}
