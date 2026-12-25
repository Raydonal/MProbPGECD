# Cap. 8: Extinção de cadeias de transmissão e superespalhamento.
source("R/comum/gerador.R")

G_poi <- function(s, R0) exp(R0 * (s - 1))
G_bn <- function(s, R0, k) (1 + R0 * (1 - s) / k)^(-k)
ponto_fixo <- function(G, it = 5000) {
  q <- 0
  for (i in 1:it) q <- G(q)
  q
}
cat("Probabilidade de extinção q, filhos ~ Poisson(R0)\n")
for (R0 in c(0.8, 1.2, 1.63, 2.5, 3.0)) {
  q <- ponto_fixo(function(s) G_poi(s, R0))
  cat(sprintf("  R0 = %4.2f   q = %.4f\n", R0, q))
}
R0 <- 1.63
cat(sprintf("\nR0 = %s (SARS), filhos ~ BN(média R0, dispersão k)\n",
            R0))
for (k in c(0.16, 0.5, 1.0, 10.0)) {
  q <- ponto_fixo(function(s) G_bn(s, R0, k))
  cat(sprintf("  k = %5.2f   q = %.4f   P(0 filhos) = %.4f\n",
              k, q, G_bn(0, R0, k)))
}
tabela_bn <- function(R0, k, xmax = 4000) {
  p <- numeric(xmax + 1)
  p[1] <- (k / (k + R0))^k
  for (x in 0:(xmax - 1))
    p[x + 2] <- p[x + 1] * (x + k) / (x + 1) * R0 / (k + R0)
  p
}
p <- tabela_bn(R0, 0.16)
x <- 0:(length(p) - 1)
cauda <- rev(cumsum(rev(x * p))) / R0
xs <- max(which(cauda >= 0.8)) - 1
cat(sprintf(paste0("\nSuperespalhamento (k = 0,16): os %.1f%%",
                   " que infectam >= %d\n"),
            100 * sum(p[(xs + 1):length(p)]), xs))
cat(sprintf("  causam %.1f%% das transmissões\n",
            100 * cauda[xs + 1]))

cdf <- cumsum(p)
g <- gerador(2027)
R <- 3000; ger <- 50; teto <- 200
extinta <- 0
for (r in 1:R) {
  z <- 1
  for (n in 1:ger) {
    u <- g$unif(z)
    z <- sum(findInterval(u, cdf, left.open = TRUE))
    if (z == 0 || z > teto) break
  }
  extinta <- extinta + (z == 0)
}
q <- ponto_fixo(function(s) G_bn(s, R0, 0.16))
cat(sprintf("\nSimulação de %d cadeias BN(1,63; 0,16)\n", R))
cat(sprintf("  fração extinta = %.4f  (teoria %.4f)\n",
            extinta / R, q))
