# Cap. 2: A agulha de Buffon: estimando pi jogando agulhas.
source("R/comum/gerador.R")

# Assoalho com retas paralelas a distância d = 1; agulha L = 1.
# y = distância do centro à reta mais próxima ~ U(0, 1/2)
# Versão 1: ângulo theta ~ U(0, pi/2) (usa pi para estimar pi!)
g <- gerador(2027)
n <- 10000
cruz <- 0
marcas <- c(100, 1000, 10000)
reg <- integer(0)
for (i in 1:n) {
  u <- g$unif(2)
  if (u[1] / 2 <= 0.5 * sin(u[2] * pi / 2)) cruz <- cruz + 1
  if (i %in% marcas) reg <- c(reg, cruz)
}
cat("Versão 1 (ângulo uniforme)\n")
cat("     n  cruzamentos  2n/C\n")
for (j in seq_along(marcas))
  cat(sprintf("%6d %12d %7.4f\n", marcas[j], reg[j],
              2 * marcas[j] / reg[j]))

# Versão 2: direção por rejeição no quarto de disco (sem usar pi)
g <- gerador(2027)
cruz <- 0; usados <- 0
for (i in 1:n) {
  y <- g$unif(1) / 2
  repeat {
    vw <- g$unif(2)
    usados <- usados + 1
    r2 <- sum(vw^2)
    if (r2 > 0 && r2 <= 1) break
  }
  seno <- vw[2] / sqrt(r2)
  if (y <= 0.5 * seno) cruz <- cruz + 1
}
cat("\nVersão 2 (rejeição, sem pi)\n")
cat(sprintf("n = %d, cruzamentos = %d, 2n/C = %.4f\n", n, cruz,
            2 * n / cruz))
cat(sprintf("taxa de aceitação = %.4f  (teoria pi/4 = 0.7854)\n",
            n / usados))
p <- cruz / n
ep <- 2 / p^2 * sqrt(p * (1 - p) / n)
cat(sprintf("erro-padrão aproximado de 2n/C = %.4f\n", ep))

# Lazzarini (1901): L = 2,5 cm, d = 3 cm, n = 3408, C = 1808
est <- 2 * 2.5 * 3408 / (3 * 1808)
cat(sprintf("\nLazzarini: 2Ln/(dC) = %.7f;  355/113 = %.7f\n", est,
            355 / 113))
