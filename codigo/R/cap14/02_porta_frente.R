# Cap. 14: Critério da porta da frente: fumo, alcatrão e câncer.
source("R/comum/gerador.R")
# U latente (genótipo) -> X (fumar), U -> Y (câncer), X -> M -> Y
pU <- 0.5; pX <- c(0.2, 0.8)          # P(X = 1 | U = 0, 1)
pM <- c(0.05, 0.95)                   # P(M = 1 | X = 0, 1)
pY <- function(m, u) 0.10 + 0.15 * m + 0.40 * u
# Valores exatos
do1 <- function(x) {
  pm <- pM[x + 1]
  sum(c(1 - pm, pm) * (pY(0:1, 0) * (1 - pU) + pY(0:1, 1) * pU))
}
obs <- function(x) {                  # P(Y = 1 | X = x)
  pux <- pX[2] * pU; pux <- if (x == 1) pux / (pux +
    pX[1] * (1 - pU)) else (1 - pX[2]) * pU / ((1 - pX[2]) * pU +
    (1 - pX[1]) * (1 - pU))
  pm <- pM[x + 1]
  sum(outer(c(1 - pm, pm), c(1 - pux, pux)) *
      outer(0:1, 0:1, pY))
}
cat("Valores exatos\n")
cat(sprintf("P(Y=1 | X=1) - P(Y=1 | X=0)         = %.4f\n",
            obs(1) - obs(0)))
cat(sprintf("P(Y=1 | do(X=1)) - P(Y=1 | do(X=0)) = %.4f\n",
            do1(1) - do1(0)))
# Simulação e estimador da porta da frente
g <- gerador(2027); n <- 20000
u <- g$unif(n) < pU
x <- g$unif(n) < pX[u + 1]
um <- g$unif(n); uy <- g$unif(n)
m <- um < pM[x + 1]
y <- uy < pY(m, u)
frente <- function(xx) {
  s <- 0
  for (mm in c(FALSE, TRUE)) {
    pmx <- mean(m[x == xx] == mm)
    inner <- 0
    for (x2 in c(FALSE, TRUE))
      inner <- inner + mean(y[m == mm & x == x2]) * mean(x == x2)
    s <- s + pmx * inner
  }
  s
}
y1 <- uy < pY(um < pM[2], u); y0 <- uy < pY(um < pM[1], u)
cat(sprintf("\nSimulação (n = %d)\n", n))
cat(sprintf("Diferença ingênua          : %.4f\n",
            mean(y[x]) - mean(y[!x])))
cat(sprintf("Estimador da porta da frente: %.4f\n",
            frente(TRUE) - frente(FALSE)))
cat(sprintf("Efeito simulado via do      : %.4f\n",
            mean(y1) - mean(y0)))
