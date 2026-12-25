# Cap. 14: O melhor preditor não é um modelo causal.
# Z -> X -> Y e Z -> Y: X = Z + eX, Y = X + 2Z + eY. Risco (EQM) de
# três modelos sob observação e sob a intervenção X ~ N(0, 2).
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 50000
amostra <- function(intervir) {
  e <- matrix(g$normal(3 * n), ncol = 3, byrow = TRUE)
  z <- e[, 1]; ex <- e[, 2]; ey <- e[, 3]
  x <- if (intervir) sqrt(2) * ex else z + ex
  list(z = z, x = x, y = x + 2 * z + ey)
}
d <- amostra(FALSE)                           # treino observacional
b1 <- coef(lm(y ~ x, data = d))
b2 <- coef(lm(y ~ x + z, data = d))
cat(sprintf("Y ~ X    : intercepto %+.3f, inclinacao %.3f\n",
            b1[1], b1[2]))
cat(sprintf("Y ~ X + Z: coeficientes X %.3f, Z %.3f\n", b2[2], b2[3]))
cat("\nEQM em dados novos      observacao   intervencao   teoria\n")
nomes <- c("preditor Y ~ X", "causal E[Y|do(x)] = x",
           "estrutural Y ~ X + Z")
teo <- rbind(c(3, 7), c(5, 5), c(1, 1))
res <- matrix(0, 3, 2)
for (k in 1:2) {
  d <- amostra(k == 2)
  res[1, k] <- mean((d$y - b1[1] - b1[2] * d$x)^2)
  res[2, k] <- mean((d$y - d$x)^2)
  res[3, k] <- mean((d$y - b2[1] - b2[2] * d$x - b2[3] * d$z)^2)
}
for (m in 1:3)
  cat(sprintf("%-22s  %10.3f   %11.3f   %d e %d\n", nomes[m],
              res[m, 1], res[m, 2], teo[m, 1], teo[m, 2]))
