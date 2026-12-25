# Cap. 9: Regressão na normal bivariada: E[Y|X] = rho X.
source("R/comum/gerador.R")
g <- gerador(2027)
n <- 5000; rho <- 0.7
z <- matrix(g$normal(2 * n), n, 2, byrow = TRUE)
X <- z[, 1]
Y <- rho * X + sqrt(1 - rho^2) * z[, 2]

cat(sprintf("n = %d, rho = %.1f\n", n, rho))
cat("Médias locais de Y para |X - x0| < 0.1:\n")
cat("    x0   pontos  média de Y   rho*x0\n")
for (x0 in c(-1.5, -0.5, 0.5, 1.5)) {
  s <- abs(X - x0) < 0.1
  cat(sprintf("%6.1f %8d %11.3f %8.3f\n", x0, sum(s), mean(Y[s]),
              rho * x0))
}
cat("Erro quadrático médio de cada previsor de Y:\n")
cat(sprintf("  constante E[Y] = 0 : %.4f (teoria 1)\n", mean(Y^2)))
cat(sprintf("  ingênuo  Y ~ X     : %.4f (teoria %.2f)\n",
            mean((Y - X)^2), 2 - 2 * rho))
cat(sprintf("  E[Y|X] = rho X     : %.4f (teoria %.2f)\n",
            mean((Y - rho * X)^2), 1 - rho^2))
cxy <- mean((X - mean(X)) * (Y - mean(Y)))
cat(sprintf("Inclinação de Y sobre X: %.3f\n",
            cxy / mean((X - mean(X))^2)))
cat(sprintf("Inclinação de X sobre Y: %.3f\n",
            cxy / mean((Y - mean(Y))^2)))
