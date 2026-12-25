# Cap. 7: Diversificação: a variância de uma soma.
source("R/comum/gerador.R")
s <- 0.20
cat("DP (% a.a.) da carteira de pesos iguais\n")
cat("    d   rho=0   rho=0,3   rho=0,6\n")
for (d in c(1, 2, 5, 10, 30, 100)) {
  lin <- 100 * sqrt(s^2 * (1 / d + (1 - 1 / d) * c(0, 0.3, 0.6)))
  cat(sprintf("%5d %7.2f %9.2f %9.2f\n", d, lin[1], lin[2], lin[3]))
}
cat(sprintf("piso (d -> inf), rho = 0,3: %.2f\n",
            100 * s * sqrt(0.3)))
s1 <- 0.30; s2 <- 0.10; r <- 0.2
w <- (s2^2 - r * s1 * s2) / (s1^2 + s2^2 - 2 * r * s1 * s2)
vmin <- (w * s1)^2 + ((1 - w) * s2)^2 + 2 * w * (1 - w) * r * s1 * s2
cat(sprintf("\nCarteira de variância mínima: w_acao = %.4f\n", w))
cat(sprintf("DP mínimo = %.2f%% (< %.0f%% do título)\n",
            100 * sqrt(vmin), 100 * s2))
g <- gerador(2027)
z1 <- g$normal(50000); z2 <- g$normal(50000)
x1 <- s1 * z1
x2 <- s2 * (r * z1 + sqrt(1 - r^2) * z2)
cart <- w * x1 + (1 - w) * x2
cat(sprintf("DP simulado da carteira: %.2f%%\n",
            100 * sqrt(mean((cart - mean(cart))^2))))
