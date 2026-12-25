# Cap. 9: A razão de verossimilhança é um martingal sob H0.
source("R/comum/gerador.R")
# Dados N(0,1) (H0 verdadeira); alternativa N(theta, 1).
# L_t = exp(theta S_t - t theta^2 / 2).
g <- gerador(2027)
caminhos <- 10000; n <- 40; theta <- 0.5
z <- matrix(g$normal(caminhos * n), caminhos, n, byrow = TRUE)
S <- t(apply(z, 1, cumsum))
L <- exp(theta * S - rep(1:n, each = caminhos) * theta^2 / 2)
cat(sprintf("%d caminhos, theta = %.1f\n", caminhos, theta))
cat("   t  média L_t  mediana L_t  P(L_t < 0,1)\n")
for (k in c(1, 5, 10, 20, 40)) {
  cc <- L[, k]
  cat(sprintf("%4d %10.3f %12.4f %13.3f\n", k, mean(cc), median(cc),
              mean(cc < 0.1)))
}
alto <- mean(apply(L, 1, max) >= 20)
cat(sprintf("P(max L_t >= 20) = %.4f  (Ville: <= 0.05)\n", alto))
