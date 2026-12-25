# Cap. 4: A transformada integral de probabilidade.
source("R/comum/gerador.R")
n <- 10000
g <- gerador(2027)
x <- abs(g$normal(n))            # X = |Z|, F(x) = 2*Phi(x) - 1
v <- 2 * pnorm(x) - 1            # V = F(X)
cont <- tabulate(pmin(floor(10 * v), 9) + 1, nbins = 10)
cat("Caso contínuo: X = |Z|, V = F(X) = 2 Phi(X) - 1\n")
cat("Contagens de V nos decis (esperado 1000 cada):\n")
cat(" ", cont, "\n")
qui <- sum((cont - n / 10)^2 / (n / 10))
cat(sprintf("Estatística qui-quadrado (9 g.l.) = %.2f\n", qui))
cat(sprintf(paste("Média de V = %.4f (1/2);",
                  "variância = %.4f (1/12 = 0.0833)\n"),
            mean(v), mean((v - mean(v))^2)))

# Caso discreto: X = número de seis em 3 lances de um dado
d <- matrix(floor(6 * g$unif(3 * n)) + 1, n, 3, byrow = TRUE)
xs <- rowSums(d == 6)
pmf <- c(125, 75, 15, 1) / 216
F <- cumsum(pmf)
vd <- F[xs + 1]
cat("\nCaso discreto: X = número de seis em 3 lances\n")
cat("Valores possíveis de F(X):", round(F, 4), "\n")
for (a in F)
  cat(sprintf("  P(F(X) <= %.4f) = %.4f\n", a, mean(vd <= a + 1e-12)))
cat(sprintf("P(F(X) <= 0.5) = %.4f (uniforme: 0.5)\n",
            mean(vd <= 0.5)))
