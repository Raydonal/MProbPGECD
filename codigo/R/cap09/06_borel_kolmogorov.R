# Cap. 9: O paradoxo de Borel-Kolmogorov no disco.
source("R/comum/gerador.R")
# Ponto uniforme no disco unitário; condicionamos ao diâmetro
# horizontal {Y = 0} de dois jeitos diferentes.
g <- gerador(2027)
n <- 400000; eps <- 0.02
u <- matrix(g$unif(2 * n), n, 2, byrow = TRUE)
r <- sqrt(u[, 1])
th <- 2 * pi * u[, 2]
X <- r * cos(th); Y <- r * sin(th)

faixa <- abs(Y) < eps
setor <- abs(sin(th)) < sin(eps)
cat(sprintf("%d pontos, eps = %.2f\n", n, eps))
cat("                pontos   E|X|   P(|X|>1/2)\n")
casos <- list(list("faixa |Y|<eps", faixa, "1/2", "1/2"),
              list("setor |th|<eps", setor, "2/3", "3/4"))
for (cs in casos) {
  s <- cs[[2]]
  cat(sprintf("%-15s %6d %6.3f %9.3f\n", cs[[1]], sum(s),
              mean(abs(X[s])), mean(abs(X[s]) > 0.5)))
  cat(sprintf("%-15s %6s %6s %9s\n", "  teoria", "", cs[[3]],
              cs[[4]]))
}
