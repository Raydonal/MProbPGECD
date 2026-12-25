# Cap. 8: A média de Cauchy não aprende: estabilidade na prática.
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 1000
cat(sprintf("Médias de n Cauchy(0,1) iid, %d réplicas por n\n", R))
cat("     n   1o quartil   3o quartil   P(|média| > 1)\n")
for (n in c(1, 10, 100, 1000)) {
  x <- matrix(tan(pi * (g$unif(R * n) - 0.5)), R, n, byrow = TRUE)
  m <- sort(rowMeans(x))
  cat(sprintf("%6d %12.4f %12.4f %16.4f\n", n, m[250], m[750],
              mean(abs(m) > 1)))
}
cat("Teoria (para todo n): quartis -1 e 1; P(|média| > 1) = 0,5\n")
