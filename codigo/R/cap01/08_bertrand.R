# Cap. 1: O paradoxo de Bertrand: três cordas 'ao acaso'.
source("R/comum/gerador.R")
g <- gerador(2027)
R <- 10000
lado <- sqrt(3)                  # lado do triângulo inscrito
# A: dois pontos uniformes na circunferência
t <- matrix(2 * pi * g$unif(2 * R), R, 2, byrow = TRUE)
cA <- 2 * abs(sin((t[, 1] - t[, 2]) / 2))
# B: raio aleatório, ponto uniforme sobre o raio
d <- g$unif(R)
cB <- 2 * sqrt(1 - d^2)
# C: ponto médio uniforme no disco (distância ao centro = sqrt(U))
r <- sqrt(g$unif(R))
cC <- 2 * sqrt(1 - r^2)
cat("P(corda > lado do triângulo)  simulação  teoria\n")
res <- list(list("A extremos", cA, "1/3"), list("B raio", cB, "1/2"),
            list("C ponto médio", cC, "1/4"))
for (x in res)
  cat(x[[1]], strrep(" ", 15 - nchar(x[[1]])),
      sprintf(" %22.4f %7s\n", mean(x[[2]] > lado), x[[3]]),
      sep = "")
