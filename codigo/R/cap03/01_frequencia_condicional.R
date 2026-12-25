# Cap. 3: Probabilidade condicional como frequência relativa.
source("R/comum/gerador.R")
# A = "pelo menos um 6"; B = "faces diferentes" (dois dados)
g <- gerador(2027)
R <- 60000
d <- matrix(floor(6 * g$unif(2 * R)) + 1, R, 2, byrow = TRUE)
A <- d[, 1] == 6 | d[, 2] == 6
B <- d[, 1] != d[, 2]
nB <- sum(B); nA <- sum(A); nAB <- sum(A & B)
cat(sprintf("Lançamentos: %d\n", R))
cat(sprintf("N(B) = %d, N(A) = %d, N(A e B) = %d\n", nB, nA, nAB))
cat(sprintf("N(A e B)/N(B) = %.4f   (exato 1/3 = %.4f)\n",
            nAB / nB, 1 / 3))
cat(sprintf("N(A e B)/N(A) = %.4f   (exato 10/11 = %.4f)\n",
            nAB / nA, 10 / 11))
cat(sprintf("N(A)/R        = %.4f   (exato 11/36 = %.4f)\n",
            nA / R, 11 / 36))
for (n in c(100, 1000, 10000, 60000)) {
  bb <- sum(B[1:n]); ab <- sum((A & B)[1:n])
  cat(sprintf("n = %6d: frequência condicional = %.4f\n", n, ab / bb))
}
