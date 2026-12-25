# Cap. 10: Borel-Cantelli: eventos de probabilidade 1/n e 1/n^2.
source("R/comum/gerador.R")
g <- gerador(2027)
N <- 100000
n <- 1:N
cat("Eventos independentes A_n = {U_n < 1/n} e B_n = {U_n < 1/n^2}\n")
cat(sprintf("E[# A_n até N] = %.3f   E[# B_n até N] = %.3f\n",
            sum(1 / n), sum(1 / n^2)))
cat("traj.  #A_n  último A_n   #B_n  último B_n\n")
for (t in 1:5) {
  u <- g$unif(N)
  a <- n[u < 1 / n]
  b <- n[u < 1 / n^2]
  cat(sprintf("%5d %5d %11d %6d %11d\n", t, length(a), max(a),
              length(b), max(b)))
}
