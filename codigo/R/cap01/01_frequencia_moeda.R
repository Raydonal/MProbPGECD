# Cap. 1: Regularidade estatística: frequência relativa de caras.
source("R/comum/gerador.R")
g <- gerador(2027)
cara <- g$unif(10000) < 0.5             # TRUE = cara

cat("    n  caras   r_n(cara)  |r_n - 1/2|\n")
for (n in c(10, 100, 1000, 10000)) {
  k <- sum(cara[1:n])
  r <- k / n
  cat(sprintf("%5d %6d %11.4f %12.4f\n", n, k, r, abs(r - 0.5)))
}

# Registros históricos (lançamentos reais de moeda)
hist <- data.frame(nome = c("Buffon", "Pearson", "Kerrich"),
                   n = c(4040, 24000, 10000),
                   k = c(2048, 12012, 5067))
cat("\nRegistros históricos\n")
for (i in 1:3)
  cat(sprintf("%-8s n = %5d  caras = %5d  r_n = %.4f\n",
              hist$nome[i], hist$n[i], hist$k[i],
              hist$k[i] / hist$n[i]))
