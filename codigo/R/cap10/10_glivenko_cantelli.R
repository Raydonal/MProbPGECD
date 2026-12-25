# Cap. 10: Glivenko-Cantelli: distância de Kolmogorov D_n.
source("R/comum/gerador.R")
g <- gerador(2027)
x <- -log(g$unif(10000))       # Exp(1)
cat("       n      D_n  sqrt(n) D_n   faixa DKW 95%\n")
for (n in c(10, 100, 1000, 10000)) {
  xs <- sort(x[1:n])
  F <- 1 - exp(-xs)
  i <- 1:n
  D <- max(max(i / n - F), max(F - (i - 1) / n))
  dkw <- sqrt(log(2 / 0.05) / (2 * n))
  cat(sprintf("%8d %8.4f %12.4f %15.4f\n", as.integer(n), D,
              sqrt(n) * D, dkw))
}

# Tamanho de amostra para a faixa DKW: 2 exp(-2 n eps^2) <= delta
cat("\nn mínimo para a faixa DKW (delta = 0,05):\n")
for (eps in c(0.1, 0.05, 0.01)) {
  n <- ceiling(log(2 / 0.05) / (2 * eps^2))
  cat(sprintf("eps = %.2f: n = %6d\n", eps, as.integer(n)))
}
k <- 100
n <- ceiling(log(2 * k / 0.05) / (2 * 0.05^2))
cat(sprintf("cota da união em k = %d pontos, eps = 0.05: n = %d\n",
            as.integer(k), as.integer(n)))
