# Cap. 10: Lei dos grandes números com moedas: a média e a soma.
source("R/comum/gerador.R")
g <- gerador(2027)
x <- as.integer(g$unif(100000) < 0.5)    # 1 = cara
S <- cumsum(x)
n <- seq_along(x)

cat("       n      S_n   S_n/n   S_n - n/2\n")
for (k in c(10, 100, 1000, 10000, 100000)) {
  s <- S[k]
  cat(sprintf("%8d %8d %7.4f %+11.1f\n", k, s, s / k, s - k / 2))
}

# A lente do omega: ultima visita ao conjunto ruim |S_n/n - 1/2| > eps
cat("\nÚltimo n (até 100000) com |S_n/n - 1/2| > eps\n")
for (eps in c(0.1, 0.05, 0.02, 0.01)) {
  ruim <- abs(S / n - 0.5) > eps
  cat(sprintf("eps = %4.2f:  último n = %6d\n", eps,
              as.integer(max(n[ruim]))))
}

# Empates (S_n = n/2) e maior |S_n - n/2|
cat(sprintf("\nEmpates S_n = n/2 até 100000: %d\n", sum(2 * S == n)))
cat(sprintf("max |S_n - n/2| até 100000: %.1f\n",
            max(abs(S - n / 2))))
