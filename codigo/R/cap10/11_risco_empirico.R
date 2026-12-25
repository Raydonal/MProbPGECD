# Cap. 10: Minimização do risco empírico com limiares.
source("R/comum/gerador.R")
g <- gerador(2027)
N <- 5000
x <- g$unif(N)
ruido <- g$unif(N) < 0.2
y <- xor(x > 0.3, ruido)        # rótulo com 20% de troca
th <- (0:1000) / 1000
R <- 0.2 + 0.6 * abs(th - 0.3)  # risco verdadeiro
cat("Risco verdadeiro: R(theta) = 0,2 + 0,6 |theta - 0,3|\n")
cat("     n  theta_hat  R(theta_hat)  sup|R_n - R|\n")
for (n in c(50, 500, 5000)) {
  xn <- x[1:n]; yn <- y[1:n]
  Rn <- sapply(th, function(t) mean((xn > t) != yn))
  j <- which.min(Rn)
  cat(sprintf("%6d %10.3f %13.4f %13.4f\n", as.integer(n), th[j],
              R[j], max(abs(Rn - R))))
}
