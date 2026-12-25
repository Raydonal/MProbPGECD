# Cap. 6: Softmax com temperatura e o truque de Gumbel-max.
source("R/comum/gerador.R")
u <- c(2, 1, 0, -1)  # logitos de quatro símbolos
softmax <- function(u, tau) exp(u / tau) / sum(exp(u / tau))
cat("Probabilidades softmax(u / tau), u = (2, 1, 0, -1)\n")
for (tau in c(0.5, 1, 2)) {
  cat(sprintf("  tau = %.1f: %s\n", tau,
              paste(sprintf("%.4f", softmax(u, tau)), collapse = " ")))
}
g <- gerador(2027)
n <- 100000; k <- length(u)
cont <- matrix(0, 3, k)
taus <- c(0.5, 1, 2)
for (r in 1:n) {
  gum <- -log(-log(g$unif(k)))  # quatro Gumbel padrão
  for (j in 1:3) {
    i <- which.max(u / taus[j] + gum)
    cont[j, i] <- cont[j, i] + 1
  }
}
cat(sprintf("\nFrequências do argmax de u/tau + G (%d sorteios)\n", n))
for (j in 1:3) {
  cat(sprintf("  tau = %.1f: %s\n", taus[j],
              paste(sprintf("%.4f", cont[j, ] / n), collapse = " ")))
}
