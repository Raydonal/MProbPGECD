# Cap. 9: O que minimiza a entropia cruzada condicional.
source("R/comum/gerador.R")
# X em {0, 1} equiprovável; eta(x) = P(Y = 1 | X = x)
eta <- c(0.2, 0.9)
risco <- function(q) {  # E[-log q_Y(X)] exato
  r <- 0
  for (x in 1:2) {
    r <- r + 0.5 * (-eta[x] * log(q[x]) -
                      (1 - eta[x]) * log(1 - q[x]))
  }
  r
}
acur <- function(q) {
  a <- 0
  for (x in 1:2) {
    a <- a + 0.5 * ifelse(q[x] > 0.5, eta[x], 1 - eta[x])
  }
  a
}
H <- function(p) -p * log(p) - (1 - p) * log(1 - p)
cat(sprintf("Risco de Bayes E[H(eta(X))] = %.4f\n", mean(H(eta))))
mods <- list(verdadeiro = eta, constante = c(0.55, 0.55),
             superconfiante = c(0.05, 0.99))
cat("Modelo          q(0)  q(1)  entropia cruzada  E[KL]  acurácia\n")
for (nm in names(mods)) {
  q <- mods[[nm]]
  cat(sprintf("%-14s %5.2f %5.2f %13.4f %9.4f %8.3f\n", nm, q[1],
              q[2], risco(q), risco(q) - mean(H(eta)), acur(q)))
}
g <- gerador(2027)
n <- 5000
x <- as.integer(g$unif(n) < 0.5)
y <- as.integer(g$unif(n) < eta[x + 1])
qhat <- c(mean(y[x == 0]), mean(y[x == 1]))
cat(sprintf("\nMínimo empírico (frequências por x, n = %d):\n", n))
cat(sprintf("  q(0) = %.4f, q(1) = %.4f\n", qhat[1], qhat[2]))
