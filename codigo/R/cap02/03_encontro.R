# Cap. 2: Probabilidade geométrica: o problema do encontro.
source("R/comum/gerador.R")

# Dois caminhões chegam a uma doca em instantes X, Y ~ U(0, 60) min,
# independentes; cada um espera w minutos pelo outro.
g <- gerador(2027)
M <- 10000
x <- 60 * g$unif(M)
y <- 60 * g$unif(M)
cat("  w  simulação  teoria 1-(1-w/60)^2\n")
for (w in c(5, 10, 15, 20, 30)) {
  sim <- mean(abs(x - y) <= w)
  teo <- 1 - (1 - w / 60)^2
  cat(sprintf("%3d %10.4f %10.4f\n", w, sim, teo))
}
# Que espera garante 90% de chance de encontro?
w90 <- 60 * (1 - sqrt(0.1))
cat(sprintf("espera para P = 0,90: w = %.2f min\n", w90))
